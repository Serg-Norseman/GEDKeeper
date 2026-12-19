/*
 *  GEDKeeper, the personal genealogical database editor.
 *  Copyright (C) 2009-2026 by Sergey V. Zhdanovskih.
 *
 *  Licensed under the GNU General Public License (GPL) v3.
 *  See LICENSE file in the project root for full license information.
 */

#define CALENDAR_DIFFERENCE_YEARS

using System;
using System.Collections.Generic;
using System.Diagnostics;
using System.Globalization;
using System.IO;
using System.Net;
using System.Net.Http;
using System.Reflection;
using System.Runtime.CompilerServices;
using System.Text;
using System.Text.RegularExpressions;
using System.Threading.Tasks;
using BSLib;
using GDModel;
using GDModel.Providers.GEDCOM;
using GKCore.Calendar;
using GKCore.Cultures;
using GKCore.Design;
using GKCore.Events;
using GKCore.Export;
using GKCore.Filters;
using GKCore.Import;
using GKCore.Lists;
using GKCore.Locales;
using GKCore.Media;
using GKCore.Names;
using GKCore.Options;
using GKCore.Utilities;
using UtfUnknown;

namespace GKCore
{
    internal class LinksList : List<Tuple<string, string>> { }

    /// <summary>
    /// Global static "god" class (anti-pattern, yes) for all common application functions.
    /// </summary>
    public static class GKUtils
    {
        #region Aux functions

        public static string SafeTrim(this string input)
        {
            return !string.IsNullOrEmpty(input) ? input.Trim() : string.Empty;
        }

        /// <summary>
        /// Forced call of GEDCOMProvider static constructor.
        /// This is important for a number of tests that require initialization of the GEDCOM tag table.
        /// And at the start of the application, before loading any GEDCOM files.
        /// </summary>
        public static void InitGEDCOM()
        {
            RuntimeHelpers.RunClassConstructor(typeof(GEDCOMProvider).TypeHandle);
        }

        public static List<string> GetCountries()
        {
            var countries = new List<string>();
            foreach (CultureInfo culture in CultureInfo.GetCultures(CultureTypes.SpecificCultures)) {
                try {
                    RegionInfo regionInfo = new RegionInfo(culture.Name);
                    string ctry = regionInfo.TwoLetterISORegionName;
                    if (!countries.Contains(ctry))
                        countries.Add(ctry);
                } catch {
                }
            }
            countries.Sort();
            return countries;
        }

        public static void LoadExtFile(string fileName, string args = "")
        {
            try {
#if !CI_MODE
#if OS_LINUX || OS_FREEBSD
                var proc = new Process();
                proc.EnableRaisingEvents = false;
                proc.StartInfo.FileName = "xdg-open";
                proc.StartInfo.Arguments = string.Join("", "\"", fileName, "\"");
                proc.Start();
#else
                if (File.Exists(fileName)) {
                    Process.Start(new ProcessStartInfo("file://" + fileName) { UseShellExecute = true, Arguments = args });
                } else {
                    Process.Start(new ProcessStartInfo(fileName) { UseShellExecute = true });
                }
#endif
#endif
            } catch (Exception ex) {
                Logger.WriteError("GKUtils.LoadExtFile()", ex);
            }
        }

        public static string SexChar(GDMSex sex)
        {
            string ss = SexStr(sex);
            return string.IsNullOrEmpty(ss) ? "?" : new string(ss[0], 1);
        }

        public static string SexStr(GDMSex sex)
        {
            return LangMan.LS(GKData.SexData[(int)sex].NameId);
        }

        public static GDMSex GetSexBySign(char sexSign)
        {
            GDMSex result = GDMSex.svUnknown;
            switch (sexSign) {
                case 'F':
                    result = GDMSex.svFemale;
                    break;
                case 'M':
                    result = GDMSex.svMale;
                    break;
                case 'U':
                    result = GDMSex.svUnknown;
                    break;
                case 'X':
                    result = GDMSex.svIntersex;
                    break;
            }
            return result;
        }

        public static string MergeStrings(GDMLines strings, int maxLength = -1)
        {
            if (strings == null)
                throw new ArgumentNullException(nameof(strings));

            StringBuilder result = new StringBuilder();

            int num = strings.Count;
            for (int i = 0; i < num; i++) {
                int curLen = result.Length;
                if (maxLength > 0 && curLen > maxLength) break;

                if (curLen != 0) result.Append(' ');
                result.Append(strings[i].Trim());
            }

            if (maxLength > 0 && result.Length > maxLength) {
                result.Remove(maxLength, result.Length - maxLength);
                result.Append("…");
            }

            return result.ToString();
        }

        public static string TruncateStrings(GDMLines value, int size)
        {
            string s = string.Empty;

            if (value != null && value.Count != 0) {
                if (size < value[0].Length) {
                    s = value[0].Substring(0, size) + "…";
                } else {
                    s = value[0];
                }
            }

            return s;
        }

        public static string SaveFilter(string flt, StringList filters)
        {
            flt = flt.Trim();
            if (string.IsNullOrEmpty(flt))
                flt = @"*";

            if (filters != null && flt != "" && flt != "*" && filters.IndexOf(flt) < 0)
                filters.Add(flt);

            return flt;
        }

        public static void RemoveFilter(string flt, StringList filters)
        {
            if (filters == null) return;

            int idx = filters.IndexOf(flt);
            if (idx >= 0) filters.Delete(idx);
        }

        public static StringList GetLocationLinks(GDMTree tree, GDMLocationRecord locRec, bool includeEvents = true)
        {
            var linksList = new StringList();
            if (locRec == null) return linksList;

            for (int i = 0, num = tree.RecordsCount; i < num; i++) {
                var evsRec = tree[i] as GDMRecordWithEvents;
                if (evsRec == null || !evsRec.HasEvents) continue;

                for (int j = 0, num2 = evsRec.Events.Count; j < num2; j++) {
                    GDMCustomEvent evt = evsRec.Events[j];

                    if (evt.HasPlace && evt.Place.Location.XRef == locRec.XRef) {
                        if (includeEvents) {
                            linksList.AddObject(GetRecordName(tree, evsRec, true) + ", " + GetEventNameLd(evt), evsRec);
                        } else {
                            linksList.AddObject(GetRecordName(tree, evsRec, true), evsRec);
                            break;
                        }
                    }
                }
            }

            return linksList;
        }

        public static void GetLocationSubordinateLinks(GDMTree tree, GDMLocationRecord locRec, List<GDMLocationRecord> linksList)
        {
            if (locRec == null || linksList == null) return;

            for (int i = 0, num = tree.RecordsCount; i < num; i++) {
                var locTemp = tree[i] as GDMLocationRecord;
                if (locTemp == null) continue;

                for (int j = 0, num2 = locTemp.TopLevels.Count; j < num2; j++) {
                    var topLink = locTemp.TopLevels[j];

                    if (topLink.XRef == locRec.XRef) {
                        linksList.Add(locTemp);
                        break;
                    }
                }
            }
        }

        public static StringList GetLocationSubordinatesList(GDMTree tree, GDMLocationRecord locRec)
        {
            var linksList = new List<GDMLocationRecord>();
            GetLocationSubordinateLinks(tree, locRec, linksList);

            var result = new StringList();
            for (int i = 0, num = linksList.Count; i < num; i++) {
                var locTemp = linksList[i];
                result.AddObject(GetRecordName(tree, locTemp, false), locTemp);
            }
            return result;
        }

        public static void GetLocationRecursiveSubordinateLinks(GDMTree tree, GDMLocationRecord locRec, HashSet<GDMLocationRecord> linksList, bool excludeEmpty = false)
        {
            if (!excludeEmpty || !locRec.Map.IsEmpty())
                linksList.Add(locRec);

            var tempList = new List<GDMLocationRecord>();
            GetLocationSubordinateLinks(tree, locRec, tempList);
            for (int i = 0, num = tempList.Count; i < num; i++) {
                GetLocationRecursiveSubordinateLinks(tree, tempList[i], linksList, excludeEmpty);
            }
        }

        public static void GetLocationIndividuals(GDMTree tree, GDMLocationRecord locRec, HashSet<GDMIndividualRecord> individualRecords)
        {
            if (locRec == null) return;

            for (int i = 0, num = tree.RecordsCount; i < num; i++) {
                var indiRec = tree[i] as GDMIndividualRecord;
                if (indiRec == null || !indiRec.HasEvents) continue;

                for (int j = 0, num2 = indiRec.Events.Count; j < num2; j++) {
                    GDMCustomEvent evt = indiRec.Events[j];

                    if (evt.HasPlace && evt.Place.Location.XRef == locRec.XRef) {
                        individualRecords.Add(indiRec);
                        break;
                    }
                }
            }
        }

        public static void GetIndividualLocations(GDMTree tree, GDMIndividualRecord indiRec, HashSet<GDMLocationRecord> locationRecords)
        {
            if (indiRec == null || !indiRec.HasEvents) return;

            for (int j = 0, num2 = indiRec.Events.Count; j < num2; j++) {
                GDMCustomEvent evt = indiRec.Events[j];
                if (!evt.HasPlace) continue;

                var locRec = tree.GetPtrValue<GDMLocationRecord>(evt.Place.Location);
                if (locRec != null) locationRecords.Add(locRec);
            }
        }

        public static string GetRecordName(GDMTree tree, GDMRecord record, bool signed)
        {
            string result = "";

            if (record != null) {
                string sign = "";

                if (signed) {
                    GDMRecordType recordType = record.RecordType;
                    if (recordType != GDMRecordType.rtIndividual) {
                        if (recordType == GDMRecordType.rtFamily || (byte)recordType - (byte)GDMRecordType.rtMultimedia < (byte)GDMRecordType.rtResearch) {
                            sign = LangMan.LS(GKData.RecordTypes[(int)record.RecordType].Name) + ": ";
                        }
                    } else {
                        sign = "";
                    }
                }

                string st;
                switch (record.RecordType) {
                    case GDMRecordType.rtIndividual:
                        st = GetNameString((GDMIndividualRecord)record, false);
                        break;
                    case GDMRecordType.rtFamily:
                        st = GetFamilyString(tree, (GDMFamilyRecord)record);
                        break;
                    case GDMRecordType.rtNote:
                        st = ((GDMNoteRecord)record).Lines[0];
                        break;
                    case GDMRecordType.rtMultimedia:
                        st = ((GDMMultimediaRecord)record).GetFileTitle();
                        break;
                    case GDMRecordType.rtSource:
                        st = ((GDMSourceRecord)record).ShortTitle;
                        break;
                    case GDMRecordType.rtRepository:
                        st = ((GDMRepositoryRecord)record).RepositoryName;
                        break;
                    case GDMRecordType.rtGroup:
                        st = ((GDMGroupRecord)record).GroupName;
                        break;
                    case GDMRecordType.rtResearch:
                        st = ((GDMResearchRecord)record).ResearchName;
                        break;
                    case GDMRecordType.rtTask:
                        st = GetTaskGoalStr(tree, (GDMTaskRecord)record);
                        break;
                    case GDMRecordType.rtCommunication:
                        st = ((GDMCommunicationRecord)record).CommName;
                        break;
                    case GDMRecordType.rtLocation:
                        st = ((GDMLocationRecord)record).LocationName;
                        break;
                    default:
                        st = record.XRef;
                        break;
                }

                result = sign + st;
            }

            return result;
        }

        public sealed class TaskGoalRet
        {
            public readonly GDMGoalType GoalType;
            public readonly string GoalXRef;
            public readonly GDMRecord GoalRec;

            public TaskGoalRet(GDMGoalType goalType, string goalXRef, GDMRecord goalRec)
            {
                GoalType = goalType;
                GoalXRef = goalXRef;
                GoalRec = goalRec;
            }
        }

        public static TaskGoalRet GetTaskGoal(GDMTree tree, GDMTaskRecord taskRec)
        {
            string goalXRef = string.Empty;
            var goalRec = tree.FindXRef<GDMRecord>(GEDCOMUtils.CleanXRef(taskRec.Goal));

            GDMGoalType goalType;
            if (goalRec == null) {
                goalType = GDMGoalType.gtOther;
            } else {
                switch (goalRec.RecordType) {
                    case GDMRecordType.rtIndividual:
                        goalType = GDMGoalType.gtIndividual;
                        break;
                    case GDMRecordType.rtFamily:
                        goalType = GDMGoalType.gtFamily;
                        break;
                    case GDMRecordType.rtSource:
                        goalType = GDMGoalType.gtSource;
                        break;
                    default:
                        goalType = GDMGoalType.gtOther;
                        break;
                }
            }

            return new TaskGoalRet(goalType, goalXRef, goalRec);
        }

        public static string GetTaskGoalStr(GDMTree tree, GDMTaskRecord taskRec)
        {
            if (tree == null || taskRec == null) return string.Empty;

            string result = "";

            var goal = GetTaskGoal(tree, taskRec);

            switch (goal.GoalType) {
                case GDMGoalType.gtIndividual:
                case GDMGoalType.gtFamily:
                case GDMGoalType.gtSource:
                    result = GetGoalStr(tree, goal.GoalType, goal.GoalRec);
                    break;

                case GDMGoalType.gtOther:
                    result = taskRec.Goal;
                    break;
            }

            if (goal.GoalType != GDMGoalType.gtOther) {
                result = "[" + LangMan.LS(GKData.GoalNames[(int)goal.GoalType]) + "] " + result;
            }

            return result;
        }

        public static string GetGoalStr(GDMTree tree, GDMGoalType gt, GDMRecord tempRec)
        {
            if (tempRec == null) return string.Empty;

            switch (gt) {
                case GDMGoalType.gtIndividual:
                    return GetNameString((GDMIndividualRecord)tempRec, false);

                case GDMGoalType.gtFamily:
                    return GetFamilyString(tree, tempRec as GDMFamilyRecord);

                case GDMGoalType.gtSource:
                    return ((GDMSourceRecord)tempRec).ShortTitle;
            }

            return string.Empty;
        }

        public static List<GDMGroupRecord> GetGroups(GDMTree tree)
        {
            var result = new List<GDMGroupRecord>();

            int num = tree.RecordsCount;
            for (int i = 0; i < num; i++) {
                var rec = tree[i] as GDMGroupRecord;
                if (rec != null) {
                    result.Add(rec);
                }
            }
            result.Sort((a, b) => -b.GroupName.CompareTo(a.GroupName));

            return result;
        }

        public static List<GDMSourceRecord> GetSources(GDMTree tree)
        {
            var result = new List<GDMSourceRecord>();

            for (int i = 0; i < tree.RecordsCount; i++) {
                var rec = tree[i] as GDMSourceRecord;
                if (rec != null) {
                    result.Add(rec);
                }
            }
            result.Sort((a, b) => -b.ShortTitle.CompareTo(a.ShortTitle));

            return result;
        }

        public static string GetConvenientSourceName(GDMSourceRecord sourceRecord, IBaseWindow baseWin)
        {
            var options = GlobalOptions.Instance;

            if (options.ConvenientSourcesFormat) {
                string strDate = string.Empty;
                var date = sourceRecord.Date.Value;
                if (date != null) {
                    strDate = date.GetDisplayString(options.DefDateFormat, false, false, true);
                    if (!string.IsNullOrEmpty(strDate)) {
                        strDate = string.Format(", {0}", strDate);
                    }
                }
                string strRepo = string.Empty;
                string repositories = GKUtils.GetSourceRepositories(baseWin.Context.Tree, sourceRecord);
                if (!string.IsNullOrEmpty(repositories)) {
                    strRepo = string.Format(", {0}", repositories);
                }
                return string.Format("{0}{1}{2}", sourceRecord.ShortTitle, strDate, strRepo);
            }
            return sourceRecord.ShortTitle;
        }

        #endregion

        #region Encoding

        public static string GetRectUID(int x1, int y1, int x2, int y2)
        {
            byte[] bx1 = BitConverter.GetBytes((ushort)x1);
            byte[] by1 = BitConverter.GetBytes((ushort)y1);
            byte[] bx2 = BitConverter.GetBytes((ushort)x2);
            byte[] by2 = BitConverter.GetBytes((ushort)y2);

            byte[] buffer = new byte[8];
            Buffer.BlockCopy(bx1, 0, buffer, 0, 2);
            Buffer.BlockCopy(by1, 0, buffer, 2, 2);
            Buffer.BlockCopy(bx2, 0, buffer, 4, 2);
            Buffer.BlockCopy(by2, 0, buffer, 6, 2);

            return GEDCOMUtils.EncodeUID(buffer);
        }

        public static CharsetResult DetectCharset(Stream stream, int bufferSize = 32768)
        {
            byte[] buffer = new byte[bufferSize];
            int read = stream.Read(buffer, 0, buffer.Length);
            if (read > 0) {
                stream.Seek(0, SeekOrigin.Begin);
                return DetectCharset(buffer, read);
            }

            return new CharsetResult(null, 0.0f);
        }

        public static CharsetResult DetectCharset(byte[] buffer, int bufferSize)
        {
            var result = new CharsetResult(null, 0.0f);

            if (bufferSize > 0) {
                var detRes = CharsetDetector.DetectFromBytes(buffer, 0, bufferSize);

                var cdet = detRes.Detected;
                if (cdet != null) {
                    result.Charset = cdet.EncodingName;
                    result.Confidence = cdet.Confidence;
                }
            }

            return result;
        }


        public static Encoding DetectEncoding(string fileName)
        {
            using (var file = File.OpenRead(fileName))
                return DetectEncoding(file);
        }

        public static Encoding DetectEncoding(Stream stream)
        {
            Encoding defaultEncoding;
            try {
                var chRes = DetectCharset(stream);
                defaultEncoding = (chRes.Charset == null) ? Encoding.UTF8 : Encoding.GetEncoding(chRes.Charset);
            } catch {
                defaultEncoding = Encoding.UTF8;
            }

            return defaultEncoding;
        }

        public static StreamReader GetDetectedStreamReader(Stream stream)
        {
            var defaultEncoding = DetectEncoding(stream);

            StreamReader reader = new StreamReader(stream, defaultEncoding);
            return reader;
        }

        #endregion

        #region Match functions

        public static string PrepareQSF(string mask)
        {
            if (string.IsNullOrEmpty(mask))
                return mask;

            if (mask[0] != '*')
                mask = '*' + mask;

            if (mask[mask.Length - 1] != '*')
                mask += '*';

            mask = mask.Replace(' ', '*');

            return mask;
        }

        private static readonly char[] MaskDelimiters = { '*', '?', '|' };

        public static string PrepareMask(string mask)
        {
            string regexStr = "";

            if (!string.IsNullOrEmpty(mask)) {
                // double star evokes monstrous lags
                mask = mask.Replace("**", "*").Replace("??", "?");

                int curPos = 0;
                int len = mask.Length;

                while (curPos < len) {
                    int I = mask.IndexOfAny(MaskDelimiters, curPos);
                    if (I < curPos) break;
                    if (I > curPos) {
                        string part = mask.Substring(curPos, I - curPos);
                        regexStr += Regex.Escape(part);
                    }

                    switch (mask[I]) {
                        case '*':
                            regexStr += ".*";
                            break;
                        case '?':
                            regexStr += ".";
                            break;
                        case '|':
                            regexStr += "|";
                            break;
                    }

                    curPos = I + 1;
                }

                if (curPos < len) {
                    string part = mask.Substring(curPos, len - curPos);
                    regexStr += Regex.Escape(part);
                }
            }

            return regexStr;
        }

        public const RegexOptions RegexOpts = RegexOptions.Compiled | RegexOptions.IgnoreCase;

        public static Regex InitMaskRegex(string mask, bool ignoreCase = true)
        {
            Regex result = null;

            string regexStr = PrepareMask(mask);
            if (!string.IsNullOrEmpty(regexStr)) {
                RegexOptions regexOpts = RegexOptions.Compiled;
                if (ignoreCase) regexOpts |= RegexOptions.IgnoreCase;

                result = new Regex(regexStr, regexOpts);
            }

            return result;
        }

        public static bool MatchesRegex(string str, Regex regex)
        {
            return (regex != null) && regex.IsMatch(str, 0);
        }

        public static bool MatchesMask(string str, string mask)
        {
            if (string.IsNullOrEmpty(str) || string.IsNullOrEmpty(mask)) {
                return false;
            }

            if (mask == "*") {
                return true;
            }

            // Regex.IsMatch() has caching
            return Regex.IsMatch(str, PrepareMask(mask), RegexOpts);
        }

        // ZGraphControl(v3/vX)
        public static int StrCompareEx(string str1, string str2)
        {
            double val1, val2;
            bool v1 = double.TryParse(str1, out val1);
            bool v2 = double.TryParse(str2, out val2);

            int result;
            if (v1 && v2) {
                if (val1 < val2) {
                    result = -1;
                } else if (val1 > val2) {
                    result = +1;
                } else {
                    result = 0;
                }
            } else {
                result = string.Compare(str1, str2, false);
                if (str1 != "" && str2 == "") {
                    result = -1;
                } else if (str1 == "" && str2 != "") {
                    result = +1;
                }
            }
            return result;
        }

        #endregion

        #region Event Utils

        public static string GetAttributeValue(GDMIndividualRecord iRec, string attrName)
        {
            if (iRec == null) return string.Empty;

            GDMCustomEvent attr = iRec.FindEvent(attrName);
            string result = ((attr == null) ? "" : attr.StringValue);
            return result;
        }

        public static bool IsAttribute(GDMCustomEvent evt)
        {
            var eventDef = AppHost.EventDefinitions.Find(evt);
            return (eventDef != null && eventDef.Kind == EventKind.ekFact);
        }

        public static EventKind GetPredefinedEventKind(string tag)
        {
            var predefEvents = GKData.PredefinedEvents;
            for (int i = 0; i < predefEvents.Length; i++) {
                var predefEvt = predefEvents[i];
                if (predefEvt.Tag == tag) {
                    return predefEvt.Kind;
                }
            }

            return EventKind.ekFact;
        }

        /// <summary>
        /// Localized event name.
        /// </summary>
        /// <param name="evt"></param>
        /// <returns></returns>
        public static string GetEventNameLd(GDMCustomEvent evt)
        {
            string evtName = GetEventName(evt);
            return LocaleOptions.Instance.AlwaysCapitalizeNouns() ? evtName : evtName.ToLower();
        }

        public static string GetEventName(GDMCustomEvent evt)
        {
            if (evt == null)
                throw new ArgumentNullException(nameof(evt));

            var eventDef = AppHost.EventDefinitions.Find(evt);
            string result = (eventDef != null) ? eventDef.DisplayName : evt.GetTagName();
            return result;
        }

        public static string GetEventPlaceAndAttributeValues(GDMCustomEvent evt)
        {
            string st = evt.HasPlace ? evt.Place.StringValue : string.Empty;

            if (evt.StringValue != "") {
                st = st + " [" + evt.StringValue + "]";
            }

            return st;
        }

        public static string GetAttributeStr(GDMIndividualAttribute iAttr)
        {
            if (iAttr == null)
                throw new ArgumentNullException(nameof(iAttr));

            string st = GetEventName(iAttr);

            string place = string.Empty;
            if (iAttr.HasPlace) {
                place = iAttr.Place.StringValue;
                if (place != "") {
                    place = string.Concat(" [", place, "]");
                }
            }
            return string.Concat(st, ": ", iAttr.StringValue, place);
        }

        public static string GetEventStr(GDMCustomEvent evt)
        {
            string st = GetEventName(evt);
            string dt = GEDCOMEventToDateStr(evt, GlobalOptions.Instance.DefDateFormat, false);

            string attrVal = (IsAttribute(evt) && !string.IsNullOrEmpty(evt.StringValue)) ? string.Format(" `{0}`", evt.StringValue) : string.Empty;

            string result = string.Concat(dt, ": ", st, attrVal, ".");
            if (evt.HasPlace && evt.Place.StringValue != "") {
                result = string.Concat(result, " ", LangMan.LS(LSID.Place), ": ", evt.Place.StringValue);
            }
            return result;
        }

        public static string GetEventDesc(GDMTree tree, GDMCustomEvent evt, bool hyperLink = true, bool shortenDatesOpt = false)
        {
            if (evt == null)
                throw new ArgumentNullException(nameof(evt));

            var globOpts = GlobalOptions.Instance;
            string dt = GEDCOMEventToDateStr(evt, globOpts.DefDateFormat, globOpts.ShowDatesSign, globOpts.TreeChartOptions.ShortenDates && shortenDatesOpt);

            string place = string.Empty;
            if (evt.HasPlace) {
                place = evt.Place.StringValue;
                GDMLocationRecord location = tree.GetPtrValue<GDMLocationRecord>(evt.Place.Location);

                if (place != "" && location != null && hyperLink) {
                    place = GKInfoPanel.HyperLink(location.XRef, place);
                }
            }

            string result;

            if (dt == "" && place == "") {
                result = "?";
            } else {
                if (dt == "") {
                    result = place;
                } else {
                    if (place == "") {
                        result = dt;
                    } else {
                        result = dt + ", " + place;
                    }
                }
            }

            return result;
        }

        public static string GetEventCause(GDMCustomEvent evt)
        {
            if (evt == null)
                throw new ArgumentNullException(nameof(evt));

            string result = evt.Cause;

            if (!string.IsNullOrEmpty(evt.Agency)) {
                if (result != "") {
                    result += " ";
                }
                result = string.Concat(result, "[", evt.Agency, "]");
            }

            return result;
        }

        public static string GetAgeDisplayStr(GDMAge age)
        {
            if (age == null || age.IsEmpty())
                return string.Empty;

            //string displayFormat = "R ### y ## m ### d";
            string displayFormat = LangMan.LS(LSID.AgeDisplayFormat);

            var fmtParts = displayFormat.Split(' ');
            var resParts = new string[fmtParts.Length];

            int valIdx = 0;
            bool hasVal = false;
            int resIdx = 0;
            for (int i = 0; i < fmtParts.Length; i++) {
                var mp = fmtParts[i];

                if (mp.StartsWith("R")) {
                    resParts[resIdx++] = GEDCOMConsts.AgeRelatives[age.Relative + 1];
                } else if (mp.StartsWith("#")) {
                    int val = 0;
                    switch (valIdx) {
                        case 0: val = age.Years; break;
                        case 1: val = age.Months; break;
                        case 2: val = age.Days; break;
                    }
                    valIdx++;

                    if (val > 0) {
                        resParts[resIdx++] = val.ToString(mp);
                        hasVal = true;
                    }
                } else {
                    if (hasVal) {
                        resParts[resIdx - 1] += mp;
                        hasVal = false;
                    }
                }
            }

            var result = string.Join(" ", resParts, 0, resIdx);
            return result;
        }

        public static string GetAgeDisplayStr(GDMCustomEvent evt)
        {
            if (evt is GDMIndividualEventDetail indiEvent && indiEvent.HasAge) {
                return GetAgeDisplayStr(indiEvent.Age);
            } else if (evt is GDMFamilyEvent famEvent && (famEvent.HasHusbandAge || famEvent.HasWifeAge)) {
                var husbAgeStr = GetAgeDisplayStr(famEvent.HusbandAge);
                var wifeAgeStr = GetAgeDisplayStr(famEvent.WifeAge);
                return $"{LangMan.LS(LSID.Husband)}: {husbAgeStr}, {LangMan.LS(LSID.Wife)}: {wifeAgeStr}";
            }

            return string.Empty;
        }

        public static GDMIndividualEvent CreateIndividualEvent(IGDMRecordWithEvents record, GDMCustomDate newDate, string eventType, bool findEmptyOrSame = false)
        {
            GDMIndividualEvent resultEvent = null;

            if (findEmptyOrSame) {
                int sameYear = (newDate is GDMDate dtx) ? dtx.Year : -1;

                for (int i = 0, num = record.Events.Count; i < num; i++) {
                    var evt = record.Events[i];
                    if (evt.GetTagName() == eventType && evt is GDMIndividualEvent indiEvent) {
                        if (evt.IsEmpty() || (evt.Date.Value is GDMDate evtDate && (evtDate.Year == sameYear && evtDate.Month == 0 && evtDate.Day == 0))) {
                            resultEvent = indiEvent;
                            break;
                        }
                    }
                }
            }

            if (resultEvent == null) {
                resultEvent = new GDMIndividualEvent();
                resultEvent.SetName(eventType);
                record.Events.Add(resultEvent);

                // TODO: position for event in list!
            }

            resultEvent.Date.ParseString(newDate.StringValue);

            return resultEvent;
        }

        #endregion

        #region Date functions

        private static char[] ExtractSeparators(string pattern)
        {
            if (string.IsNullOrEmpty(pattern))
                return Array.Empty<char>();

            string specifiersPattern = @"(d{1,4}|M{1,4}|y{1,5})";
            string separatorsOnly = Regex.Replace(pattern, specifiersPattern, "");

            //return separatorsOnly.Distinct().Where(s => !Char.IsWhiteSpace(s)).ToArray();

            if (separatorsOnly.Length == 0)
                return Array.Empty<char>();

            char[] buffer = new char[separatorsOnly.Length];
            int uniqueCount = 0;

            for (int i = 0; i < separatorsOnly.Length; i++) {
                char current = separatorsOnly[i];
                if (char.IsWhiteSpace(current)) continue;

                bool alreadyAdded = false;
                for (int j = 0; j < uniqueCount; j++) {
                    if (buffer[j] == current) {
                        alreadyAdded = true;
                        break;
                    }
                }

                if (!alreadyAdded) {
                    buffer[uniqueCount++] = current;
                }
            }

            char[] result = new char[uniqueCount];
            Array.Copy(buffer, result, uniqueCount);
            return result;
        }

        public static string GetDateMask(string regionalDatePattern)
        {
            // "00/00/0000"
            string result = regionalDatePattern.Replace('d', '0').Replace('m', '0').Replace('y', '0');
            return result;
        }

        public static string GetShortDatePattern()
        {
            var culture = CultureInfo.CurrentCulture; // work
            //var culture = new CultureInfo("en-US"); // debug
            //var culture = new CultureInfo("hu-HU"); // debug

            var dtf = culture.DateTimeFormat;

            // Wow! If ShortDatePattern is set to "dd.MM.yyyy", then DateSeparator = ".",
            // but if ShortDatePattern = "ddd dd.MM.yyyy", then the DateSeparator string = " "!
            var dateSeparators = ExtractSeparators(dtf.ShortDatePattern); // dtf.DateSeparator.ToCharArray();

            // may contain a period, a dash, and a slash
            var result = dtf.ShortDatePattern.ToLowerInvariant();
            Logger.WriteInfo(string.Format("ShortDatePattern: {0}", result));

            // for "ddd dd.MM.yyyy" format (with week day)
            if (result.Contains("ddd ")) {
                result = result.Replace("ddd ", "");
            }

            // normalize
            string[] parts = result.Split(dateSeparators, StringSplitOptions.RemoveEmptyEntries);
            for (int i = 0; i < parts.Length; i++) {
                string part = parts[i];
                char firstChar = part[0];
                switch (firstChar) {
                    case 'd':
                    case 'm':
                        if (part.Length < 2) {
                            part = part.PadRight(2, firstChar);
                        }
                        break;

                    case 'y':
                        if (part.Length < 4) {
                            part = part.PadRight(4, firstChar);
                        }
                        break;
                }
                parts[i] = part;
            }
            result = string.Join("/", parts);

            return result;
        }

        /// <summary>
        /// The result of the function is a "normalized date", delimited by '.' and fixed order of parts: "dd.mm.yyyy".
        /// The pattern and regional date contain the delimiter '/'.
        /// The pattern defines the position of the parts in a regional date format.
        /// </summary>
        /// <param name="regionalDate">date similar "01/20/1970"</param>
        /// <param name="pattern">pattern similar "mm/dd/yyyy"</param>
        /// <returns>normalized date as "dd.mm.yyyy"</returns>
        public static string GetNormalizeDate(string regionalDate, string pattern)
        {
            try {
                string[] resultParts = new string[3];

                if (!string.IsNullOrEmpty(regionalDate)) {
                    string[] regionalParts = regionalDate.Split('/');
                    string[] patternParts = pattern.Split('/');

                    for (int i = 0; i < patternParts.Length; i++) {
                        string part = patternParts[i];
                        switch (part[0]) {
                            case 'd':
                                resultParts[0] = regionalParts[i];
                                break;

                            case 'm':
                                resultParts[1] = regionalParts[i];
                                break;

                            case 'y':
                                resultParts[2] = regionalParts[i];
                                break;
                        }
                    }
                }

                string result = string.Join(".", resultParts);
                return result;
            } catch (Exception ex) {
                Logger.WriteError(string.Format("GKUtils.GetNormalizeDate({0}, {1})", regionalDate, pattern), ex);
                return string.Empty;
            }
        }

        /// <summary>
        /// The result of the function is a "regional date", delimited by '/' and regional order of parts: "mm/dd/yyyy"
        /// or any other. The pattern and regional date contain the delimiter '/'.
        /// The pattern defines the position of the parts in a regional date format.
        /// </summary>
        /// <param name="normalizeDate">date with format "dd.mm.yyyy"</param>
        /// <param name="pattern">pattern similar "mm/dd/yyyy"</param>
        /// <returns>regional date as "mm/dd/yyyy"</returns>
        public static string GetRegionalDate(string normalizeDate, string pattern)
        {
            if (string.IsNullOrEmpty(normalizeDate)) return string.Empty;

            try {
                string[] normalizeParts = normalizeDate.Split('.');
                string[] patternParts = pattern.Split('/');
                string[] resultParts = new string[3];

                for (int i = 0; i < patternParts.Length; i++) {
                    string part = patternParts[i];
                    switch (part[0]) {
                        case 'd':
                            resultParts[i] = normalizeParts[0];
                            break;

                        case 'm':
                            resultParts[i] = normalizeParts[1];
                            break;

                        case 'y':
                            resultParts[i] = normalizeParts[2];
                            break;
                    }
                }

                string result = string.Join("/", resultParts);
                return result;
            } catch (Exception ex) {
                Logger.WriteError(string.Format("GKUtils.GetRegionalDate({0}, {1})", normalizeDate, pattern), ex);
                return string.Empty;
            }
        }

        public static string GetDateDisplayString(GDMCustomDate date)
        {
            string result;

            if (date == null) {
                result = string.Empty;
            } else {
                GlobalOptions glob = GlobalOptions.Instance;
                result = date.GetDisplayString(glob.DefDateFormat, glob.ShowDatesSign, glob.ShowDatesCalendar);
            }

            return result;
        }

        public static string GEDCOMEventToDateStr(GDMCustomEvent evt, DateFormat format, bool sign, bool shorten = false)
        {
            return (evt == null) ? string.Empty : evt.Date.GetDisplayString(format, sign, false, shorten);
        }

        public static string CompactDate(string date)
        {
            string result = date;
            while (result.IndexOf("__.") == 0) result = result.Remove(0, 3);
            return result;
        }

        public static GDMCustomDate GetBirthDate(GDMIndividualRecord iRec)
        {
            if (iRec == null) return null;

            GDMCustomEvent evt = iRec.FindEvent(GEDCOMTagType.BIRT);
            GDMCustomDate result = ((evt == null) ? null : evt.Date.Value);
            return result;
        }

        public static string GetBirthDate(GDMIndividualRecord iRec, DateFormat dateFormat, bool compact)
        {
            if (iRec == null) return string.Empty;

            GDMCustomEvent evt = iRec.FindEvent(GEDCOMTagType.BIRT);
            string result = ((evt == null) ? "" : GEDCOMEventToDateStr(evt, dateFormat, false));
            if (compact) result = CompactDate(result);
            return result;
        }

        public static string GetDeathDate(GDMIndividualRecord iRec, DateFormat dateFormat, bool compact)
        {
            if (iRec == null) return string.Empty;

            GDMCustomEvent evt = iRec.FindEvent(GEDCOMTagType.DEAT);
            string result = ((evt == null) ? "" : GEDCOMEventToDateStr(evt, dateFormat, false));
            if (compact) result = CompactDate(result);
            return result;
        }

        public static string GetLifeStr(GDMIndividualRecord iRec)
        {
            if (iRec == null) return string.Empty;

            string result = " (";

            string ds = GetBirthDate(iRec, GlobalOptions.Instance.DefDateFormat, false);
            if (ds == "") {
                ds = "?";
            }
            result += ds;

            ds = GetDeathDate(iRec, GlobalOptions.Instance.DefDateFormat, false);
            if (ds == "") {
                GDMCustomEvent ev = iRec.FindEvent(GEDCOMTagType.DEAT);
                if (ev != null) {
                    ds = "?";
                }
            }

            if (ds != "") {
                result = result + " - " + ds;
            }

            result += ")";
            return result;
        }

        public static void GetEventDatePlace(GDMIndividualRecord iRec, string eventName, DateFormat dateFormat,
                                             bool compact, bool markUnkDate, out string dateStr, out string placeStr)
        {
            dateStr = string.Empty;
            placeStr = string.Empty;

            if (iRec != null) {
                GDMCustomEvent evt = iRec.FindEvent(eventName);
                if (evt != null) {
                    dateStr = GEDCOMEventToDateStr(evt, dateFormat, false);
                    if (dateStr != "") {
                        if (compact) dateStr = CompactDate(dateStr);
                    }
                    if (dateStr == "" && markUnkDate) {
                        dateStr = "?";
                    }

                    placeStr = GetPlaceStr(evt, false);
                }
            }
        }

        public static string GetPedigreeLifeStr(GDMIndividualRecord iRec, PedigreeFormat fmt)
        {
            if (iRec == null)
                throw new ArgumentNullException(nameof(iRec));

            string result = "";

            switch (fmt) {
                case PedigreeFormat.Excess: {
                        string ds = GetBirthDate(iRec, GlobalOptions.Instance.DefDateFormat, true);
                        if (ds == "") {
                            ds = "?";
                        }
                        result += ds;
                        ds = GetDeathDate(iRec, GlobalOptions.Instance.DefDateFormat, true);
                        if (ds == "") {
                            GDMCustomEvent ev = iRec.FindEvent(GEDCOMTagType.DEAT);
                            if (ev != null) {
                                ds = "?";
                            }
                        }
                        if (ds != "") {
                            result = result + " - " + ds;
                        }
                    }
                    break;

                case PedigreeFormat.Compact: {
                        string ds, ps;

                        GetEventDatePlace(iRec, GEDCOMTagName.BIRT, GlobalOptions.Instance.DefDateFormat, true, true, out ds, out ps);
                        if (ps != "") {
                            if (ds != "") {
                                ds += ", ";
                            }
                            ds += ps;
                        }
                        if (ds != "") {
                            ds = ImportUtils.STD_BIRTH_SIGN + ds;
                        }
                        result += ds;

                        GetEventDatePlace(iRec, GEDCOMTagName.DEAT, GlobalOptions.Instance.DefDateFormat, true, true, out ds, out ps);
                        if (ps != "") {
                            if (ds != "") {
                                ds += ", ";
                            }
                            ds += ps;
                        }
                        if (ds != "") {
                            ds = ImportUtils.STD_DEATH_SIGN + ds;
                            result = result + " " + ds;
                        }
                    }
                    break;
            }

            result = result.Trim();
            result = (result == "") ? "" : " (" + result + ")";
            return result;
        }

        public static int GetChronologicalYear(GDMDateValue dateVal)
        {
            return (dateVal == null) ? 0 : dateVal.GetChronologicalYear();
        }

        public static int GetChronologicalYear(GDMCustomEvent evt)
        {
            return (evt == null) ? 0 : evt.Date.GetChronologicalYear();
        }

        /// <summary>
        /// Calculate the difference in years between two dates.
        /// </summary>
        /// <param name="ev1">Starting event.</param>
        /// <param name="ev2">End event.</param>
        /// <param name="inference">If the 'inference' argument is given, then if there is no end date, it is possible to use the current year.</param>
        /// <returns></returns>
        public static int GetEventsYearsDiff(GDMCustomEvent ev1, GDMCustomEvent ev2, bool inference)
        {
            int result = -1;

            try {
#if !CALENDAR_DIFFERENCE_YEARS
                int dt1 = GetChronologicalYear(ev1);
                int dt2 = GetChronologicalYear(ev2);

                if (currentEnd && dt2 == 0) {
                    dt2 = DateTime.Now.Year;
                }

                if (dt1 != 0 && dt2 != 0) {
                    result = Math.Abs(dt2 - dt1);
                }
#else
                var udn1 = (ev1 == null) ? UDN.Unknown : ev1.Date.GetUDN();
                if (udn1.HasKnownYear()) {
                    DateTime dt1 = udn1.GetGregorianDateTime();

                    var udn2 = (ev2 == null) ? UDN.Unknown : ev2.Date.GetUDN();
                    DateTime dt2;
                    if (udn2.HasKnownYear()) {
                        dt2 = udn2.GetGregorianDateTime();
                        result = GetDifferenceInYears(dt1, dt2);
                    } else {
                        if (inference) {
                            dt2 = DateTime.Now;
                            result = GetDifferenceInYears(dt1, dt2);
                        }
                    }
                }
#endif
            } catch (Exception ex) {
                Logger.WriteError("GKUtils.GetEventsYearsDiff()", ex);
            }

            return result;
        }

        public static int GetDifferenceInYears(DateTime startDate, DateTime endDate)
        {
            int offset = ((endDate.Month > startDate.Month) || (endDate.Month == startDate.Month && endDate.Day >= startDate.Day)) ? 1 : 0;
            int diff = endDate.Year - startDate.Year - 1 + offset;
            return (diff < 0) ? 0 : diff;
        }

        public static string GetLifeExpectancyStr(GDMIndividualRecord iRec)
        {
            int result = GetLifeExpectancy(iRec);
            return (result == -1) ? "" : result.ToString();
        }

        public static int GetLifeExpectancy(GDMIndividualRecord iRec)
        {
            int result = -1;
            if (iRec == null) return result;

            try {
                var lifeDates = iRec.GetLifeEvents();
                result = GetEventsYearsDiff(lifeDates.BirthEvent, lifeDates.DeathEvent, false);
            } catch (Exception ex) {
                Logger.WriteError("GKUtils.GetLifeExpectancy()", ex);
            }

            return result;
        }

        public static string GetAgeStr(GDMIndividualRecord iRec, int toYear)
        {
            int result = GetAge(iRec, toYear);
            return (result == -1) ? "" : result.ToString();
        }

        public static int GetAge(GDMIndividualRecord iRec, int toYear)
        {
            int result = -1;
            if (iRec == null) return result;

            try {
                var lifeDates = iRec.GetLifeEvents();
                result = GetAgeLD(lifeDates, toYear);
            } catch (Exception ex) {
                Logger.WriteError("GKUtils.GetAge()", ex);
            }

            return result;
        }

        public static int GetAgeLD(GDMIndividualRecord.LifeEvents lifeDates, int toYear)
        {
            int result = -1;
            if (lifeDates == null) return result;

            try {
                if (toYear == -1) {
                    result = GetEventsYearsDiff(lifeDates.BirthEvent, lifeDates.DeathEvent, lifeDates.DeathEvent == null);
                } else {
                    int birthYear = GetChronologicalYear(lifeDates.BirthEvent);
                    if (birthYear != 0) {
                        result = toYear - birthYear;
                    }
                }
            } catch (Exception ex) {
                Logger.WriteError("GKUtils.GetAgeLD()", ex);
            }

            return result;
        }

        public static GDMCustomDate GetMarriageDate(GDMFamilyRecord fRec)
        {
            if (fRec == null) {
                return null;
            }

            GDMCustomEvent evt = fRec.FindEvent(GEDCOMTagType.MARR);
            return ((evt == null) ? null : evt.Date.Value);
        }

        public static string GetMarriageDateStr(GDMFamilyRecord fRec, DateFormat dateFormat, bool sign = false, bool showCalendar = false, bool shorten = false)
        {
            GDMCustomDate date = GetMarriageDate(fRec);
            return (date == null) ? string.Empty : date.GetDisplayString(dateFormat, sign, showCalendar, shorten);
        }

        /// <summary>
        /// Get number of days remained until the birthday of the specified
        /// person.
        /// </summary>
        /// <param name="iRec">A person record to check.</param>
        /// <returns>Number of days remained until the birthday of
        /// the <paramref name="iRec" />. The caller must ignore this value if
        /// the method returns -1.</returns>
        public static int GetDaysForBirth(GDMIndividualRecord iRec, bool onlyAlive, out int years, out bool anniversary)
        {
            int distance = -1;
            years = 0;
            anniversary = false;

            if (iRec == null) return distance;

            GDMCustomEvent evt;

            if (onlyAlive) {
                evt = iRec.FindEvent(GEDCOMTagType.DEAT);
                if (evt != null) return distance;
            }

            evt = iRec.FindEvent(GEDCOMTagType.BIRT);
            if (evt == null) return distance;

            var dt = evt.Date.Value as GDMDate;
            if (dt == null || !dt.IsValidDate()) return distance;

            distance = GetDaysFor(dt, DateTime.Now, out years, out anniversary);
            return distance;
        }

        public static int GetDaysFor(GDMDate dt, DateTime dtNow, out int years, out bool anniversary)
        {
            int distance = -1;
            years = 0;
            anniversary = false;

            try {
                if (dt != null && dt.IsValidDate()) {
                    int bdY = dt.Year;
                    int bdM = dt.Month;
                    int bdD = dt.Day;

                    int curY = dtNow.Year;
                    int curM = dtNow.Month;
                    int curD = dtNow.Day;

                    double bdN = bdM * 100 + bdD;
                    double curN = curM * 100 + curD;

                    if (bdN >= curN) {
                        years = curY - bdY;
                        anniversary = (years % 10 == 0) || (years % 25 == 0);

                        bdY = (bdN < curN) ? (curY + 1) : curY;
                        // There are valid birthdays on February 29th in leap years.
                        // For other years, we need a correction for an acceptable day.
                        if (bdD == 29 && bdM == 2 && !DateTime.IsLeapYear(bdY)) {
                            bdD -= 1;
                        }

                        distance = DateHelper.DaysBetween(dtNow.Date, new DateTime(bdY, bdM, bdD));
                    }
                }
            } catch (Exception ex) {
                Logger.WriteError("GKUtils.GetDaysFor()", ex);
            }

            return distance;
        }

        public static string GetCalendarSign(GDMCalendar calendar)
        {
            var globOptions = GlobalOptions.Instance;
            int ix = (int)calendar;
            if (!globOptions.LocalizedCalendarSignatures) {
                return GKData.DateCalendars[ix].Sign;
            } else {
                string signs = LangMan.LS(LSID.LocalizedCalendarSignaturesValues);
                string[] parts = signs.Split('|');
                return " " + ((ix < parts.Length) ? parts[ix] : GKData.DateCalendars[ix].Sign);
            }
        }

        #endregion

        #region Places functions

        public static string GetBirthPlace(GDMIndividualRecord iRec)
        {
            return (iRec == null) ? string.Empty : GetPlaceStr(iRec.FindEvent(GEDCOMTagType.BIRT), false);
        }

        public static string GetDeathPlace(GDMIndividualRecord iRec)
        {
            return (iRec == null) ? string.Empty : GetPlaceStr(iRec.FindEvent(GEDCOMTagType.DEAT), false);
        }

        public static string GetResidencePlace(GDMIndividualRecord iRec, bool includeAddress)
        {
            return (iRec == null) ? string.Empty : GetPlaceStr(iRec.FindEvent(GEDCOMTagType.RESI), includeAddress);
        }

        public static readonly char[] PLACE_DELIMITERS = new char[] { ',' };

        public static string GetPlaceWAStr(IGDMStructWithPlace swp, bool onlyLocality = false)
        {
            if (swp == null || !swp.HasPlace) return string.Empty;

            string result = swp.Place.StringValue;

            if (!string.IsNullOrEmpty(result) && onlyLocality) {
                string[] placeParts = result.Split(PLACE_DELIMITERS, StringSplitOptions.None);
                if (placeParts.Length > 1) {
                    bool reverseOrder = GlobalOptions.Instance.ReversePlaceEntitiesOrder;
                    result = ((reverseOrder) ? placeParts[0] : placeParts[placeParts.Length - 1]).Trim();
                }
            }

            return result;
        }

        public static string GetPlaceStr(GDMCustomEvent evt, bool includeAddress, bool onlyLocality = false)
        {
            if (evt == null) return string.Empty;

            string result = GetPlaceWAStr(evt, onlyLocality);

            if (includeAddress) {
                string resi = evt.StringValue;

                if (evt.HasAddress) {
                    string addrText = evt.Address.Lines.Text.Trim();
                    if (resi != "" && addrText != "") {
                        resi += ", ";
                    }
                    resi += addrText;
                }

                if (resi != "") {
                    result = result + " [" + resi + "]";
                }
            }

            return result;
        }

        public static string GetLocationNameExt(GDMLocationRecord locRec, GDMCustomDate date)
        {
            try {
                if (GlobalOptions.Instance.ExtendedLocations) {
                    return locRec.GetNameByDate(date, true);
                } else {
                    return locRec.LocationName;
                }
            } catch (Exception ex) {
                Logger.WriteError("GKUtils.GetLocationNameExt()", ex);
                return locRec.LocationName;
            }
        }

        #endregion

        #region Individual functions

        public static int GetAncestorsCount(GDMTree tree, GDMIndividualRecord iRec, int ancestorsLimit = -1)
        {
            var indiCounters = new GKVarCache<GDMIndividualRecord, int>(-1);
            return GetAncestorsCount(tree, iRec, indiCounters, 0, ancestorsLimit);
        }

        private static int GetAncestorsCount(GDMTree tree, GDMIndividualRecord iRec, GKVarCache<GDMIndividualRecord, int> counters, int gen, int ancestorsLimit)
        {
            if (ancestorsLimit != -1 && gen > ancestorsLimit) return 0;

            int result = 0;

            if (iRec != null) {
                int val = counters[iRec];

                if (val < 0) {
                    val = 1;

                    GDMFamilyRecord family = tree.GetParentsFamily(iRec);
                    if (family != null) {
                        GDMIndividualRecord anc;

                        anc = tree.GetPtrValue(family.Husband);
                        val += GetAncestorsCount(tree, anc, counters, gen + 1, ancestorsLimit);

                        anc = tree.GetPtrValue(family.Wife);
                        val += GetAncestorsCount(tree, anc, counters, gen + 1, ancestorsLimit);
                    }

                    counters[iRec] = val;
                }

                result = val;
            }

            return result;
        }

        public static int GetDescendantsCount(GDMTree tree, GDMIndividualRecord iRec, int descendantsLimit = -1)
        {
            var indiCounters = new GKVarCache<GDMIndividualRecord, int>(-1);
            return GetDescendantsCount(tree, iRec, indiCounters, 0, descendantsLimit);
        }

        private static int GetDescendantsCount(GDMTree tree, GDMIndividualRecord iRec, GKVarCache<GDMIndividualRecord, int> counters, int gen, int descendantsLimit)
        {
            if (descendantsLimit != -1 && gen > descendantsLimit) return 0;

            int result = 0;

            if (iRec != null) {
                int val = counters[iRec];
                if (val < 0) {
                    val = 1;

                    int num = iRec.SpouseToFamilyLinks.Count;
                    for (int i = 0; i < num; i++) {
                        GDMFamilyRecord family = tree.GetPtrValue(iRec.SpouseToFamilyLinks[i]);

                        int num2 = family.Children.Count;
                        for (int j = 0; j < num2; j++) {
                            GDMIndividualRecord child = tree.GetPtrValue(family.Children[j]);
                            val += GetDescendantsCount(tree, child, counters, gen + 1, descendantsLimit);
                        }
                    }
                    counters[iRec] = val;
                }
                result = val;
            }

            return result;
        }

        private static int GetDescGens_Recursive(GDMTree tree, GDMIndividualRecord iRec)
        {
            int result = 0;

            if (iRec != null) {
                int max = 0;

                int num = iRec.SpouseToFamilyLinks.Count;
                for (int i = 0; i < num; i++) {
                    GDMFamilyRecord family = tree.GetPtrValue(iRec.SpouseToFamilyLinks[i]);

                    int num2 = family.Children.Count;
                    for (int j = 0; j < num2; j++) {
                        GDMIndividualRecord child = tree.GetPtrValue(family.Children[j]);
                        int res = GetDescGens_Recursive(tree, child);
                        if (max < res) {
                            max = res;
                        }
                    }
                }
                result = 1 + max;
            }

            return result;
        }

        public static int GetDescGenerations(GDMTree tree, GDMIndividualRecord iRec)
        {
            return GetDescGens_Recursive(tree, iRec) - 1;
        }

        public static int GetMarriagesCount(GDMIndividualRecord iRec)
        {
            int result = ((iRec == null) ? 0 : iRec.SpouseToFamilyLinks.Count);
            return result;
        }

        public static int GetSpousesDiff(GDMTree tree, GDMFamilyRecord fRec)
        {
            int result = -1;

            try {
                if (fRec != null) {
                    GDMIndividualRecord husb = tree.GetPtrValue(fRec.Husband);
                    GDMIndividualRecord wife = tree.GetPtrValue(fRec.Wife);

                    if (husb != null && wife != null) {
                        GDMCustomEvent evH = husb.FindEvent(GEDCOMTagType.BIRT);
                        GDMCustomEvent evW = wife.FindEvent(GEDCOMTagType.BIRT);

                        result = GetEventsYearsDiff(evH, evW, false);
                    }
                }
            } catch (Exception ex) {
                Logger.WriteError("GKUtils.GetSpousesDiff()", ex);
            }

            return result;
        }

        public static GDMIndividualRecord GetFirstborn(GDMTree tree, GDMIndividualRecord iRec)
        {
            GDMIndividualRecord iChild = null;
            if (iRec == null) return iChild;

            try {
                int firstYear = 0;

                int num = iRec.SpouseToFamilyLinks.Count;
                for (int i = 0; i < num; i++) {
                    GDMFamilyRecord family = tree.GetPtrValue(iRec.SpouseToFamilyLinks[i]);
                    if (family == null) continue;

                    int num2 = family.Children.Count;
                    for (int j = 0; j < num2; j++) {
                        GDMIndividualRecord child = tree.GetPtrValue(family.Children[j]);
                        if (child == null) continue;

                        GDMCustomEvent evt = child.FindEvent(GEDCOMTagType.BIRT);
                        if (evt == null) continue;

                        int childYear = evt.GetChronologicalYear();

                        if (firstYear == 0) {
                            firstYear = childYear;
                            iChild = child;
                        } else {
                            if (firstYear > childYear) {
                                firstYear = childYear;
                                iChild = child;
                            }
                        }
                    }
                }
            } catch (Exception ex) {
                Logger.WriteError("GKUtils.GetFirstborn()", ex);
            }
            return iChild;
        }

        public static int GetFirstbornAge(GDMIndividualRecord iRec, GDMIndividualRecord iChild)
        {
            int result = 0;
            if (iRec == null || iChild == null) return result;

            try {
                GDMCustomEvent evt = iRec.FindEvent(GEDCOMTagType.BIRT);
                if (evt == null) return result;
                int parentYear = evt.GetChronologicalYear();

                evt = iChild.FindEvent(GEDCOMTagType.BIRT);
                if (evt == null) return result;
                int childYear = evt.GetChronologicalYear();

                if (parentYear != 0 && childYear != 0) {
                    result = (childYear - parentYear);
                }
            } catch (Exception ex) {
                Logger.WriteError("GKUtils.GetFirstbornAge()", ex);
            }
            return result;
        }

        public static int GetMarriageAge(GDMTree tree, GDMIndividualRecord iRec)
        {
            int result = 0;
            if (iRec == null) return result;

            try {
                int firstYear = 0;

                GDMCustomEvent evt = iRec.FindEvent(GEDCOMTagType.BIRT);
                if (evt != null) {
                    int mainYear = evt.GetChronologicalYear();

                    int num = iRec.SpouseToFamilyLinks.Count;
                    for (int i = 0; i < num; i++) {
                        GDMFamilyRecord family = tree.GetPtrValue(iRec.SpouseToFamilyLinks[i]);
                        if (family == null) continue;

                        GDMCustomEvent marrEvt = family.FindEvent(GEDCOMTagType.MARR);
                        if (marrEvt == null) continue;

                        int spouseYear = marrEvt.GetChronologicalYear();

                        if (firstYear == 0) {
                            firstYear = spouseYear;
                        } else {
                            if (firstYear > spouseYear) {
                                firstYear = spouseYear;
                            }
                        }
                    }

                    if (mainYear != 0 && firstYear != 0) {
                        result = (firstYear - mainYear);
                    }
                }
            } catch (Exception ex) {
                Logger.WriteError("GKUtils.GetMarriageAge()", ex);
            }
            return result;
        }

        public static string GetGroupsStr(GDMTree tree, GDMIndividualRecord iRec)
        {
            var result = new StringBuilder();

            if (iRec.HasGroups) {
                var groups = iRec.Groups;
                int count = groups.Count;
                for (int idx = 0; idx < count; idx++) {
                    GDMGroupRecord grp = tree.GetPtrValue<GDMGroupRecord>(groups[idx]);
                    if (grp != null) {
                        if (idx > 0)
                            result.Append("; ");

                        result.Append(grp.GroupName);
                    }
                }
            }

            return result.ToString();
        }

        public static string GetCallNumbersStr(GDMRepositoryCitation repCit)
        {
            var result = new StringBuilder();

            if (repCit.HasCallNumbers) {
                var list = repCit.CallNumbers;
                int count = list.Count;
                for (int idx = 0; idx < count; idx++) {
                    var callNum = list[idx];
                    if (!string.IsNullOrEmpty(callNum.StringValue)) {
                        if (idx > 0)
                            result.Append("; ");

                        result.Append(callNum.StringValue);
                    }
                }
            }

            return result.ToString();
        }

        /*
            0 – unreliable evidence
            1 – questionable reliability of evidence
            2 – secondary evidence
            3 – primary evidence
        */
        private static readonly float[] CA_VALUES = new float[] { 0.40f, 0.60f, 0.80f, 1.0f };

        private static void GetCertaintyVars(IGDMStructWithSourceCitations str, CertaintyAlgorithm algorithm, ref float result, ref float wsum)
        {
            for (int k = 0, num = str.SourceCitations.Count; k < num; k++) {
                var cit = str.SourceCitations[k];
                int ca = cit.GetValidCertaintyAssessment();
                float value = CA_VALUES[ca];

                switch (algorithm) {
                    case CertaintyAlgorithm.WeightedAverage:
                        int weight = (ca + 1);
                        result += (value * weight);
                        wsum += weight;
                        break;
                    case CertaintyAlgorithm.Average:
                        result += value;
                        wsum += 1;
                        break;
                    case CertaintyAlgorithm.Minimum:
                        result = Math.Min(result, value);
                        break;
                    case CertaintyAlgorithm.Maximum:
                        result = Math.Max(result, value);
                        break;
                }
            }
        }

        public static float GetCertaintyAssessment(IGDMRecordWithEvents record)
        {
            CertaintyAlgorithm algorithm = GlobalOptions.Instance.CertaintyAlgorithm;

            // variables initialization
            float result = 0;
            float wsum = 0;
            switch (algorithm) {
                case CertaintyAlgorithm.WeightedAverage:
                case CertaintyAlgorithm.Average:
                    result = 0;
                    wsum = 0;
                    break;

                case CertaintyAlgorithm.Minimum:
                    result = 1;
                    break;

                case CertaintyAlgorithm.Maximum:
                    result = 0;
                    break;
            }

            if (record.HasEvents) {
                for (int i = 0, num = record.Events.Count; i < num; i++) {
                    GDMCustomEvent evt = record.Events[i];
                    if (evt.HasSourceCitations) {
                        GetCertaintyVars(evt, algorithm, ref result, ref wsum);
                    }
                }
            }

            if (record.HasSourceCitations) {
                GetCertaintyVars(record, algorithm, ref result, ref wsum);
            }

            // result finalization
            switch (algorithm) {
                case CertaintyAlgorithm.WeightedAverage:
                case CertaintyAlgorithm.Average:
                    if (wsum != 0.0f) {
                        result /= wsum;
                    } else {
                        result = 0.0f;
                    }
                    break;

                case CertaintyAlgorithm.Minimum:
                case CertaintyAlgorithm.Maximum:
                    break;
            }

            return result;
        }

        #endregion

        #region Tree utils

        public static void PrepareHeader(GDMTree tree, string fileName, GEDCOMCharacterSet charSet, bool zeroRev)
        {
            GDMHeader header = tree.Header;

            string subm = header.Submitter.XRef;
            int oldRev = header.File.Revision;
            string uid = header.File.UID;
            GDMLanguageID langId = header.Language;
            string note = header.Note.Lines.Text.Trim();

            header.Clear();
            header.Source.StringValue = "GEDKeeper";
            header.ReceivingSystemName = "GEDKeeper";
            header.CharacterSet.Value = charSet;
            header.Language = langId;
            header.GEDCOM.Version = "5.5.1";
            header.GEDCOM.Form = "LINEAGE-LINKED";
            header.File.StringValue = Path.GetFileName(fileName);
            header.TransmissionDateTime = DateTime.Now;

            header.Source.Version = GKData.APP_FORMAT_CURVER.ToString();
            header.File.UID = uid;

            if (zeroRev) {
                header.File.Revision = 0;
            } else {
                header.File.Revision = oldRev + 1;
            }

            if (!string.IsNullOrEmpty(subm)) {
                header.Submitter.XRef = subm;
            }

            if (!string.IsNullOrEmpty(note)) {
                header.Note.Lines.Text = note;
            }
        }

        #endregion

        #region Folder functions

        public static string GetTempDir()
        {
            string tempPath;
            if (SysUtils.IsUnix())
                tempPath = Environment.GetEnvironmentVariable("TMP") ?? "/tmp";
            else
                tempPath = Environment.GetEnvironmentVariable("TEMP");

            return tempPath + Path.DirectorySeparatorChar;
        }

        public static string GetBinPath()
        {
#if NETCOREAPP
            string fn = Environment.ProcessPath;
#else
            var asm = SysUtils.GetExecutingAssembly();
            Module[] mods = asm.GetModules();
            string fn = mods[0].FullyQualifiedName;
#endif
            return Path.GetDirectoryName(fn) + Path.DirectorySeparatorChar;
        }

        public static string GetAppPath()
        {
            string result = Path.GetFullPath(Path.Combine(GetBinPath(), @".." + Path.DirectorySeparatorChar));
            return result;
        }

        public static string GetPluginsPath()
        {
            string appPath = GetAppPath();
            return appPath + "plugins" + Path.DirectorySeparatorChar;
        }

        public static string GetLangsPath()
        {
            string appPath = GetAppPath();
            return appPath + "locales" + Path.DirectorySeparatorChar;
        }

        public static string GetCulturesPath()
        {
            string appPath = GetLangsPath();
            return appPath + "cultures" + Path.DirectorySeparatorChar;
        }

        public static string GetBackgroundsPath()
        {
            string appPath = GetAppPath();
            return appPath + "backgrounds" + Path.DirectorySeparatorChar;
        }

        public static string GetExternalsPath()
        {
            string appPath = GetAppPath();
            return appPath + "externals" + Path.DirectorySeparatorChar;
        }

        public static string GetHomePath()
        {
            string homePath = Environment.GetFolderPath(Environment.SpecialFolder.Personal);
            return homePath + Path.DirectorySeparatorChar;
        }

        public static void CopyFile(FileInfo source, FileInfo target, IProgressController progressController)
        {
            using (var sourceStm = source.OpenRead()) {
                CopyFile(sourceStm, target, progressController);
            }
        }

        public static void CopyFile(Stream sourceStm, FileInfo target, IProgressController progressController)
        {
            const int bufferSize = 1024 * 1024; // 1MB
            byte[] buffer = new byte[bufferSize];
            int reportedProgress = 0, read = 0;
            long len = sourceStm.Length;
            float flen = len;

            using (var targetStm = target.OpenWrite()) {
                targetStm.SetLength(sourceStm.Length);
                for (long size = 0; size < len; size += read) {
                    if (progressController != null) {
                        int progress = (int)((size / flen) * 100);
                        if (progress != reportedProgress) {
                            reportedProgress = progress;
                            progressController.StepTo(reportedProgress);
                        }
                    }

                    read = sourceStm.Read(buffer, 0, bufferSize);
                    targetStm.Write(buffer, 0, read);
                }
            }
        }

        public static Stream LoadResourceStream(string resName)
        {
            return LoadResourceStream(typeof(GKUtils), resName);
        }

        public static Stream LoadResourceStream(Type baseType, string resName)
        {
            Assembly assembly = baseType.Assembly;
            return assembly.GetManifestResourceStream(resName);
        }

        public static string GetRelativePath(string fromFileName, string toFileName)
        {
            var fromPath = Path.GetDirectoryName(fromFileName) + Path.DirectorySeparatorChar;

            var fromUri = new Uri(fromPath);
            var toUri = new Uri(toFileName);

            var relativeUri = fromUri.MakeRelativeUri(toUri);
            var relativePath = Uri.UnescapeDataString(relativeUri.ToString());

            return relativePath.Replace('/', Path.DirectorySeparatorChar);
        }

        public static string GetImageFilter(bool svg)
        {
            string filter = LangMan.LS(LSID.TreeImagesFilter);

#if !NETCOREAPP
            // Emf is not supported by Eto.Drawing
            filter += LangMan.LS(LSID.EmfFilter);
#endif

            if (svg) {
                filter += LangMan.LS(LSID.SvgFilter);
            }

            return filter;
        }

        #endregion

        #region Show information summary

        public static StringList SearchPortraits(GDMTree tree, GDMMultimediaRecord mmRec)
        {
            var result = new StringList();

            int num = tree.RecordsCount;
            for (int i = 0; i < num; i++) {
                var rec = tree[i];
                if (rec.RecordType == GDMRecordType.rtIndividual) {
                    var iRec = rec as GDMIndividualRecord;

                    int num2 = iRec.MultimediaLinks.Count;
                    for (int k = 0; k < num2; k++) {
                        var mmLink = iRec.MultimediaLinks[k];
                        if (mmLink.XRef == mmRec.XRef /*&& mmLink.IsPrimary*/) {
                            string indiName = GetNameString(iRec, false);
                            ExtRect region = mmLink.CutoutPosition.Value;
                            result.AddObject(indiName, region);
                        }
                    }
                }
            }

            return result;
        }

        public static string GetSourceRepositories(GDMTree tree, GDMSourceRecord sourceRecord)
        {
            string repositories = string.Empty;
            foreach (GDMRepositoryCitation repoCit in sourceRecord.RepositoryCitations) {
                GDMRepositoryRecord repoRec = tree.GetPtrValue<GDMRepositoryRecord>(repoCit);
                if (repoRec == null || string.IsNullOrEmpty(repoRec.RepositoryName)) continue;

                if (repositories.Length != 0) {
                    repositories += ", ";
                }
                repositories += repoRec.RepositoryName;
            }
            return repositories;
        }

        #endregion

        #region Multimedia support (static)

        public static string GetStoreFolder(MultimediaKind mmKind)
        {
            string result = "";
            switch (mmKind) {
                case MultimediaKind.mkNone:
                    result = "unknown";
                    break;

                case MultimediaKind.mkImage:
                    result = "images";
                    break;

                case MultimediaKind.mkAudio:
                    result = "audio";
                    break;

                case MultimediaKind.mkText:
                    result = "texts";
                    break;

                case MultimediaKind.mkVideo:
                    result = "video";
                    break;

                case MultimediaKind.mkOffice:
                    result = "office";
                    break;

                case MultimediaKind.mkArchive:
                    result = "archives";
                    break;
            }
            return result + Path.DirectorySeparatorChar;
        }

        public static MultimediaKind GetMultimediaKind(GDMMultimediaFormat format)
        {
            switch (format) {
                case GDMMultimediaFormat.mfNone:
                    return MultimediaKind.mkNone;

                case GDMMultimediaFormat.mfBMP:
                case GDMMultimediaFormat.mfGIF:
                case GDMMultimediaFormat.mfJPG:
                case GDMMultimediaFormat.mfPCX: // .net isn't supports
                case GDMMultimediaFormat.mfTIF:
                case GDMMultimediaFormat.mfTGA: // .net isn't supports
                case GDMMultimediaFormat.mfPNG:
                case GDMMultimediaFormat.mfRAW: // .net isn't supports
                case GDMMultimediaFormat.mfPSD: // .net isn't supports
                case GDMMultimediaFormat.mfWEBP: // .net isn't supports
                    return MultimediaKind.mkImage;

                case GDMMultimediaFormat.mfTXT:
                case GDMMultimediaFormat.mfRTF:
                case GDMMultimediaFormat.mfHTM:
                    return MultimediaKind.mkText;

                case GDMMultimediaFormat.mfWAV:
                case GDMMultimediaFormat.mfMP3:
                case GDMMultimediaFormat.mfWMA:
                case GDMMultimediaFormat.mfMKA:
                    return MultimediaKind.mkAudio;

                case GDMMultimediaFormat.mfAVI:
                case GDMMultimediaFormat.mfMPG:
                case GDMMultimediaFormat.mfMP4:
                case GDMMultimediaFormat.mfOGV:
                case GDMMultimediaFormat.mfWMV:
                case GDMMultimediaFormat.mfMKV:
                case GDMMultimediaFormat.mfMOV:
                    return MultimediaKind.mkVideo;

                case GDMMultimediaFormat.mfPDF:
                case GDMMultimediaFormat.mfDJVU:
                case GDMMultimediaFormat.mfDOC:
                case GDMMultimediaFormat.mfDOCX:
                case GDMMultimediaFormat.mfXLS:
                case GDMMultimediaFormat.mfXLSX:
                case GDMMultimediaFormat.mfPPT:
                case GDMMultimediaFormat.mfPPTX:
                case GDMMultimediaFormat.mfODT:
                case GDMMultimediaFormat.mfODS:
                case GDMMultimediaFormat.mfODP:
                    return MultimediaKind.mkOffice;

                case GDMMultimediaFormat.mfZIP:
                case GDMMultimediaFormat.mfRAR:
                case GDMMultimediaFormat.mf7Z:
                    return MultimediaKind.mkArchive;

                case GDMMultimediaFormat.mfOLE:
                case GDMMultimediaFormat.mfUnknown:
                default:
                    return MultimediaKind.mkNone;
            }
        }

        public static bool UseEmbeddedViewer(GDMMultimediaFormat format)
        {
            MultimediaKind mmKind = GetMultimediaKind(format);

            switch (mmKind) {
                case MultimediaKind.mkImage:
                    return !(format == GDMMultimediaFormat.mfPCX || format == GDMMultimediaFormat.mfTGA ||
                             format == GDMMultimediaFormat.mfRAW || format == GDMMultimediaFormat.mfPSD);

                case MultimediaKind.mkVideo:
                case MultimediaKind.mkAudio:
                    return GlobalOptions.Instance.Multimedia.EmbeddedMediaPlayer && AppHost.Instance.HasFeatureSupport(Feature.MediaPlayer);

                case MultimediaKind.mkText:
                    return (format == GDMMultimediaFormat.mfTXT || format == GDMMultimediaFormat.mfRTF ||
                            format == GDMMultimediaFormat.mfHTM);

                case MultimediaKind.mkOffice:
                case MultimediaKind.mkArchive:
                case MultimediaKind.mkNone:
                default:
                    return false;
            }
        }

        public static bool IsPictureFormat(GDMFileReferenceWithTitle fileRef)
        {
            if (fileRef == null)
                return false;

            MultimediaKind mmKind = GetMultimediaKind(fileRef.GetMultimediaFormat());
            return (mmKind == MultimediaKind.mkImage);
        }

        public static bool MayContainPortrait(GDMMultimediaRecord mmRec)
        {
            if (mmRec == null || mmRec.FileReferences.Count == 0)
                return false;

            var mmRef = mmRec.FileReferences[0];
            if (!IsPictureFormat(mmRef))
                return false;

            switch (mmRef.MediaType) {
                case GDMMediaType.mtUnknown:
                case GDMMediaType.mtAudio:
                case GDMMediaType.mtManuscript:
                case GDMMediaType.mtMap:
                    return false;

                case GDMMediaType.mtBook:
                case GDMMediaType.mtCard:
                case GDMMediaType.mtElectronic:
                case GDMMediaType.mtFiche:
                case GDMMediaType.mtFilm:
                case GDMMediaType.mtMagazine:
                case GDMMediaType.mtNewspaper:
                case GDMMediaType.mtPhoto:
                case GDMMediaType.mtTombstone:
                case GDMMediaType.mtVideo:
                default:
                    return true;
            }
        }

        public static void InitSecurityProtocol()
        {
            try {
                // SecurityProtocolType.Ssl3 is not supported
                ServicePointManager.SecurityProtocol =
                    ServicePointManager.SecurityProtocol | SecurityProtocolType.Tls | SecurityProtocolType.Tls11 | SecurityProtocolType.Tls12;
            } catch (Exception ex) {
                // crash on WinXP (.NET <= 4.0.3), TLS 1.2 not supported
                Logger.WriteError("GKUtils.InitSecurityProtocol()", ex);
            }
        }

        public static byte[] GetWebDataHC(string uri)
        {
            InitSecurityProtocol();

            using (var client = new HttpClient()) {
                client.DefaultRequestHeaders.Add("User-Agent", string.Format("{0}/{1}", GKData.APP_TITLE, GKData.APP_VERSION));

                var task = Task.Run(() => client.GetByteArrayAsync(uri));
                task.Wait();
                byte[] dataBytes = task.Result;
                return dataBytes;
            }
        }

        public static byte[] GetWebData(string uri)
        {
            InitSecurityProtocol();

            using (var webClient = new WebClient()) {
                webClient.Headers["User-Agent"] = string.Format("{0}/{1}", GKData.APP_TITLE, GKData.APP_VERSION);
                byte[] dataBytes = webClient.DownloadData(uri);
                return dataBytes;
            }
        }

        public static Stream GetWebStream(string uri)
        {
            byte[] dataBytes = GetWebData(uri);
            var ms = new MemoryStream();
            ms.Write(dataBytes, 0, dataBytes.Length);
            return ms;
        }

        #endregion

        #region Archives support (static)

        public static string GetContainerName(string fileName, bool arc)
        {
            string result = Path.GetFileNameWithoutExtension(fileName);
            if (arc) {
                result += ".zip";
            } else {
                result += Path.DirectorySeparatorChar;
            }
            return result;
        }

        public static bool FileCanBeArchived(string fileName)
        {
            GDMMultimediaFormat fileFmt = GDMFileReference.RecognizeFormat(fileName);

            FileInfo info = new FileInfo(fileName);
            double fileSize = (((double)info.Length / 1024) / 1024); // mb

            MultimediaKind mKind = GetMultimediaKind(fileFmt);
            return ((mKind == MultimediaKind.mkImage || mKind == MultimediaKind.mkText) && fileSize <= 10);
        }

        #endregion

        #region Names processing

        public static string UniformName(string val)
        {
            if (string.IsNullOrEmpty(val)) {
                return null;
            }

            StringBuilder str = new StringBuilder(val.ToLower());

            bool prevDelimiter = true;
            for (int i = 0; i < str.Length; i++) {
                char chr = str[i];
                if (chr == ' ' || chr == '-') {
                    prevDelimiter = true;
                } else {
                    if (prevDelimiter) {
                        str[i] = char.ToUpper(chr);
                        prevDelimiter = false;
                    }
                }
            }

            return str.ToString();
        }

        public static string GetFamilyString(GDMTree tree, GDMFamilyRecord family)
        {
            return GetFamilyString(tree, family, LangMan.LS(LSID.UnkMale), LangMan.LS(LSID.UnkFemale));
        }

        public static string GetFamilyString(GDMTree tree, GDMFamilyRecord family, string unkHusband, string unkWife)
        {
            if (tree == null)
                throw new ArgumentNullException(nameof(tree));

            if (family == null)
                throw new ArgumentNullException(nameof(family));

            string husband, wife;

            GDMIndividualRecord spouse = tree.GetPtrValue<GDMIndividualRecord>(family.Husband);
            if (spouse == null) {
                husband = (unkHusband == null) ? "?" : unkHusband;
            } else {
                husband = GetNameString(spouse, false);
            }

            spouse = tree.GetPtrValue<GDMIndividualRecord>(family.Wife);
            if (spouse == null) {
                wife = (unkWife == null) ? "?" : unkWife;
            } else {
                wife = GetNameString(spouse, false);
            }

            return string.Concat(husband, " - ", wife);
        }

        public static string GetNickString(GDMIndividualRecord iRec)
        {
            if (iRec == null)
                throw new ArgumentNullException(nameof(iRec));

            string result = (iRec.PersonalNames.Count > 0) ? iRec.PersonalNames[0].Nickname : string.Empty;
            return result;
        }

        public static string GetFmtSurname(GDMSex iSex, GDMPersonalName personalName, string defSurname)
        {
            if (personalName == null)
                throw new ArgumentNullException(nameof(personalName));

            string result;

            var globOpts = GlobalOptions.Instance;
            WomanSurnameFormat wsFmt = globOpts.WomanSurnameFormat;

            if (iSex == GDMSex.svFemale && wsFmt != WomanSurnameFormat.wsfNotExtend) {
                string marriedSurname = personalName.MarriedName;
                switch (wsFmt) {
                    case WomanSurnameFormat.wsfMaiden_Married:
                        result = defSurname;
                        if (marriedSurname.Length > 0) {
                            bool simpleSingle = globOpts.SimpleSingleSurnames && string.IsNullOrEmpty(result);
                            if (!simpleSingle) {
                                string op = (result.Length > 0) ? " (" : "(";
                                result = string.Concat(result, op, marriedSurname, ")");
                            } else {
                                result = marriedSurname;
                            }
                        }
                        break;

                    case WomanSurnameFormat.wsfMarried_Maiden:
                        result = marriedSurname;
                        if (defSurname.Length > 0) {
                            bool simpleSingle = globOpts.SimpleSingleSurnames && string.IsNullOrEmpty(result);
                            if (!simpleSingle) {
                                string op = (result.Length > 0) ? " (" : "(";
                                result = string.Concat(result, op, defSurname, ")");
                            } else {
                                result = defSurname;
                            }
                        }
                        break;

                    case WomanSurnameFormat.wsfMaiden:
                        result = !string.IsNullOrEmpty(defSurname) ? defSurname : marriedSurname; // by default GEDCOMPersonalName.Surname is maiden surname
                        break;

                    case WomanSurnameFormat.wsfMarried:
                        result = !string.IsNullOrEmpty(marriedSurname) ? marriedSurname : defSurname;
                        break;

                    default:
                        result = defSurname;
                        break;
                }
            } else {
                result = defSurname;
            }

            if (globOpts.SurnameInCapitals) {
                result = result.ToUpper();
            }

            return result;
        }

        public static string GetNameString(GDMIndividualRecord iRec, GDMPersonalName np, bool firstSurname, bool includePieces)
        {
            if (iRec == null)
                throw new ArgumentNullException(nameof(iRec));

            if (np == null)
                throw new ArgumentNullException(nameof(np));

            var parts = new string[6];
            int pIdx = 0;

            string firstPart = np.FirstPart;
            string surname = np.Surname;

            surname = GetFmtSurname(iRec.Sex, np, surname);

            if (firstSurname) {
                parts[pIdx++] = surname;
                parts[pIdx++] = " ";
                parts[pIdx++] = firstPart;
            } else {
                parts[pIdx++] = firstPart;
                parts[pIdx++] = " ";
                parts[pIdx++] = surname;
            }

            if (includePieces) {
                string nick = np.Nickname;
                if (!string.IsNullOrEmpty(nick)) {
                    parts[pIdx++] = " [";
                    parts[pIdx++] = nick;
                    parts[pIdx++] = "]";
                }
            }

            // used to speed up work, 2x faster than with multiple Concat
            return string.Join("", parts, 0, pIdx);
        }

        private static GDMPersonalName GetPersonalNameByLang(GDMIndividualRecord iRec, GDMLanguageID defLang)
        {
            GDMPersonalName result;

            var persNames = iRec.PersonalNames;
            int count = persNames.Count;

            if (count == 0) {
                result = null;
            } else if (count == 1 || defLang == GDMLanguageID.Unknown) {
                result = persNames[0];
            } else {
                result = null;
                for (int i = 0; i < count; i++) {
                    var pn = persNames[i];
                    if (pn.Language == defLang) {
                        result = pn;
                        break;
                    }
                }
                if (result == null) {
                    result = persNames[0];
                }
            }

            return result;
        }

        public static string GetNameString(GDMIndividualRecord iRec, bool includePieces, GDMLanguageID defLang = GDMLanguageID.Unknown)
        {
            if (iRec == null)
                throw new ArgumentNullException(nameof(iRec));

            GDMPersonalName pn = GetPersonalNameByLang(iRec, defLang);
            string result = (pn == null) ? string.Empty : GetNameString(iRec, pn, GlobalOptions.Instance.SurnameFirstInOrder, includePieces);
            return result;
        }

        public static string GetNameString(GDMIndividualRecord iRec, bool firstSurname, bool includePieces, GDMLanguageID defLang = GDMLanguageID.Unknown)
        {
            if (iRec == null)
                throw new ArgumentNullException(nameof(iRec));

            GDMPersonalName pn = GetPersonalNameByLang(iRec, defLang);
            string result = (pn == null) ? string.Empty : GetNameString(iRec, pn, firstSurname, includePieces);
            return result;
        }

        public static void SetMarriedSurname(GDMIndividualRecord iRec, string marriedSurname)
        {
            if (iRec == null)
                throw new ArgumentNullException(nameof(iRec));

            GDMPersonalName personalName;
            if (iRec.PersonalNames.Count <= 0) {
                personalName = iRec.AddPersonalName(new GDMPersonalName());
            } else {
                personalName = iRec.PersonalNames[0];
            }

            personalName.MarriedName = marriedSurname.Trim();
        }

        public static void SetNameParts(GDMPersonalName personalName, string surname, string name, string patronymic)
        {
            if (personalName == null)
                throw new ArgumentNullException(nameof(personalName));

            personalName.Surname = surname.SafeTrim();
            personalName.Given = name.SafeTrim();
            personalName.PatronymicName = patronymic.SafeTrim();
        }

        public static NamePartsRet GetNameParts(GDMTree tree, GDMIndividualRecord iRec, GDMPersonalName personalName, bool formatted = true)
        {
            if (iRec == null)
                throw new ArgumentNullException(nameof(iRec));

            ICulture culture = DefineCulture(tree, personalName);

            NamePartsRet nameParts = culture.GetNameParts(personalName);

            if (formatted) {
                nameParts.Surname = GetFmtSurname(iRec.Sex, personalName, nameParts.Surname);
            }

            return nameParts;
        }

        public static NamePartsRet GetNameParts(GDMTree tree, GDMIndividualRecord iRec, bool formatted = true, GDMLanguageID defLang = GDMLanguageID.Unknown)
        {
            if (iRec == null)
                throw new ArgumentNullException(nameof(iRec));

            GDMPersonalName pn = GetPersonalNameByLang(iRec, defLang);
            return (pn == null) ? NamePartsRet.Empty : GetNameParts(tree, iRec, pn, formatted);
        }

        public static ICulture DefineCulture(GDMTree tree, GDMPersonalName personalName)
        {
            // first priority - local langID from name
            GDMLanguageID langID = (personalName != null) ? personalName.Language : GDMLanguageID.Unknown;

            // second priority - global langID from tree
            if (langID == GDMLanguageID.Unknown && tree != null) {
                langID = tree.Header.Language;
            }

            return CulturesPool.DefineCulture(langID);
        }

        public static bool IsMatchesNames(GDMIndividualRecord iRec, Regex regexNames, bool allNames)
        {
            if (!allNames) {
                string recName = GetNameString(iRec, true, false);
                if (MatchesRegex(recName, regexNames)) {
                    return true;
                }
            } else {
                for (int k = 0; k < iRec.PersonalNames.Count; k++) {
                    var persName = iRec.PersonalNames[k];

                    string recName = GetNameString(iRec, persName, true, false);
                    if (MatchesRegex(recName, regexNames)) {
                        return true;
                    }
                }
            }
            return false;
        }

        #endregion

        #region TimeLine filters support

        public static void SetBaseExternalFilter(IBaseWindow baseWindow, FilterLifeMode mode, ExternalFilterHandler filterHandler)
        {
            if (baseWindow != null) {
                IRecordsListModel listMan = baseWindow.GetRecordsListManByType(GDMRecordType.rtIndividual);
                if (listMan != null) {
                    listMan.ExternalFilter = filterHandler;
                    ((IndividualListFilter)listMan.Filter).FilterLifeMode = mode;
                }
                baseWindow.ApplyFilter(GDMRecordType.rtIndividual);
            }
        }

        public static void SetTimeLineYear(IBaseWindow baseWindow, int year)
        {
            if (baseWindow != null) {
                IRecordsListModel listMan = baseWindow.GetRecordsListManByType(GDMRecordType.rtIndividual);
                if (listMan != null) {
                    ((IndividualListFilter)listMan.Filter).TimeLineYear = year;
                }
            }
        }

        public static void CollectTimeLineData(IBaseWindow baseWindow, out int yearMin, out int yearMax)
        {
            yearMin = 10000;
            yearMax = 0;

            if (baseWindow == null) return;

            var tree = baseWindow.Context.Tree;
            int num = tree.RecordsCount;
            for (int i = 0; i < num; i++) {
                GDMRecord rec = tree[i];
                if (rec.RecordType != GDMRecordType.rtIndividual) continue;

                GDMIndividualRecord iRec = (GDMIndividualRecord)rec;
                if (!iRec.HasEvents) continue;

                for (int k = 0, evNum = iRec.Events.Count; k < evNum; k++) {
                    GDMCustomEvent ev = iRec.Events[k];
                    var evtType = ev.GetTagType();

                    if (evtType == GEDCOMTagType.BIRT || evtType == GEDCOMTagType.DEAT) {
                        int year = ev.GetChronologicalYear();
                        if (year != 0) {
                            if (yearMin > year) yearMin = year;
                            if (yearMax < year) yearMax = year;
                        }
                    }
                }
            }
        }

        public static bool FilterTimeLine(GDMIndividualRecord iRec, int yearCurrent)
        {
            bool result = true;
            try {
                int bdy = iRec.GetChronologicalYear(GEDCOMTagName.BIRT);
                int ddy = iRec.GetChronologicalYear(GEDCOMTagName.DEAT);

                if (bdy != 0 && ddy == 0) {
                    ddy = bdy + GKData.PROVED_LIFE_LENGTH;
                }

                if (bdy == 0 && ddy != 0) {
                    bdy = ddy - GKData.PROVED_LIFE_LENGTH;
                }

                if (yearCurrent > 0) {
                    result = (yearCurrent >= bdy && yearCurrent <= ddy);
                }
            } catch (Exception ex) {
                Logger.WriteError("GKUtils.FilterTimeLine()", ex);
            }
            return result;
        }

        #endregion

        #region Print support

        public static void SplitImage(List<ExtRect> pages, int imageWidth, int imageHeight, int pageWidth, int pageHeight)
        {
            int cols = DivideRoundingUp(imageWidth, pageWidth);
            int rows = DivideRoundingUp(imageHeight, pageHeight);

            for (int r = 0; r < rows; r++) {
                for (int c = 0; c < cols; c++) {
                    int lu_x = c * pageWidth;
                    int lu_y = r * pageHeight;
                    int rb_x = (int)Math.Min(imageWidth, lu_x + pageWidth);
                    int rb_y = (int)Math.Min(imageHeight, lu_y + pageHeight);
                    pages.Add(ExtRect.Create(lu_x, lu_y, rb_x, rb_y));
                }
            }
        }

        public static int DivideRoundingUp(int x, int y)
        {
            int remainder;
            int quotient = Math.DivRem(x, y, out remainder);
            return remainder == 0 ? quotient : quotient + 1;
        }

        #endregion
    }
}
