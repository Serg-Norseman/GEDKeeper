/*
 *  GEDKeeper, the personal genealogical database editor.
 *  Copyright (C) 2009-2026 by Sergey V. Zhdanovskih.
 *
 *  Licensed under the GNU General Public License (GPL) v3.
 *  See LICENSE file in the project root for full license information.
 */

using System;
using System.Collections.Generic;
using System.Linq;
using System.Text;
using System.Threading.Tasks;
using BSLib;
using GDModel;
using GDModel.Providers.GEDCOM;
using GKCore.Charts;
using GKCore.Design;
using GKCore.Design.Controls;
using GKCore.Design.Graphics;
using GKCore.Design.Views;
using GKCore.Events;
using GKCore.Lists;
using GKCore.Locales;
using GKCore.Maps;
using GKCore.Media;
using GKCore.Names;
using GKCore.Operations;
using GKCore.Options;
using GKCore.Tools;
using GKCore.Utilities;

namespace GKCore.Controllers
{
    public sealed class ModificationResult<T> where T : IGDMObject
    {
        public bool Result;
        public T Record;
    }


    /// <summary>
    /// Static controller of basic functions for general use by all windows and editing dialogs.
    /// </summary>
    public static class BaseController
    {
        public static async void ViewRecordInfo(IView owner, IBaseWindow baseWin, GDMRecord record)
        {
            try {
                if (record == null) return;

                using (var dlg = AppHost.ResolveDialog<IRecordInfoDlg>(baseWin)) {
                    dlg.Record = record;
                    await AppHost.Instance.ShowModalAsync(dlg, owner, false);
                }
            } catch (Exception ex) {
                Logger.WriteError("BaseController.ViewRecordInfo()", ex);
            }
        }

        public static async void ViewTextInfo(IView owner, IBaseWindow baseWin, string text)
        {
            if (string.IsNullOrEmpty(text)) return;

            using (var dlg = AppHost.ResolveDialog<IRecordInfoDlg>(baseWin)) {
                dlg.Text = text;
                await AppHost.Instance.ShowModalAsync(dlg, owner, false);
            }
        }

        public static void UpdateComboValues(IBaseWindow baseWin, IComboBox combo, bool canbeSorted, bool readOnly, string valuesKey, string current)
        {
            var values = baseWin.Context.ValuesCollection.GetValues(valuesKey);

            combo.Clear();
            if (values != null) {
                combo.AddRange(values, canbeSorted);
            }
            combo.Text = current;
            combo.ReadOnly = readOnly;
        }

        #region Events

        public static List<EventDef> GetEventTypes(EventTarget target)
        {
            var result = new List<EventDef>();

            var eventDefs = AppHost.EventDefinitions.List;
            for (int i = 0; i < eventDefs.Count; i++) {
                var evDef = eventDefs[i];
                if ((evDef.Target == target || evDef.Target == EventTarget.etAny) && evDef.Enabled) {
                    result.Add(evDef);
                }
            }

            return result;
        }

        public static List<FreqItem<EventDef>> GetFrequencyEventTypes(BaseContext baseContext, EventTarget target)
        {
            var freqList = new List<FreqItem<EventDef>>();
            var eventStats = baseContext.EventStats;

            var eventDefs = AppHost.EventDefinitions.List;
            for (int i = 0; i < eventDefs.Count; i++) {
                var evDef = eventDefs[i];

                if ((evDef.Target == target || evDef.Target == EventTarget.etAny) && evDef.Enabled) {
                    string key = evDef.Tag + ":" + evDef.Type;
                    int stat = eventStats.GetValue(key);

                    freqList.Add(new FreqItem<EventDef>(evDef, evDef.DisplayName, stat));
                }
            }

            return freqList;
        }

        public static void ValidateEvent(GDMCustomEvent evt, EventDef eventDef)
        {
            if (eventDef != null && eventDef.Kind == EventKind.ekFact) {
                var attrValue = evt.StringValue;
                if (string.IsNullOrEmpty(attrValue) && !eventDef.AcceptableEmpty) {
                    throw new Exception(LangMan.LS(LSID.FactValueIsInvalid));
                }
            }
        }

        #endregion

        #region Modify routines

        public static async Task<ModificationResult<GDMMultimediaRecord>> ModifyMedia(IView owner, IBaseWindow baseWin, GDMMultimediaRecord mediaRec)
        {
            var result = new ModificationResult<GDMMultimediaRecord>();

            try {
                baseWin.Context.BeginUpdate();
                GDMTree tree = baseWin.Context.Tree;

                bool exists = mediaRec != null;
                if (!exists) {
                    mediaRec = new GDMMultimediaRecord(tree);
                    mediaRec.FileReferences.Add(new GDMFileReferenceWithTitle());
                    tree.NewXRef(mediaRec);
                }

                try {
                    baseWin.Context.LockRecord(mediaRec);

                    using (var dlg = AppHost.ResolveDialog<IMediaEditDlg>(baseWin)) {
                        dlg.MultimediaRecord = mediaRec;
                        result.Result = await AppHost.Instance.ShowModalAsync(dlg, owner, false);
                    }
                } finally {
                    baseWin.Context.UnlockRecord(mediaRec);
                }

                if (!exists) {
                    if (result.Result) {
                        tree.AddRecord(mediaRec);
                    } else {
                        mediaRec.Dispose();
                        mediaRec = null;
                    }
                }

                result.Record = mediaRec;
            } finally {
                baseWin.Context.EndUpdate();
            }

            return result;
        }

        public static async Task<ModificationResult<GDMNoteRecord>> ModifyNote(IView owner, IBaseWindow baseWin, GDMNoteRecord noteRec)
        {
            var result = new ModificationResult<GDMNoteRecord>();

            try {
                baseWin.Context.BeginUpdate();
                GDMTree tree = baseWin.Context.Tree;

                bool exists = noteRec != null;
                if (!exists) {
                    noteRec = new GDMNoteRecord(tree);
                    tree.NewXRef(noteRec);
                }

                try {
                    baseWin.Context.LockRecord(noteRec);

                    if (GlobalOptions.Instance.UseExtendedNotes && !GlobalOptions.Instance.DisableNonStdFeatures) {
                        using (var dlg = AppHost.ResolveDialog<INoteEditDlgEx>(baseWin)) {
                            dlg.NoteRecord = noteRec;
                            result.Result = await AppHost.Instance.ShowModalAsync(dlg, owner, false);
                        }
                    } else {
                        using (var dlg = AppHost.ResolveDialog<INoteEditDlg>(baseWin)) {
                            dlg.NoteRecord = noteRec;
                            result.Result = await AppHost.Instance.ShowModalAsync(dlg, owner, false);
                        }
                    }
                } finally {
                    baseWin.Context.UnlockRecord(noteRec);
                }

                if (!exists) {
                    if (result.Result) {
                        tree.AddRecord(noteRec);
                    } else {
                        noteRec.Dispose();
                        noteRec = null;
                    }
                }

                result.Record = noteRec;
            } finally {
                baseWin.Context.EndUpdate();
            }

            return result;
        }

        public static async Task<ModificationResult<GDMSourceRecord>> ModifySource(IView owner, IBaseWindow baseWin, GDMSourceRecord sourceRec)
        {
            var result = new ModificationResult<GDMSourceRecord>();

            try {
                baseWin.Context.BeginUpdate();
                GDMTree tree = baseWin.Context.Tree;

                bool exists = sourceRec != null;
                if (!exists) {
                    sourceRec = new GDMSourceRecord(tree);
                    tree.NewXRef(sourceRec);
                }

                try {
                    baseWin.Context.LockRecord(sourceRec);

                    using (var dlg = AppHost.ResolveDialog<ISourceEditDlg>(baseWin)) {
                        dlg.SourceRecord = sourceRec;
                        result.Result = await AppHost.Instance.ShowModalAsync(dlg, owner, false);
                    }
                } finally {
                    baseWin.Context.UnlockRecord(sourceRec);
                }

                if (!exists) {
                    if (result.Result) {
                        tree.AddRecord(sourceRec);
                    } else {
                        sourceRec.Dispose();
                        sourceRec = null;
                    }
                }

                result.Record = sourceRec;
            } finally {
                baseWin.Context.EndUpdate();
            }

            return result;
        }

        public static async Task<ModificationResult<GDMSourceCitation>> ModifySourceCitation(IView owner, IBaseWindow baseWin, ChangeTracker undoman,
                                                IGDMStructWithSourceCitations _struct, GDMSourceCitation cit)
        {
            var result = new ModificationResult<GDMSourceCitation>();

            try {
                baseWin.Context.BeginUpdate();

                bool exists = cit != null;
                if (!exists) {
                    cit = new GDMSourceCitation();
                }

                using (var dlg = AppHost.ResolveDialog<ISourceCitEditDlg>(baseWin)) {
                    dlg.SourceCitation = cit;
                    result.Result = await AppHost.Instance.ShowModalAsync(dlg, owner, false);
                }

                if (!exists) {
                    if (result.Result) {
                        result.Result = undoman.DoOrdinaryOperation(OperationType.otRecordSourceCitAdd, (GDMObject)_struct, cit);
                    } else {
                        cit.Dispose();
                        cit = null;
                    }
                }

                result.Record = cit;
            } finally {
                baseWin.Context.EndUpdate();
            }

            return result;
        }

        public static async Task<ModificationResult<GDMRepositoryCitation>> ModifyRepositoryCitation(IView owner, IBaseWindow baseWin, ChangeTracker undoman,
                                                GDMSourceRecord _struct, GDMRepositoryCitation cit)
        {
            var result = new ModificationResult<GDMRepositoryCitation>();

            try {
                baseWin.Context.BeginUpdate();

                bool exists = cit != null;
                if (!exists) {
                    cit = new GDMRepositoryCitation();
                }

                using (var dlg = AppHost.ResolveDialog<IRepositoryCitEditDlg>(baseWin)) {
                    dlg.RepositoryCitation = cit;
                    result.Result = await AppHost.Instance.ShowModalAsync(dlg, owner, false);
                }

                if (!exists) {
                    if (result.Result) {
                        result.Result = undoman.DoOrdinaryOperation(OperationType.otSourceRepositoryCitationAdd, _struct, cit);
                    } else {
                        cit.Dispose();
                        cit = null;
                    }
                }

                result.Record = cit;
            } finally {
                baseWin.Context.EndUpdate();
            }

            return result;
        }

        public static async Task<ModificationResult<GDMSourceCallNumber>> ModifyCallNumber(IView owner, IBaseWindow baseWin, ChangeTracker undoman,
                                                GDMRepositoryCitation _struct, GDMSourceCallNumber callNum)
        {
            var result = new ModificationResult<GDMSourceCallNumber>();

            try {
                baseWin.Context.BeginUpdate();

                bool exists = callNum != null;
                if (!exists) {
                    callNum = new GDMSourceCallNumber();
                }

                using (var dlg = AppHost.ResolveDialog<ISourceCallNumberEditDlg>(baseWin)) {
                    dlg.CallNumber = callNum;
                    result.Result = await AppHost.Instance.ShowModalAsync(dlg, owner, false);
                }

                if (!exists) {
                    if (result.Result) {
                        result.Result = undoman.DoOrdinaryOperation(OperationType.otCallNumberAdd, _struct, callNum);
                    } else {
                        callNum.Dispose();
                        callNum = null;
                    }
                }

                result.Record = callNum;
            } finally {
                baseWin.Context.EndUpdate();
            }

            return result;
        }

        public static async Task<ModificationResult<GDMRepositoryRecord>> ModifyRepository(IView owner, IBaseWindow baseWin, GDMRepositoryRecord repRec)
        {
            var result = new ModificationResult<GDMRepositoryRecord>();

            try {
                baseWin.Context.BeginUpdate();
                GDMTree tree = baseWin.Context.Tree;

                bool exists = repRec != null;
                if (!exists) {
                    repRec = new GDMRepositoryRecord(tree);
                    tree.NewXRef(repRec);
                }

                try {
                    baseWin.Context.LockRecord(repRec);

                    using (var dlg = AppHost.ResolveDialog<IRepositoryEditDlg>(baseWin)) {
                        dlg.RepositoryRecord = repRec;
                        result.Result = await AppHost.Instance.ShowModalAsync(dlg, owner, false);
                    }
                } finally {
                    baseWin.Context.UnlockRecord(repRec);
                }

                if (!exists) {
                    if (result.Result) {
                        tree.AddRecord(repRec);
                    } else {
                        repRec.Dispose();
                        repRec = null;
                    }
                }

                result.Record = repRec;
            } finally {
                baseWin.Context.EndUpdate();
            }

            return result;
        }

        public static async Task<ModificationResult<GDMGroupRecord>> ModifyGroup(IView owner, IBaseWindow baseWin, GDMGroupRecord groupRec)
        {
            var result = new ModificationResult<GDMGroupRecord>();

            try {
                baseWin.Context.BeginUpdate();
                GDMTree tree = baseWin.Context.Tree;

                bool exists = groupRec != null;
                if (!exists) {
                    groupRec = new GDMGroupRecord(tree);
                    tree.NewXRef(groupRec);
                }

                try {
                    baseWin.Context.LockRecord(groupRec);

                    using (var dlg = AppHost.ResolveDialog<IGroupEditDlg>(baseWin)) {
                        dlg.GroupRecord = groupRec;
                        result.Result = await AppHost.Instance.ShowModalAsync(dlg, owner, false);
                    }
                } finally {
                    baseWin.Context.UnlockRecord(groupRec);
                }

                if (!exists) {
                    if (result.Result) {
                        tree.AddRecord(groupRec);
                    } else {
                        groupRec.Dispose();
                        groupRec = null;
                    }
                }

                result.Record = groupRec;
            } finally {
                baseWin.Context.EndUpdate();
            }

            return result;
        }

        public static async Task<ModificationResult<GDMResearchRecord>> ModifyResearch(IView owner, IBaseWindow baseWin, GDMResearchRecord researchRec)
        {
            var result = new ModificationResult<GDMResearchRecord>();

            try {
                baseWin.Context.BeginUpdate();
                GDMTree tree = baseWin.Context.Tree;

                bool exists = researchRec != null;
                if (!exists) {
                    researchRec = new GDMResearchRecord(tree);
                    tree.NewXRef(researchRec);
                }

                try {
                    baseWin.Context.LockRecord(researchRec);

                    using (var dlg = AppHost.ResolveDialog<IResearchEditDlg>(baseWin)) {
                        dlg.ResearchRecord = researchRec;
                        result.Result = await AppHost.Instance.ShowModalAsync(dlg, owner, false);
                    }
                } finally {
                    baseWin.Context.UnlockRecord(researchRec);
                }

                if (!exists) {
                    if (result.Result) {
                        tree.AddRecord(researchRec);
                    } else {
                        researchRec.Dispose();
                        researchRec = null;
                    }
                }

                result.Record = researchRec;
            } finally {
                baseWin.Context.EndUpdate();
            }

            return result;
        }

        public static async Task<ModificationResult<GDMTaskRecord>> ModifyTask(IView owner, IBaseWindow baseWin, GDMTaskRecord taskRec)
        {
            var result = new ModificationResult<GDMTaskRecord>();

            try {
                baseWin.Context.BeginUpdate();
                GDMTree tree = baseWin.Context.Tree;

                bool exists = taskRec != null;
                if (!exists) {
                    taskRec = new GDMTaskRecord(tree);
                    tree.NewXRef(taskRec);
                }

                try {
                    baseWin.Context.LockRecord(taskRec);

                    using (var dlg = AppHost.ResolveDialog<ITaskEditDlg>(baseWin)) {
                        dlg.TaskRecord = taskRec;
                        result.Result = await AppHost.Instance.ShowModalAsync(dlg, owner, false);
                    }
                } finally {
                    baseWin.Context.UnlockRecord(taskRec);
                }

                if (!exists) {
                    if (result.Result) {
                        tree.AddRecord(taskRec);
                    } else {
                        taskRec.Dispose();
                        taskRec = null;
                    }
                }

                result.Record = taskRec;
            } finally {
                baseWin.Context.EndUpdate();
            }

            return result;
        }

        public static async Task<ModificationResult<GDMCommunicationRecord>> ModifyCommunication(IView owner, IBaseWindow baseWin, GDMCommunicationRecord commRec)
        {
            var result = new ModificationResult<GDMCommunicationRecord>();

            try {
                baseWin.Context.BeginUpdate();
                GDMTree tree = baseWin.Context.Tree;

                bool exists = commRec != null;
                if (!exists) {
                    commRec = new GDMCommunicationRecord(tree);
                    tree.NewXRef(commRec);
                }

                try {
                    baseWin.Context.LockRecord(commRec);

                    using (var dlg = AppHost.ResolveDialog<ICommunicationEditDlg>(baseWin)) {
                        dlg.CommunicationRecord = commRec;
                        result.Result = await AppHost.Instance.ShowModalAsync(dlg, owner, false);
                    }
                } finally {
                    baseWin.Context.UnlockRecord(commRec);
                }

                if (!exists) {
                    if (result.Result) {
                        tree.AddRecord(commRec);
                    } else {
                        commRec.Dispose();
                        commRec = null;
                    }
                }

                result.Record = commRec;
            } finally {
                baseWin.Context.EndUpdate();
            }

            return result;
        }

        public static async Task<ModificationResult<GDMLocationRecord>> ModifyLocation(IView owner, IBaseWindow baseWin, GDMLocationRecord locRec, string proposedName = "")
        {
            var result = new ModificationResult<GDMLocationRecord>();

            try {
                baseWin.Context.BeginUpdate();
                GDMTree tree = baseWin.Context.Tree;

                bool exists = locRec != null;
                if (!exists) {
                    locRec = new GDMLocationRecord(tree);
                    locRec.LocationName = proposedName;
                    tree.NewXRef(locRec);
                }

                try {
                    baseWin.Context.LockRecord(locRec);

                    using (var dlg = AppHost.ResolveDialog<ILocationEditDlg>(baseWin)) {
                        dlg.LocationRecord = locRec;
                        result.Result = await AppHost.Instance.ShowModalAsync(dlg, owner, false);
                    }
                } finally {
                    baseWin.Context.UnlockRecord(locRec);
                }

                if (!exists) {
                    if (result.Result) {
                        tree.AddRecord(locRec);
                    } else {
                        locRec.Dispose();
                        locRec = null;
                    }
                }

                result.Record = locRec;
            } finally {
                baseWin.Context.EndUpdate();
            }

            return result;
        }

        public static async Task<ModificationResult<GDMLocationName>> ModifyLocationName(IView owner, IBaseWindow baseWin, ChangeTracker undoman,
                                                GDMLocationRecord locRec, GDMLocationName locName)
        {
            var result = new ModificationResult<GDMLocationName>();

            try {
                baseWin.Context.BeginUpdate();

                bool exists = locName != null;
                if (!exists) {
                    locName = new GDMLocationName();
                }

                using (var dlg = AppHost.ResolveDialog<ILocationNameEditDlg>(baseWin)) {
                    dlg.LocationName = locName;
                    result.Result = await AppHost.Instance.ShowModalAsync(dlg, owner, false);
                }

                if (!exists) {
                    if (result.Result) {
                        result.Result = undoman.DoOrdinaryOperation(OperationType.otLocationNameAdd, locRec, locName);
                    } else {
                        locName.Dispose();
                        locName = null;
                    }
                }

                result.Record = locName;
            } finally {
                baseWin.Context.EndUpdate();
            }

            return result;
        }

        public static async Task<ModificationResult<GDMLocationLink>> ModifyLocationLink(IView owner, IBaseWindow baseWin, ChangeTracker undoman,
                                                GDMLocationRecord locRec, GDMLocationLink locLink, GDMLocationRecord proposedTopLocation = null)
        {
            var result = new ModificationResult<GDMLocationLink>();

            try {
                baseWin.Context.BeginUpdate();

                bool exists = locLink != null;
                if (!exists) {
                    locLink = new GDMLocationLink();
                    if (proposedTopLocation != null) {
                        locLink.XRef = proposedTopLocation.XRef;
                    }
                }

                using (var dlg = AppHost.ResolveDialog<ILocationLinkEditDlg>(baseWin)) {
                    dlg.LocationLink = locLink;
                    result.Result = await AppHost.Instance.ShowModalAsync(dlg, owner, false);
                }

                if (locRec.XRef == locLink.XRef) {
                    await AppHost.StdDialogs.ShowAlert(LangMan.LS(LSID.InvalidLink));
                    result.Result = false;
                    return result;
                }

                if (!exists) {
                    if (result.Result) {
                        result.Result = undoman.DoOrdinaryOperation(OperationType.otLocationLinkAdd, locRec, locLink);
                    } else {
                        locLink.Dispose();
                        locLink = null;
                    }
                }

                result.Record = locLink;
            } finally {
                baseWin.Context.EndUpdate();
            }

            return result;
        }

        public static async Task<ModificationResult<EventDef>> ModifyEventDef(IView owner, EventDefinitions eventDefs, EventDef eventDef)
        {
            var result = new ModificationResult<EventDef>();

            try {
                bool exists = eventDef != null;
                if (!exists) {
                    eventDef = new EventDef();
                }

                using (var dlg = AppHost.ResolveDialog<IEventDefEditDlg>()) {
                    dlg.EventDef = eventDef;
                    result.Result = await AppHost.Instance.ShowModalAsync(dlg, owner, false);
                }

                if (!exists) {
                    if (result.Result) {
                        if (eventDefs.Find(eventDef.Tag, eventDef.Type) != null) {
                            // a definition is identified by the tag:type pair;
                            // a second definition with the same pair is not allowed
                            await AppHost.StdDialogs.ShowError(LangMan.LS(LSID.DuplicateEventDefWarning));
                            eventDef = null;
                            result.Result = false;
                        } else {
                            // add through the directory: the tag:type index must stay consistent
                            eventDefs.Add(eventDef);
                            result.Result = true;
                        }
                    } else {
                        eventDef = null;
                    }
                }

                result.Record = eventDef;
            } finally {
            }

            return result;
        }

        private static async Task PostProcessPerson(IBaseWindow baseWin, GDMIndividualRecord indivRec)
        {
            baseWin.Context.ImportNames(indivRec);

            IRecordsListModel listMan = baseWin.GetRecordsListManByType(GDMRecordType.rtIndividual);
            if (listMan == null) return;

            IndividualListFilter iFilter = (IndividualListFilter)listMan.Filter;

            if (iFilter.SourceMode == FilterGroupMode.Selected) {
                var src = baseWin.Context.Tree.FindXRef<GDMSourceRecord>(iFilter.SourceRef);
                if (src != null && await AppHost.StdDialogs.ShowQuestion(LangMan.LS(LSID.IncludedSourceFilter))) {
                    indivRec.AddSource(src, "", 0);
                }
            }

            if (iFilter.FilterGroupMode == FilterGroupMode.Selected) {
                var grp = baseWin.Context.Tree.FindXRef<GDMGroupRecord>(iFilter.GroupRef);
                if (grp != null && await AppHost.StdDialogs.ShowQuestion(LangMan.LS(LSID.IncludedGroupFilter))) {
                    grp.AddMember(indivRec);
                }
            }
        }

        public static async Task<ModificationResult<GDMIndividualRecord>> ModifyIndividual(IView owner, IBaseWindow baseWin, GDMIndividualRecord indivRec,
                                     GDMIndividualRecord target, TargetMode targetMode, GDMSex needSex)
        {
            var result = new ModificationResult<GDMIndividualRecord>();

            try {
                baseWin.Context.BeginUpdate();
                GDMTree tree = baseWin.Context.Tree;

                bool exists = (indivRec != null);
                if (!exists) {
                    indivRec = new GDMIndividualRecord(tree);
                    tree.NewXRef(indivRec);

                    indivRec.AddPersonalName(new GDMPersonalName());
                    baseWin.Context.CreateEventEx(indivRec, GEDCOMTagName.BIRT, "", "");
                }

                try {
                    baseWin.Context.LockRecord(indivRec);

                    using (var dlg = AppHost.ResolveDialog<IPersonEditDlg>(baseWin)) {
                        dlg.IndividualRecord = indivRec;

                        if (targetMode != TargetMode.tmNone) {
                            if (needSex == GDMSex.svMale || needSex == GDMSex.svFemale) {
                                dlg.SetNeedSex(needSex);
                            }
                            dlg.TargetMode = targetMode;
                            dlg.Target = target;
                        }

                        result.Result = await AppHost.Instance.ShowModalAsync(dlg, owner, false);
                    }
                } finally {
                    baseWin.Context.UnlockRecord(indivRec);
                }

                if (!exists) {
                    if (result.Result) {
                        await PostProcessPerson(baseWin, indivRec);

                        tree.AddRecord(indivRec);
                    } else {
                        indivRec.Clear();
                        indivRec.Dispose();
                        indivRec = null;
                    }
                }

                result.Record = indivRec;
            } finally {
                baseWin.Context.EndUpdate();
            }

            await SelectIndividualPortrait(baseWin, indivRec);

            return result;
        }

        public static async Task<ModificationResult<GDMFamilyRecord>> ModifyFamily(IView owner, IBaseWindow baseWin, GDMFamilyRecord familyRec,
            TargetMode targetType, GDMIndividualRecord target)
        {
            var result = new ModificationResult<GDMFamilyRecord>();

            try {
                baseWin.Context.BeginUpdate();
                GDMTree tree = baseWin.Context.Tree;

                if (targetType == TargetMode.tmSpouse && target != null) {
                    // the target spouse of undetermined sex is allowed: the slot of the
                    // family is chosen by GDMFamilyRecord.AddSpouse() from the free slots
                }

                bool exists = (familyRec != null);
                if (!exists) {
                    familyRec = new GDMFamilyRecord(tree);
                    tree.NewXRef(familyRec);
                }

                try {
                    baseWin.Context.LockRecord(familyRec);

                    using (var dlg = AppHost.ResolveDialog<IFamilyEditDlg>(baseWin)) {
                        dlg.FamilyRecord = familyRec;
                        dlg.SetTarget(targetType, target);

                        result.Result = await AppHost.Instance.ShowModalAsync(dlg, owner, false);
                    }
                } finally {
                    baseWin.Context.UnlockRecord(familyRec);
                }

                if (!exists) {
                    if (result.Result) {
                        tree.AddRecord(familyRec);
                    } else {
                        familyRec.Clear();
                        familyRec.Dispose();
                        familyRec = null;
                    }
                }

                result.Record = familyRec;
            } finally {
                baseWin.Context.EndUpdate();
            }

            return result;
        }

        public static async Task<bool> ModifyAddress(IView owner, IBaseWindow baseWin, GDMAddress address)
        {
            bool result;

            try {
                baseWin.Context.BeginUpdate();

                using (var dlg = AppHost.ResolveDialog<IAddressEditDlg>(baseWin)) {
                    dlg.Address = address;
                    result = await AppHost.Instance.ShowModalAsync(dlg, owner, false);
                }
            } finally {
                baseWin.Context.EndUpdate();
            }

            return result;
        }

        public static async Task<bool> ModifyAge(IView owner, IBaseWindow baseWin, GDMCustomEvent evt)
        {
            bool result;

            try {
                baseWin.Context.BeginUpdate();

                using (var dlg = AppHost.ResolveDialog<IAgeEditDlg>(baseWin)) {
                    dlg.Event = evt;
                    result = await AppHost.Instance.ShowModalAsync(dlg, owner, false);
                }
            } finally {
                baseWin.Context.EndUpdate();
            }

            return result;
        }

        public static async Task<bool> ModifyName(IView owner, BaseContext context, NameEntry nameEntry)
        {
            bool result;

            try {
                context.BeginUpdate();

                using (var dlg = AppHost.ResolveDialog<INameEditDlg>()) {
                    dlg.IName = nameEntry;
                    result = await AppHost.Instance.ShowModalAsync(dlg, owner, false);
                }
            } finally {
                context.EndUpdate();
            }

            return result;
        }

        public static async Task<bool> ModifyNameEntry(IView owner, NameEntry nameEntry)
        {
            bool result;

            using (var dlg = AppHost.ResolveDialog<INameEditDlg>()) {
                dlg.IName = nameEntry;
                result = await AppHost.Instance.ShowModalAsync(dlg, owner, false);
            }

            return result;
        }

        #endregion

        #region Data modification functions for UI

        public static async Task<GDMRecord> AddRecord(IView owner, IBaseWindow baseWin, GDMRecordType rt, Target target)
        {
            bool result = false;
            GDMRecord rec = null;

            switch (rt) {
                case GDMRecordType.rtIndividual: {
                        // FIXME: legacy code, checkit
                        if (target == null) {
                            target = new Target();
                            target.TargetMode = TargetMode.tmParent;
                        }

                        var indiRes = await ModifyIndividual(owner, baseWin, null, target.TargetIndividual, target.TargetMode, target.NeedSex);
                        rec = indiRes.Record;
                        result = indiRes.Result;
                        break;
                    }

                case GDMRecordType.rtFamily: {
                        if (target == null) {
                            target = new Target();
                        }

                        TargetMode famTarget = (target.TargetMode != TargetMode.tmFamilyChild) ? TargetMode.tmNone : target.TargetMode;

                        var famRes = await ModifyFamily(owner, baseWin, null, famTarget, target.TargetIndividual);
                        rec = famRes.Record;
                        result = famRes.Result;
                        break;
                    }

                case GDMRecordType.rtNote: {
                        var noteRes = await ModifyNote(owner, baseWin, null);
                        rec = noteRes.Record;
                        result = noteRes.Result;
                        break;
                    }

                case GDMRecordType.rtMultimedia: {
                        var mmRes = await ModifyMedia(owner, baseWin, null);
                        rec = mmRes.Record;
                        result = mmRes.Result;
                        break;
                    }

                case GDMRecordType.rtSource: {
                        var srcRes = await ModifySource(owner, baseWin, null);
                        rec = srcRes.Record;
                        result = srcRes.Result;
                        break;
                    }

                case GDMRecordType.rtRepository: {
                        var repRes = await ModifyRepository(owner, baseWin, null);
                        rec = repRes.Record;
                        result = repRes.Result;
                        break;
                    }

                case GDMRecordType.rtGroup: {
                        var grpRes = await ModifyGroup(owner, baseWin, null);
                        rec = grpRes.Record;
                        result = grpRes.Result;
                        break;
                    }

                case GDMRecordType.rtResearch: {
                        var resRes = await ModifyResearch(owner, baseWin, null);
                        rec = resRes.Record;
                        result = resRes.Result;
                        break;
                    }

                case GDMRecordType.rtTask: {
                        var tskRes = await ModifyTask(owner, baseWin, null);
                        rec = tskRes.Record;
                        result = tskRes.Result;
                        break;
                    }

                case GDMRecordType.rtCommunication: {
                        var commRes = await ModifyCommunication(owner, baseWin, null);
                        rec = commRes.Record;
                        result = commRes.Result;
                        break;
                    }

                case GDMRecordType.rtLocation: {
                        var locRes = await ModifyLocation(owner, baseWin, null);
                        rec = locRes.Record;
                        result = locRes.Result;
                        break;
                    }
            }

            return (result) ? rec : null;
        }

        public static async Task<bool> EditRecord(IView owner, IBaseWindow baseWin, GDMRecord rec)
        {
            bool result = false;

            switch (rec.RecordType) {
                case GDMRecordType.rtIndividual: {
                        var indiRes = await ModifyIndividual(owner, baseWin, rec as GDMIndividualRecord, null, TargetMode.tmNone, GDMSex.svUnknown);
                        result = indiRes.Result;
                    }
                    break;

                case GDMRecordType.rtFamily: {
                        var famRes = await ModifyFamily(owner, baseWin, rec as GDMFamilyRecord, TargetMode.tmNone, null);
                        result = famRes.Result;
                    }
                    break;

                case GDMRecordType.rtNote: {
                        var noteRes = await ModifyNote(owner, baseWin, rec as GDMNoteRecord);
                        result = noteRes.Result;
                    }
                    break;

                case GDMRecordType.rtMultimedia: {
                        var mmRes = await ModifyMedia(owner, baseWin, rec as GDMMultimediaRecord);
                        result = mmRes.Result;
                    }
                    break;

                case GDMRecordType.rtSource: {
                        var srcRes = await ModifySource(owner, baseWin, rec as GDMSourceRecord);
                        result = srcRes.Result;
                    }
                    break;

                case GDMRecordType.rtRepository: {
                        var repRes = await ModifyRepository(owner, baseWin, rec as GDMRepositoryRecord);
                        result = repRes.Result;
                    }
                    break;

                case GDMRecordType.rtGroup: {
                        var grpRes = await ModifyGroup(owner, baseWin, rec as GDMGroupRecord);
                        result = grpRes.Result;
                    }
                    break;

                case GDMRecordType.rtResearch: {
                        var resRes = await ModifyResearch(owner, baseWin, rec as GDMResearchRecord);
                        result = resRes.Result;
                    }
                    break;

                case GDMRecordType.rtTask: {
                        var taskRes = await ModifyTask(owner, baseWin, rec as GDMTaskRecord);
                        result = taskRes.Result;
                    }
                    break;

                case GDMRecordType.rtCommunication: {
                        var commRes = await ModifyCommunication(owner, baseWin, rec as GDMCommunicationRecord);
                        result = commRes.Result;
                    }
                    break;

                case GDMRecordType.rtLocation: {
                        var locRes = await ModifyLocation(owner, baseWin, rec as GDMLocationRecord);
                        result = locRes.Result;
                    }
                    break;
            }

            return result;
        }

        private static string GetDeleteMessage(IBaseWindow baseWin, GDMRecord record)
        {
            string msg = "";
            switch (record.RecordType) {
                case GDMRecordType.rtIndividual:
                    msg = string.Format(LangMan.LS(LSID.PersonDeleteQuery), GKUtils.GetNameString(((GDMIndividualRecord)record), false));
                    break;

                case GDMRecordType.rtFamily:
                    msg = string.Format(LangMan.LS(LSID.FamilyDeleteQuery), GKUtils.GetFamilyString(baseWin.Context.Tree, (GDMFamilyRecord)record));
                    break;

                case GDMRecordType.rtNote: {
                        string value = GKUtils.TruncateStrings(((GDMNoteRecord)(record)).Lines, GKData.NOTE_NAME_MAX_LENGTH);
                        if (string.IsNullOrEmpty(value)) {
                            value = string.Format("#{0}", record.GetId().ToString());
                        }
                        msg = string.Format(LangMan.LS(LSID.NoteDeleteQuery), value);
                        break;
                    }

                case GDMRecordType.rtMultimedia:
                    msg = string.Format(LangMan.LS(LSID.MediaDeleteQuery), ((GDMMultimediaRecord)record).GetFileTitle());
                    break;

                case GDMRecordType.rtSource:
                    msg = string.Format(LangMan.LS(LSID.SourceDeleteQuery), ((GDMSourceRecord)record).ShortTitle);
                    break;

                case GDMRecordType.rtRepository:
                    msg = string.Format(LangMan.LS(LSID.RepositoryDeleteQuery), ((GDMRepositoryRecord)record).RepositoryName);
                    break;

                case GDMRecordType.rtGroup:
                    msg = string.Format(LangMan.LS(LSID.GroupDeleteQuery), ((GDMGroupRecord)record).GroupName);
                    break;

                case GDMRecordType.rtResearch:
                    msg = string.Format(LangMan.LS(LSID.ResearchDeleteQuery), ((GDMResearchRecord)record).ResearchName);
                    break;

                case GDMRecordType.rtTask:
                    msg = string.Format(LangMan.LS(LSID.TaskDeleteQuery),
                                        GKUtils.GetTaskGoalStr(baseWin.Context.Tree, (GDMTaskRecord)record));
                    break;

                case GDMRecordType.rtCommunication:
                    msg = string.Format(LangMan.LS(LSID.CommunicationDeleteQuery), ((GDMCommunicationRecord)record).CommName);
                    break;

                case GDMRecordType.rtLocation:
                    msg = string.Format(LangMan.LS(LSID.LocationDeleteQuery), ((GDMLocationRecord)record).LocationName);
                    break;
            }
            return msg;
        }

        public static async Task<bool> DeleteRecord(IBaseWindow baseWin, GDMRecord record, bool confirm)
        {
            bool result;

            if (record == null) {
                result = false;
            } else {
                if (confirm && !await AppHost.StdDialogs.ShowQuestion(GetDeleteMessage(baseWin, record))) {
                    result = false;
                } else {
                    result = await baseWin.Context.DeleteRecord(record);
                }
            }

            return result;
        }

        public static GDMRecord DuplicateRecord(BaseContext context, GDMRecord original)
        {
            if (original == null) return null;

            if (original.RecordType != GDMRecordType.rtIndividual && original.RecordType != GDMRecordType.rtLocation) return null;

            AppHost.StdDialogs.ShowWarning(LangMan.LS(LSID.DuplicateWarning));

            try {
                context.BeginUpdate();

                var result = context.Tree.CreateRecord(original.RecordType);
                result.Assign(original);

                return result;
            } finally {
                context.EndUpdate();
            }
        }

        public static void NotifyRecord(IBaseWindow baseWin, GDMRecord record, RecordAction action)
        {
            if (baseWin == null || record == null) return;

            switch (action) {
                case RecordAction.raAdd:
                case RecordAction.raEdit:
                    record.ChangeDate.ChangeDateTime = DateTime.Now;
                    break;

                case RecordAction.raDelete:
                    break;

                case RecordAction.raJump:
                    break;

                case RecordAction.raMoveUp:
                case RecordAction.raMoveDown:
                    break;
            }

            if (action != RecordAction.raJump) {
                baseWin.Context.SetModified();
                AppHost.Instance.NotifyRecord(baseWin, record, action);
            }
        }

        public static async Task<bool> AddIndividualFather(IView owner, IBaseWindow baseWin, ChangeTracker localUndoman, GDMIndividualRecord person)
        {
            bool result = false;

            GDMIndividualRecord father = await SelectPerson(owner, baseWin, person, TargetMode.tmChild, GDMSex.svMale);
            if (father == null) return result;

            if (father == person) {
                await AppHost.StdDialogs.ShowWarning(LangMan.LS(LSID.FatherAsChild));
                return result;
            }

            // here a family that already exists, selected by the user and with the required spouse, can be returned
            GDMFamilyRecord family = await baseWin.Context.GetChildFamily(person, true, father);
            if (family == null) return result;

            var husb = baseWin.Context.Tree.GetPtrValue<GDMIndividualRecord>(family.Husband);
            if (husb != null) {
                // selected family with husband
                if (husb == father) {
                    result = true;
                } else {
                    Logger.WriteError("BaseController.AddFather(): unforeseen situation");
                }
            } else {
                // new family
                result = localUndoman.DoOrdinaryOperation(OperationType.otFamilySpouseAttach, family, father);
            }

            return result;
        }

        public static async Task<bool> DeleteIndividualFather(IBaseWindow baseWin, ChangeTracker localUndoman, GDMIndividualRecord person)
        {
            bool result = false;

            if (await AppHost.StdDialogs.ShowQuestion(LangMan.LS(LSID.DetachFatherQuery))) {
                GDMFamilyRecord family = await baseWin.Context.GetChildFamily(person, false, null);
                if (family != null) {
                    GDMIndividualRecord father = baseWin.Context.Tree.GetPtrValue(family.Husband);
                    result = localUndoman.DoOrdinaryOperation(OperationType.otFamilySpouseDetach, family, father);
                }
            }

            return result;
        }

        public static async Task<bool> AddIndividualMother(IView owner, IBaseWindow baseWin, ChangeTracker localUndoman, GDMIndividualRecord person)
        {
            bool result = false;

            GDMIndividualRecord mother = await SelectPerson(owner, baseWin, person, TargetMode.tmChild, GDMSex.svFemale);
            if (mother == null) return result;

            if (mother == person) {
                await AppHost.StdDialogs.ShowWarning(LangMan.LS(LSID.MotherAsChild));
                return result;
            }

            // here a family that already exists, selected by the user and with the required spouse, can be returned
            GDMFamilyRecord family = await baseWin.Context.GetChildFamily(person, true, mother);
            if (family == null) return result;

            var wife = baseWin.Context.Tree.GetPtrValue<GDMIndividualRecord>(family.Wife);
            if (wife != null) {
                // selected family with wife
                if (wife == mother) {
                    result = true;
                } else {
                    Logger.WriteError("BaseController.AddMother(): unforeseen situation");
                }
            } else {
                // new family
                result = localUndoman.DoOrdinaryOperation(OperationType.otFamilySpouseAttach, family, mother);
            }
            return result;
        }

        public static async Task<bool> DeleteIndividualMother(IBaseWindow baseWin, ChangeTracker localUndoman, GDMIndividualRecord person)
        {
            bool result = false;

            if (await AppHost.StdDialogs.ShowQuestion(LangMan.LS(LSID.DetachMotherQuery))) {
                GDMFamilyRecord family = await baseWin.Context.GetChildFamily(person, false, null);
                if (family != null) {
                    GDMIndividualRecord mother = baseWin.Context.Tree.GetPtrValue(family.Wife);
                    result = localUndoman.DoOrdinaryOperation(OperationType.otFamilySpouseDetach, family, mother);
                }
            }

            return result;
        }


        public static async Task<bool> AddFamilyHusband(IView owner, IBaseWindow baseWin, ChangeTracker localUndoman, GDMFamilyRecord family)
        {
            bool result = false;

            var wife = baseWin.Context.Tree.GetPtrValue(family.Wife);
            GDMIndividualRecord husband = await SelectPerson(owner, baseWin, wife, TargetMode.tmSpouse, GDMSex.svMale);
            if (husband != null && family.Husband.IsEmpty()) {
                if (family.HasChild(husband)) {
                    await AppHost.StdDialogs.ShowWarning(LangMan.LS(LSID.FatherAsChild));
                    return result;
                }

                result = localUndoman.DoOrdinaryOperation(OperationType.otFamilySpouseAttach, family, husband);
            }

            return result;
        }

        public static async Task<bool> DeleteFamilyHusband(IBaseWindow baseWin, ChangeTracker localUndoman, GDMFamilyRecord family)
        {
            bool result = false;

            GDMIndividualRecord husband = baseWin.Context.Tree.GetPtrValue(family.Husband);
            if (!baseWin.Context.IsAvailableRecord(husband)) return false;

            if (await AppHost.StdDialogs.ShowQuestion(LangMan.LS(LSID.DetachHusbandQuery))) {
                result = localUndoman.DoOrdinaryOperation(OperationType.otFamilySpouseDetach, family, husband);
            }

            return result;
        }

        public static async Task<bool> AddFamilyWife(IView owner, IBaseWindow baseWin, ChangeTracker localUndoman, GDMFamilyRecord family)
        {
            bool result = false;

            var husband = baseWin.Context.Tree.GetPtrValue(family.Husband);
            GDMIndividualRecord wife = await SelectPerson(owner, baseWin, husband, TargetMode.tmSpouse, GDMSex.svFemale);
            if (wife != null && family.Wife.IsEmpty()) {
                if (family.HasChild(wife)) {
                    await AppHost.StdDialogs.ShowWarning(LangMan.LS(LSID.MotherAsChild));
                    return result;
                }

                result = localUndoman.DoOrdinaryOperation(OperationType.otFamilySpouseAttach, family, wife);
            }

            return result;
        }

        public static async Task<bool> DeleteFamilyWife(IBaseWindow baseWin, ChangeTracker localUndoman, GDMFamilyRecord family)
        {
            bool result = false;

            GDMIndividualRecord wife = baseWin.Context.Tree.GetPtrValue(family.Wife);
            if (!baseWin.Context.IsAvailableRecord(wife)) return false;

            if (await AppHost.StdDialogs.ShowQuestion(LangMan.LS(LSID.DetachWifeQuery))) {
                result = localUndoman.DoOrdinaryOperation(OperationType.otFamilySpouseDetach, family, wife);
            }

            return result;
        }

        #region Computer Vision

        public static void DetectFaces(IBaseWindow baseWin, GDMMultimediaRecord mediaRec, IImage image, IImageView imageView)
        {
            // computer vision (is the plugin enabled or not)
            var cvImpl = AppHost.Container.TryResolve<IComputerVision>();
            if (cvImpl == null) return;

            if (baseWin == null || mediaRec == null || image == null || imageView == null) return;

            var baseContext = baseWin.Context;

            var cvSubjects = cvImpl.DetectSubjects(image);

            if (cvSubjects.Length > 0) {
                imageView.ClearNamedRegions();

                for (int i = 0; i < cvSubjects.Length; i++) {
                    var subject = cvSubjects[i];

                    var faceImage = baseContext.LoadMediaImage(mediaRec, 0, -1, -1, subject.Face, true, false);
                    if (faceImage == null) continue;

                    string xref = cvImpl.PredictFace(faceImage, out float confidence);
                    if (confidence < 0.35f) continue;

                    var indiRec = baseContext.Tree.FindXRef<GDMIndividualRecord>(xref);
                    string indiName = (indiRec != null) ? indiRec.GetPrimaryFullName() : "Unknown";

                    imageView.AddNamedRegion(string.Format("{0} ({1}, {2:0.00})", indiName, xref, confidence), subject.Portrait);
                }

                imageView.Refresh();
            }
        }

        public static async Task SelectIndividualPortrait(IBaseWindow baseWin, GDMIndividualRecord iRec, GDMMultimediaLink mmLink)
        {
            // computer vision (is the plugin enabled or not)
            var cvImpl = AppHost.Container.TryResolve<IComputerVision>();
            if (cvImpl == null) return;

            await Task.Run(() => {
                SelectIndividualPortraitInt(baseWin, iRec, mmLink, cvImpl);
            });
        }

        private static void SelectIndividualPortraitInt(IBaseWindow baseWin, GDMIndividualRecord iRec, GDMMultimediaLink mmLink, IComputerVision cvImpl)
        {
            GDMMultimediaRecord mediaRecord = baseWin.Context.Tree.GetPtrValue<GDMMultimediaRecord>(mmLink);
            if (!GKUtils.MayContainPortrait(mediaRecord)) return;

            // protection against "retraining" - so that duplicates do not arrive indi-media
            string linkSign = string.Concat(iRec.UID, ":", mediaRecord.UID);
            if (cvImpl.HasMediaLink(linkSign)) return;

            ExtRect region = mmLink.CutoutPosition.Value;
            var image = baseWin.Context.LoadMediaImage(mediaRecord, 0, -1, -1, region, true, false);
            cvImpl.TrainFace(image, (int)iRec.GetId(), iRec.XRef);
            cvImpl.AddMediaLink(linkSign);
        }

        public static async Task SelectIndividualPortrait(IBaseWindow baseWin, GDMIndividualRecord iRec)
        {
            if (iRec == null) return;
            var mmLink = iRec.GetPrimaryMultimediaLink();
            if (mmLink == null) return;

            await SelectIndividualPortrait(baseWin, iRec, mmLink);
        }

        public static async Task CollectFaces(IBaseWindow baseWin)
        {
            var cvImpl = AppHost.Container.TryResolve<IComputerVision>();
            if (cvImpl == null) return;

            await Task.Run(() => {
                GDMTree tree = baseWin.Context.Tree;

                for (int k = 0, num2 = tree.RecordsCount; k < num2; k++) {
                    GDMRecord record = tree[k];
                    if (record.RecordType != GDMRecordType.rtIndividual || !record.HasMultimediaLinks) continue;

                    var iRec = (GDMIndividualRecord)record;
                    for (int i = 0, num = record.MultimediaLinks.Count; i < num; i++) {
                        var mmLink = record.MultimediaLinks[i];
                        SelectIndividualPortraitInt(baseWin, iRec, mmLink, cvImpl);
                    }
                }

                cvImpl.Save();
            });
        }

        #endregion

        public static async Task<bool> SelectPhotoRegion(IView owner, IBaseWindow baseWin, GDMMultimediaRecord mediaRecord, ExtRect region)
        {
            var indiRec = await SelectPerson(owner, baseWin, null, TargetMode.tmNone, GDMSex.svUnknown);
            if (indiRec == null) return false;

            GDMMultimediaLink mmLink = indiRec.GetPrimaryMultimediaLink();
            if (mmLink == null) {
                mmLink = indiRec.SetPrimaryMultimediaLink(mediaRecord);
                SetMultimediaLinkRegion(mmLink, region, true);
            } else {
                mmLink = indiRec.AddMultimedia(mediaRecord);
                SetMultimediaLinkRegion(mmLink, region, false);
            }

            await SelectIndividualPortrait(baseWin, indiRec, mmLink);

            return true;
        }

        public static void SetMultimediaLinkRegion(GDMMultimediaLink mmLink, ExtRect selectionRegion, bool isPrimary)
        {
            if (mmLink != null) {
                mmLink.CutoutPosition.Value = selectionRegion;
                mmLink.IsPrimaryCutout = isPrimary;
            }
        }

        public static async Task<bool> SelectPortraitRegion(IView owner, IBaseWindow baseWin, GDMMultimediaLink mmLink)
        {
            bool result;
            using (var dlg = AppHost.ResolveDialog<IPortraitSelectDlg>(baseWin)) {
                dlg.MultimediaLink = mmLink;
                result = await AppHost.Instance.ShowModalAsync(dlg, owner, false);
            }
            return result;
        }

        public static async Task<bool> AddIndividualPortrait(IView owner, IBaseWindow baseWin, ChangeTracker localUndoman, GDMIndividualRecord iRec)
        {
            GDMMultimediaRecord mmRec = await SelectRecord(owner, baseWin, GDMRecordType.rtMultimedia, null) as GDMMultimediaRecord;
            if (mmRec == null) return false;

            // remove previous portrait link
            GDMMultimediaLink mmLink = iRec.GetPrimaryMultimediaLink();
            if (mmLink != null) {
                mmLink.IsPrimary = false;
            }

            // set new portrait link
            mmLink = iRec.SetPrimaryMultimediaLink(mmRec);

            // select portrait area
            bool result = await SelectPortraitRegion(owner, baseWin, mmLink);

            if (result) {
                result = localUndoman.DoOrdinaryOperation(OperationType.otIndividualPortraitAttach, iRec, mmLink);
                if (result) {
                    await SelectIndividualPortrait(baseWin, iRec, mmLink);
                }
            }

            return result;
        }

        public static bool DeleteIndividualPortrait(IBaseWindow baseWin, ChangeTracker localUndoman, GDMIndividualRecord iRec)
        {
            GDMMultimediaLink mmLink = iRec.GetPrimaryMultimediaLink();
            if (mmLink != null) {
                return localUndoman.DoOrdinaryOperation(OperationType.otIndividualPortraitDetach, iRec, mmLink);
            }
            return false;
        }

        public static async void ShowRecMerge(IView owner, IBaseWindow baseWin, GDMRecord rec1, GDMRecord rec2)
        {
            try {
                baseWin.Context.BeginUpdate();
                using (var dlg = AppHost.Container.Resolve<IRecMergeDlg>(baseWin)) {
                    dlg.SetRec1(rec1);
                    dlg.SetRec2(rec2);
                    await AppHost.Instance.ShowModalAsync(dlg, owner, false);
                }
            } finally {
                baseWin.Context.EndUpdate();
            }
        }

        public static async Task<GDMFamilyRecord> SelectFamily(IBaseWindow baseWin, IView owner, GDMIndividualRecord target, TargetMode targetMode = TargetMode.tmFamilyChild)
        {
            GDMFamilyRecord result;

            try {
                using (var dlg = AppHost.ResolveDialog<IRecordSelectDialog>(baseWin, GDMRecordType.rtFamily)) {
                    dlg.SetTarget(targetMode, target, GDMSex.svUnknown);

                    if (await AppHost.Instance.ShowModalAsync(dlg, owner, false)) {
                        result = dlg.ResultRecord as GDMFamilyRecord;
                    } else {
                        result = null;
                    }
                }
            } catch (Exception ex) {
                Logger.WriteError("BaseController.SelectFamily()", ex);
                result = null;
            }

            return result;
        }

        public static async Task<GDMIndividualRecord> SelectPerson(IView owner, IBaseWindow baseWin, GDMIndividualRecord target, TargetMode targetMode, GDMSex needSex)
        {
            GDMIndividualRecord result;

            try {
                using (var dlg = AppHost.ResolveDialog<IRecordSelectDialog>(baseWin, GDMRecordType.rtIndividual)) {
                    dlg.SetTarget(targetMode, target, needSex);

                    if (await AppHost.Instance.ShowModalAsync(dlg, owner, false)) {
                        result = dlg.ResultRecord as GDMIndividualRecord;
                    } else {
                        result = null;
                    }
                }
            } catch (Exception ex) {
                Logger.WriteError("BaseController.SelectPerson()", ex);
                result = null;
            }

            return result;
        }

        public static async Task<GDMRecord> SelectRecord(IView owner, IBaseWindow baseWin, GDMRecordType mode, params object[] args)
        {
            GDMRecord result;

            try {
                using (var dlg = AppHost.ResolveDialog<IRecordSelectDialog>(baseWin, mode)) {
                    var flt = (args != null && args.Length > 0) ? (args[0] as string) : "*";
                    dlg.SetTarget(TargetMode.tmNone, null, GDMSex.svUnknown, flt);

                    if (await AppHost.Instance.ShowModalAsync(dlg, owner, false)) {
                        result = dlg.ResultRecord;
                    } else {
                        result = null;
                    }
                }
            } catch (Exception ex) {
                Logger.WriteError("BaseController.SelectRecord()", ex);
                result = null;
            }

            return result;
        }

        public static async Task<GDMIndividualRecord> AddChildForParent(IView owner, IBaseWindow baseWin, GDMIndividualRecord parent, GDMSex needSex)
        {
            GDMIndividualRecord resultChild = null;
            if (parent == null) return resultChild;

            var baseContext = baseWin.Context;
            if (parent.SpouseToFamilyLinks.Count > 1) {
                await AppHost.StdDialogs.ShowError(LangMan.LS(LSID.ThisPersonHasSeveralFamilies));
            } else {
                GDMFamilyRecord family = (parent.SpouseToFamilyLinks.Count == 0) ? null : baseContext.Tree.GetPtrValue(parent.SpouseToFamilyLinks[0]);
                GDMIndividualRecord father = (family == null) ? null : baseContext.Tree.GetPtrValue(family.Husband);
                if (father == null && parent.Sex == GDMSex.svMale) {
                    father = parent;
                }

                GDMIndividualRecord child = await SelectPerson(owner, baseWin, father, TargetMode.tmParent, needSex);

                if (child != null) {
                    if (family == null) {
                        family = baseContext.AddFamilyForSpouse(parent);
                        if (family == null) {
                            return null;
                        }
                    }

                    if (family.HasMember(child)) {
                        await AppHost.StdDialogs.ShowAlert(LangMan.LS(LSID.InvalidLink));
                        return null;
                    }

                    if (family.AddChild(child)) {
                        // this repetition necessary, because the call of CreatePersonDialog only works if person already has a father,
                        // what to call AddChild () is no; all this is necessary in order to in the namebook were correct patronymics.
                        baseContext.ImportNames(child);

                        baseContext.ProcessIndividual(child);

                        resultChild = child;
                    }
                }
            }

            return resultChild;
        }

        public static async Task<GDMIndividualRecord> SelectSpouseFor(IView owner, IBaseWindow baseWin, GDMIndividualRecord iRec)
        {
            if (iRec == null)
                throw new ArgumentNullException(nameof(iRec));

            GDMSex needSex;
            switch (iRec.Sex) {
                case GDMSex.svMale:
                    needSex = GDMSex.svFemale;
                    break;

                case GDMSex.svFemale:
                    needSex = GDMSex.svMale;
                    break;

                default:
                    // for a person of undetermined sex the spouse is selected without
                    // a sex restriction; the slot is chosen by GDMFamilyRecord.AddSpouse()
                    needSex = GDMSex.svUnknown;
                    break;
            }

            return await SelectPerson(owner, baseWin, iRec, TargetMode.tmSpouse, needSex);
        }

        #endregion

        #region Aux

        public static bool DetectCycle(GDMTree tree, GDMIndividualRecord iRec)
        {
            string res = TreeInspector.DetectCycle(tree, iRec);
            if (!string.IsNullOrEmpty(res)) {
                AppHost.StdDialogs.ShowError(string.Format(LangMan.LS(LSID.DetectedDataLoop), res));
                return true;
            }
            return false;
        }

        public static void ShowTreeChart(IBaseWindow baseWin, GDMIndividualRecord selPerson, TreeChartKind chartKind)
        {
            try {
                if (baseWin == null) return;

                if (selPerson == null) {
                    var mruFile = AppHost.Instance.GetMRUFile(baseWin);
                    if (mruFile != null) {
                        selPerson = baseWin.Context.Tree.FindXRef<GDMIndividualRecord>(mruFile.LastTreeRecord);
                    }
                }

                if (selPerson == null) return;

                if (DetectCycle(baseWin.Context.Tree, selPerson)) return;

                if (TreeChartModel.CheckTreeChartSize(baseWin.Context.Tree, selPerson, chartKind)) {
                    var fmChart = AppHost.Container.Resolve<ITreeChartWin>(baseWin);
                    fmChart.GenChart(selPerson, chartKind);
                    AppHost.Instance.ShowWindow(fmChart);
                }
            } catch (Exception ex) {
                Logger.WriteError("BaseController.ShowTreeChart()", ex);
            }
        }

        public static void ShowCircleChart(IBaseWindow baseWin, CircleChartType chartKind)
        {
            try {
                var selPerson = baseWin.GetSelectedPerson();
                if (selPerson == null) return;

                if (BaseController.DetectCycle(baseWin.Context.Tree, selPerson)) return;

                var fmChart = AppHost.Container.Resolve<ICircleChartWin>(baseWin, selPerson, chartKind);
                AppHost.Instance.ShowWindow(fmChart);
            } catch (Exception ex) {
                Logger.WriteError("BaseController.ShowCircleChart()", ex);
            }
        }

        #endregion

        #region Media

        public static void ShowMedia(IBaseWindow baseWin, string link, bool modal)
        {
            try {
                string[] parts = link.Remove(0, GKData.INFO_HREF_VIEW.Length).Split('_');

                string xref = parts[0];
                int fileNum = (parts.Length > 1) ? int.Parse(parts[1]) : 0;

                var mmRec = baseWin.Context.Tree.FindXRef<GDMMultimediaRecord>(xref);
                if (mmRec != null) {
                    ShowMedia(baseWin, mmRec, fileNum, false);
                }
            } catch (Exception ex) {
                Logger.WriteError("BaseController.ShowMedia.1()", ex);
            }
        }

        public static void ShowMedia(IBaseWindow baseWin, GDMMultimediaRecord mediaRec, int fileNum, bool modal)
        {
            if (mediaRec == null)
                throw new ArgumentNullException(nameof(mediaRec));

            GDMFileReferenceWithTitle fileRef = mediaRec.FileReferences[fileNum];
            if (fileRef == null) return;

            if (!GKUtils.UseEmbeddedViewer(fileRef.GetMultimediaFormat())) {
                string targetFile = baseWin.Context.MediaLoad(fileRef);
                GKUtils.LoadExtFile(targetFile);
            } else {
                var mediaViewer = AppHost.Container.Resolve<IMediaViewerWin>(baseWin);
                try {
                    mediaViewer.MultimediaRecord = mediaRec;
                    mediaViewer.FileReference = fileRef;

                    mediaViewer.Show(true);
                } catch (Exception ex) {
                    if (mediaViewer != null) mediaViewer.Dispose();
                    Logger.WriteError("BaseController.ShowMedia.0()", ex);
                }
            }
        }

        #endregion

        #region Maps

        public static void ShowMap(IBaseWindow baseWin, List<GeoPoint> fixedPoints = null)
        {
            try {
#if !TERM
                var mapsWin = AppHost.Container.Resolve<IMapsViewerWin>(baseWin);
                if (fixedPoints != null) {
                    mapsWin.ShowFixedPoints(fixedPoints);
                }
                AppHost.Instance.ShowWindow(mapsWin);
#endif
            } catch (Exception ex) {
                Logger.WriteError("BaseController.ShowMap()", ex);
            }
        }

        public static void ShowMap_Sub(IBaseWindow baseWin, GDMLocationRecord locRec)
        {
            var tree = baseWin.Context.Tree;
            var subLinks = new HashSet<GDMLocationRecord>();
            GKUtils.GetLocationRecursiveSubordinateLinks(tree, locRec, subLinks, true);

            var geoPoints = new List<GeoPoint>();
            foreach (var location in subLinks) {
                string locName = GKUtils.GetRecordName(tree, location, false);
                var mapPt = location.Map;
                geoPoints.Add(new GeoPoint(mapPt.Lati, mapPt.Long, locName));
            }

            ShowMap(baseWin, geoPoints);
        }

        public static void ShowMap_Indi(IBaseWindow baseWin, GDMLocationRecord locRec)
        {
            var tree = baseWin.Context.Tree;
            var subLinks = new HashSet<GDMLocationRecord>();
            GKUtils.GetLocationRecursiveSubordinateLinks(tree, locRec, subLinks, true);

            var selectedIndividuals = baseWin.GetContentList(GDMRecordType.rtIndividual).Cast<GDMIndividualRecord>();

            var locName = new StringBuilder();

            var geoPoints = new List<GeoPoint>();
            foreach (var location in subLinks) {
                var individualRecords = new HashSet<GDMIndividualRecord>();
                GKUtils.GetLocationIndividuals(tree, location, individualRecords);

                individualRecords.IntersectWith(selectedIndividuals);
                if (individualRecords.Count == 0) continue;

                locName.AppendLine(GKUtils.GetRecordName(tree, location, false));
                var mapPt = location.Map;

                foreach (var iRec in individualRecords) {
                    string iName = GKUtils.GetRecordName(tree, iRec, false);
                    locName.AppendLine(iName);
                }

                geoPoints.Add(new GeoPoint(mapPt.Lati, mapPt.Long, locName.ToString()));
                locName.Clear();
            }

            ShowMap(baseWin, geoPoints);
        }

        public static void ShowMap_IndiList(IBaseWindow baseWin, List<GDMIndividualRecord> indiList)
        {
            var tree = baseWin.Context.Tree;

            var locations = new Dictionary<GDMLocationRecord, HashSet<GDMIndividualRecord>>();

            for (int i = 0; i < indiList.Count; i++) {
                var indiRec = indiList[i];

                var locs = new HashSet<GDMLocationRecord>();
                GKUtils.GetIndividualLocations(tree, indiRec, locs);

                foreach (var locRec in locs) {
                    if (locRec.Map.IsEmpty()) continue;

                    HashSet<GDMIndividualRecord> indiSet = null;
                    if (!locations.TryGetValue(locRec, out indiSet)) {
                        indiSet = new HashSet<GDMIndividualRecord>();
                        locations.Add(locRec, indiSet);
                    }
                    indiSet.Add(indiRec);
                }
            }

            var locName = new StringBuilder();
            var geoPoints = new List<GeoPoint>();
            foreach (var location in locations) {
                var locRec = location.Key;
                var indiSet = location.Value;

                locName.AppendLine(GKUtils.GetRecordName(tree, locRec, false));
                var mapPt = locRec.Map;

                foreach (var iRec in indiSet) {
                    string iName = GKUtils.GetRecordName(tree, iRec, false);
                    locName.AppendLine(iName);
                }

                geoPoints.Add(new GeoPoint(mapPt.Lati, mapPt.Long, locName.ToString()));
                locName.Clear();
            }

            ShowMap(baseWin, geoPoints);
        }

        #endregion
    }
}
