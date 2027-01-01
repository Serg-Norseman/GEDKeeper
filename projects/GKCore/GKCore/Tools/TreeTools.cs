/*
 *  GEDKeeper, the personal genealogical database editor.
 *  Copyright (C) 2009-2026 by Sergey V. Zhdanovskih.
 *
 *  Licensed under the GNU General Public License (GPL) v3.
 *  See LICENSE file in the project root for full license information.
 */

using System;
using System.Collections.Generic;
using System.Text.RegularExpressions;
using System.Threading.Tasks;
using BSLib;
using BSLib.DataViz.SmartGraph;
using GDModel;
using GDModel.Providers.GEDCOM;
using GKCore.Design;
using GKCore.Design.Controls;
using GKCore.Kinships;
using GKCore.Lists;
using GKCore.Locales;

namespace GKCore.Tools
{
    public enum TreeWalkMode
    {
        twmAll,
        twmFamily,
        twmAncestors,
        twmDescendants,
        twmBlood,
        twmNone
    }

    /// <summary>
    /// The kind of the common link between a group of persons: a common
    /// blood ancestor covering all of them, a common descendant joining
    /// their lines, a single person, or none found.
    /// </summary>
    public enum CommonLinkKind
    {
        None,
        Single,
        CommonAncestor,
        CommonDescendant
    }


    /// <summary>
    /// Options for the tree split: auxiliary records, included in the exported part
    /// of the database in addition to the selected persons and their families.
    /// </summary>
    public sealed class TreeSplitOptions
    {
        public bool IncludeGroups;
        public bool IncludeResearches;
        public bool IncludeLocations;

        public TreeSplitOptions()
        {
            ResetDefaults();
        }

        public void ResetDefaults()
        {
            IncludeGroups = true;
            IncludeResearches = false;
            IncludeLocations = false;
        }
    }


    /// <summary>
    ///
    /// </summary>
    public static class TreeTools
    {
        private const string CRLF = "\r\n";


        #region Patriarchs Search

        public static bool PL_SearchAnc(GDMTree tree, GDMIndividualRecord descendant, GDMIndividualRecord searchRec, bool onlyMaleLine)
        {
            if (descendant == null) return false;

            bool res = (descendant == searchRec);

            if (!res && descendant.ChildToFamilyLinks.Count > 0) {
                GDMFamilyRecord family = tree.GetPtrValue(descendant.ChildToFamilyLinks[0]);

                GDMIndividualRecord ancestor = tree.GetPtrValue(family.Husband);
                if (ancestor != null) {
                    res = PL_SearchAnc(tree, ancestor, searchRec, onlyMaleLine);
                    if (res) return true;
                }

                /*if (!onlyMaleLine) {
                    ancestor = family.GetWife();
                    if (ancestor != null) {
                        res = PL_SearchAnc2(ancestor, searchRec, onlyMaleLine);
                        if (res) return true;
                    }
                }*/
            }

            return res;
        }

        /// <summary>
        /// Search of crossing of two individuals.
        /// </summary>
        /// <param name="ancestorRec"></param>
        /// <param name="searchRec"></param>
        /// <returns>crossing of two individuals</returns>
        public static GDMIndividualRecord PL_SearchDesc(GDMTree tree, GDMIndividualRecord ancestorRec, GDMIndividualRecord searchRec)
        {
            GDMIndividualRecord cross = null;

            int num = ancestorRec.SpouseToFamilyLinks.Count;
            for (int i = 0; i < num; i++) {
                GDMFamilyRecord family = tree.GetPtrValue(ancestorRec.SpouseToFamilyLinks[i]);
                GDMIndividualRecord spouse = tree.GetSpouseBy(family, ancestorRec);

                if (spouse != null) {
                    bool res = PL_SearchAnc(tree, spouse, searchRec, (ancestorRec.Sex == GDMSex.svFemale));
                    if (res) {
                        cross = ancestorRec;
                        return cross;
                    }
                }

                if (ancestorRec.Sex == GDMSex.svMale) {
                    int num2 = family.Children.Count;
                    for (int j = 0; j < num2; j++) {
                        GDMIndividualRecord child = tree.GetPtrValue(family.Children[j]);
                        cross = PL_SearchDesc(tree, child, searchRec);
                        if (cross != null) return cross;
                    }
                }
            }

            return null;
        }

        public static GDMFamilyRecord PL_SearchIntersection(GDMTree tree, GDMIndividualRecord ancestor, GDMIndividualRecord searchRec)
        {
            int num = ancestor.SpouseToFamilyLinks.Count;
            for (int i = 0; i < num; i++) {
                GDMFamilyRecord family = tree.GetPtrValue(ancestor.SpouseToFamilyLinks[i]);
                GDMIndividualRecord spouse = tree.GetSpouseBy(family, ancestor);

                if (spouse != null) {
                    bool res = PL_SearchAnc(tree, spouse, searchRec, (ancestor.Sex == GDMSex.svFemale));
                    if (res) return family;
                }

                if (ancestor.Sex == GDMSex.svMale) {
                    int num2 = family.Children.Count;
                    for (int j = 0; j < num2; j++) {
                        GDMIndividualRecord child = tree.GetPtrValue(family.Children[j]);

                        GDMFamilyRecord res = PL_SearchIntersection(tree, child, searchRec);
                        if (res != null) return res;
                    }
                }
            }

            return null;
        }

        public static void GenPatriarchsGraphviz(IBaseWindow baseWin, string outpath, int minGens, bool loneSuppress, IProgressController progress)
        {
            if (baseWin == null)
                throw new ArgumentNullException(nameof(baseWin));

            string[] options = { "ratio=auto" };
            GraphvizWriter gvw = new GraphvizWriter("Family Tree", options);

            var patList = PatriarchsMan.GetPatriarchsLinks(baseWin.Context, minGens, false, loneSuppress, progress);

            int num = patList.Count;
            for (int i = 0; i < num; i++) {
                PatriarchObj pObj = patList[i];

                if (!loneSuppress || pObj.HasLinks) {
                    string color = (pObj.IRec.Sex == GDMSex.svFemale) ? "pink" : "blue";
                    gvw.WriteNode(pObj.IRec.XRef, GKUtils.GetNameString(pObj.IRec, true, false), "filled", color, "box");
                }
            }
            for (int i = 0; i < num; i++) {
                PatriarchObj pat1 = patList[i];

                int num2 = pat1.Links.Count;
                for (int k = 0; k < num2; k++) {
                    PatriarchObj pat2 = pat1.Links[k];
                    gvw.WriteEdge(pat1.IRec.XRef, pat2.IRec.XRef);
                }
            }

            gvw.SaveFile(outpath);
        }

        #endregion

        #region Tree Walk

        public delegate bool WalkProc<T>(GDMIndividualRecord iRec, GDMIndividualRecord prevRec, KinshipType kinshipType, int generation, TreeWalkMode mode, T extData);

        public static void WalkTree<T>(GDMTree tree, GDMIndividualRecord iRec, TreeWalkMode mode, WalkProc<T> walkProc, T extData)
        {
            if (tree == null)
                throw new ArgumentNullException(nameof(tree));

            if (iRec == null)
                throw new ArgumentNullException(nameof(iRec));

            if (walkProc == null)
                throw new ArgumentNullException(nameof(walkProc));

            if (extData == null)
                throw new ArgumentNullException(nameof(extData));

            WalkTreeInt(tree, iRec, null, KinshipType.ktNone, 0, mode, walkProc, extData);
        }

        public static void WalkTree(GDMTree tree, GDMIndividualRecord iRec, TreeWalkMode mode, List<GDMRecord> walkList)
        {
            if (tree == null)
                throw new ArgumentNullException(nameof(tree));

            if (iRec == null)
                throw new ArgumentNullException(nameof(iRec));

            if (walkList == null)
                throw new ArgumentNullException(nameof(walkList));

            WalkTreeInt(tree, iRec, null, KinshipType.ktNone, 0, mode, DefaultWalkProc, walkList);
        }

        private static bool DefaultWalkProc(GDMIndividualRecord iRec, GDMIndividualRecord prevRec, KinshipType kinshipType, int generation, TreeWalkMode mode, List<GDMRecord> extData)
        {
            List<GDMRecord> walkList = extData;
            bool resContinue = (iRec != null && !walkList.Contains(iRec));
            if (resContinue) {
                walkList.Add(iRec);
            }
            return resContinue;
        }

        private static void WalkTreeInt<T>(GDMTree tree, GDMIndividualRecord iRec, GDMIndividualRecord prevRec, KinshipType kinshipType, int generation, TreeWalkMode mode, WalkProc<T> walkProc, T extData)
        {
            if (iRec == null || !walkProc(iRec, prevRec, kinshipType, generation, mode, extData)) return;

            if (mode == TreeWalkMode.twmNone) return;

            if (mode == TreeWalkMode.twmBlood) {
                // the blood component of a clan: the ancestors and the
                // descendants of every walked person, the spouses are not
                // walked at all (no callback, no recursion), so the spouse
                // links do not glue unrelated clans into one component.
                // The direction guards the closure: a person reached as a
                // descendant walks only its own descendants (its other
                // parent is an in-law of this component, not its blood);
                // an upward-reached person walks its ancestors and the
                // branches of its siblings
                bool walkUp = (kinshipType == KinshipType.ktNone
                    || kinshipType == KinshipType.ktFather || kinshipType == KinshipType.ktMother);
                bool walkDown = (kinshipType == KinshipType.ktNone || kinshipType == KinshipType.ktChild);

                if (walkUp) {
                    int num = iRec.ChildToFamilyLinks.Count;
                    for (int i = 0; i < num; i++) {
                        var family = tree.GetPtrValue(iRec.ChildToFamilyLinks[i]);
                        if (family != null) {
                            GDMIndividualRecord father, mother;
                            tree.GetSpouses(family, out father, out mother);

                            WalkTreeInt(tree, father, iRec, KinshipType.ktFather, generation - 1, mode, walkProc, extData);
                            WalkTreeInt(tree, mother, iRec, KinshipType.ktMother, generation - 1, mode, walkProc, extData);

                            int num3 = family.Children.Count;
                            for (int j = 0; j < num3; j++) {
                                GDMIndividualRecord child = tree.GetPtrValue(family.Children[j]);
                                WalkTreeInt(tree, child, iRec, KinshipType.ktChild, generation, mode, walkProc, extData);
                            }
                        }
                    }
                }

                if (walkDown) {
                    int num2 = iRec.SpouseToFamilyLinks.Count;
                    for (int i = 0; i < num2; i++) {
                        var family = tree.GetPtrValue(iRec.SpouseToFamilyLinks[i]);
                        if (family == null) continue;

                        int num3 = family.Children.Count;
                        for (int j = 0; j < num3; j++) {
                            GDMIndividualRecord child = tree.GetPtrValue(family.Children[j]);
                            WalkTreeInt(tree, child, iRec, KinshipType.ktChild, generation + 1, mode, walkProc, extData);
                        }
                    }
                }
                return;
            }

            if (mode == TreeWalkMode.twmAll || mode == TreeWalkMode.twmAncestors) {
                for (int i = 0, num = iRec.ChildToFamilyLinks.Count; i < num; i++) {
                    var family = tree.GetPtrValue(iRec.ChildToFamilyLinks[i]);
                    if (family != null) {
                        GDMIndividualRecord father, mother;
                        tree.GetSpouses(family, out father, out mother);

                        WalkTreeInt(tree, father, iRec, KinshipType.ktFather, generation - 1, mode, walkProc, extData);
                        WalkTreeInt(tree, mother, iRec, KinshipType.ktMother, generation - 1, mode, walkProc, extData);
                    }
                }
            }

            // twmAll, twmFamily, twmDescendants
            if (mode < TreeWalkMode.twmAncestors || mode == TreeWalkMode.twmDescendants) {
                int num = iRec.SpouseToFamilyLinks.Count;
                for (int i = 0; i < num; i++) {
                    GDMFamilyRecord family = tree.GetPtrValue(iRec.SpouseToFamilyLinks[i]);
                    GDMIndividualRecord spouse = (iRec.Sex == GDMSex.svMale) ? tree.GetPtrValue(family.Wife) : tree.GetPtrValue(family.Husband);

                    TreeWalkMode intMode = ((mode == TreeWalkMode.twmAll) ? TreeWalkMode.twmAll : TreeWalkMode.twmNone);
                    WalkTreeInt(tree, spouse, iRec, KinshipType.ktSpouse, generation, intMode, walkProc, extData);

                    switch (mode) {
                        case TreeWalkMode.twmAll:
                            intMode = TreeWalkMode.twmAll;
                            break;

                        case TreeWalkMode.twmFamily:
                            intMode = TreeWalkMode.twmNone;
                            break;

                        case TreeWalkMode.twmDescendants:
                            intMode = TreeWalkMode.twmDescendants;
                            break;
                    }

                    int num2 = family.Children.Count;
                    for (int j = 0; j < num2; j++) {
                        GDMIndividualRecord child = tree.GetPtrValue(family.Children[j]);
                        WalkTreeInt(tree, child, iRec, KinshipType.ktChild, generation + 1, intMode, walkProc, extData);
                    }
                }
            }
        }

        #endregion

        #region Common links

        private static HashSet<GDMIndividualRecord> GetAncestorsClosure(GDMTree tree, GDMIndividualRecord rec,
            Dictionary<GDMIndividualRecord, HashSet<GDMIndividualRecord>> cache, HashSet<GDMIndividualRecord> guard)
        {
            HashSet<GDMIndividualRecord> cached;
            if (cache.TryGetValue(rec, out cached)) return cached;

            var result = new HashSet<GDMIndividualRecord>();

            // cycle guard: genealogical data may contain erroneous cycles,
            // in-cycle nodes are cut without caching the partial result
            if (!guard.Add(rec)) return result;

            int num = rec.ChildToFamilyLinks.Count;
            for (int i = 0; i < num; i++) {
                GDMFamilyRecord family = tree.GetPtrValue(rec.ChildToFamilyLinks[i]);
                if (family == null) continue;

                GDMIndividualRecord father, mother;
                tree.GetSpouses(family, out father, out mother);

                if (father != null && father != rec) {
                    result.Add(father);
                    result.UnionWith(GetAncestorsClosure(tree, father, cache, guard));
                }

                if (mother != null && mother != rec) {
                    result.Add(mother);
                    result.UnionWith(GetAncestorsClosure(tree, mother, cache, guard));
                }
            }

            guard.Remove(rec);
            cache[rec] = result;
            return result;
        }

        private static HashSet<GDMIndividualRecord> GetDescendantsClosure(GDMTree tree, GDMIndividualRecord rec,
            Dictionary<GDMIndividualRecord, HashSet<GDMIndividualRecord>> cache, HashSet<GDMIndividualRecord> guard)
        {
            HashSet<GDMIndividualRecord> cached;
            if (cache.TryGetValue(rec, out cached)) return cached;

            var result = new HashSet<GDMIndividualRecord>();

            if (!guard.Add(rec)) return result;

            int num = rec.SpouseToFamilyLinks.Count;
            for (int i = 0; i < num; i++) {
                GDMFamilyRecord family = tree.GetPtrValue(rec.SpouseToFamilyLinks[i]);
                if (family == null) continue;

                int num2 = family.Children.Count;
                for (int j = 0; j < num2; j++) {
                    GDMIndividualRecord child = tree.GetPtrValue(family.Children[j]);

                    if (child != null && child != rec) {
                        result.Add(child);
                        result.UnionWith(GetDescendantsClosure(tree, child, cache, guard));
                    }
                }
            }

            guard.Remove(rec);
            cache[rec] = result;
            return result;
        }

        // deterministic pick among the minimal common ancestors: none of the
        // other candidates is its strict ancestor; the largest clan wins, the
        // XRef comparison breaks the ties
        private static GDMIndividualRecord SelectCommonAncestor(GDMTree tree, HashSet<GDMIndividualRecord> candidates,
            Dictionary<GDMIndividualRecord, HashSet<GDMIndividualRecord>> cache, HashSet<GDMIndividualRecord> guard)
        {
            GDMIndividualRecord result = null;
            int bestCount = -1;

            foreach (GDMIndividualRecord cand in candidates) {
                bool isMinimal = true;
                foreach (GDMIndividualRecord other in candidates) {
                    if (other != cand && GetAncestorsClosure(tree, other, cache, guard).Contains(cand)) {
                        isMinimal = false;
                        break;
                    }
                }
                if (!isMinimal) continue;

                int descCount = GKUtils.GetDescendantsCount(tree, cand);
                if (result == null || descCount > bestCount || (descCount == bestCount && string.Compare(cand.XRef, result.XRef) < 0)) {
                    result = cand;
                    bestCount = descCount;
                }
            }

            return result;
        }

        // symmetric pick among the minimal common descendants (the join point
        // of the lines closest to the persons)
        private static GDMIndividualRecord SelectCommonDescendant(GDMTree tree, HashSet<GDMIndividualRecord> candidates,
            Dictionary<GDMIndividualRecord, HashSet<GDMIndividualRecord>> cache, HashSet<GDMIndividualRecord> guard)
        {
            GDMIndividualRecord result = null;
            int bestCount = -1;

            foreach (GDMIndividualRecord cand in candidates) {
                bool isMinimal = true;
                foreach (GDMIndividualRecord other in candidates) {
                    if (other != cand && GetDescendantsClosure(tree, other, cache, guard).Contains(cand)) {
                        isMinimal = false;
                        break;
                    }
                }
                if (!isMinimal) continue;

                int descCount = GKUtils.GetDescendantsCount(tree, cand);
                if (result == null || descCount > bestCount || (descCount == bestCount && string.Compare(cand.XRef, result.XRef) < 0)) {
                    result = cand;
                    bestCount = descCount;
                }
            }

            return result;
        }

        /// <summary>
        /// Fast blood-only determination of the common link between 2+N persons
        /// of one database component: the nearest common ancestor covering all
        /// of them, or the nearest common descendant joining their lines.
        /// Works directly on the GDM objects, without kinship graphs.
        /// </summary>
        public static GDMIndividualRecord FindCommonLink(GDMTree tree, IList<GDMIndividualRecord> persons, out CommonLinkKind linkKind)
        {
            linkKind = CommonLinkKind.None;

            int num = (persons == null) ? 0 : persons.Count;
            if (num == 0) return null;

            if (num == 1) {
                linkKind = CommonLinkKind.Single;
                return persons[0];
            }

            var ancCache = new Dictionary<GDMIndividualRecord, HashSet<GDMIndividualRecord>>();
            var guard = new HashSet<GDMIndividualRecord>();

            HashSet<GDMIndividualRecord> common = null;
            for (int i = 0; i < num; i++) {
                HashSet<GDMIndividualRecord> anc = GetAncestorsClosure(tree, persons[i], ancCache, guard);
                if (common == null) {
                    common = new HashSet<GDMIndividualRecord>(anc);
                } else {
                    common.IntersectWith(anc);
                }
                if (common.Count == 0) break;
            }

            if (common != null && common.Count > 0) {
                GDMIndividualRecord anchor = SelectCommonAncestor(tree, common, ancCache, guard);
                if (anchor != null) {
                    linkKind = CommonLinkKind.CommonAncestor;
                    return anchor;
                }
            }

            var descCache = new Dictionary<GDMIndividualRecord, HashSet<GDMIndividualRecord>>();
            common = null;
            for (int i = 0; i < num; i++) {
                HashSet<GDMIndividualRecord> desc = GetDescendantsClosure(tree, persons[i], descCache, guard);
                if (common == null) {
                    common = new HashSet<GDMIndividualRecord>(desc);
                } else {
                    common.IntersectWith(desc);
                }
                if (common.Count == 0) break;
            }

            if (common != null && common.Count > 0) {
                GDMIndividualRecord anchor = SelectCommonDescendant(tree, common, descCache, guard);
                if (anchor != null) {
                    linkKind = CommonLinkKind.CommonDescendant;
                    return anchor;
                }
            }

            return null;
        }

        /// <summary>
        /// The patriarch of a database component: a person without own parents
        /// (a root of a clan line) with the largest clan; the male line is
        /// preferred, the XRef order breaks the ties.
        /// </summary>
        public static GDMIndividualRecord FindComponentPatriarch(GDMTree tree, IList<GDMIndividualRecord> persons)
        {
            GDMIndividualRecord result = null;
            int bestCount = -1;

            int num = (persons == null) ? 0 : persons.Count;
            for (int i = 0; i < num; i++) {
                GDMIndividualRecord rec = persons[i];
                if (rec.ChildToFamilyLinks.Count > 0) continue;

                int descCount = GKUtils.GetDescendantsCount(tree, rec);
                bool better = (result == null || descCount > bestCount);
                if (!better && descCount == bestCount) {
                    better = (result.Sex != GDMSex.svMale && rec.Sex == GDMSex.svMale)
                        || (result.Sex == rec.Sex && string.Compare(rec.XRef, result.XRef) < 0);
                }

                if (better) {
                    result = rec;
                    bestCount = descCount;
                }
            }

            return result;
        }

        #endregion

        #region Merge trees and records

        public static void MergeTree(GDMTree mainTree, GDMTree extTree, ITextOutput logBox, bool selfTest = false)
        {
            if (mainTree == null)
                throw new ArgumentNullException(nameof(mainTree));

            if (extTree == null)
                throw new ArgumentNullException(nameof(extTree));

            if (logBox != null) {
                logBox.Clear();
                logBox.AppendText(string.Format(LangMan.LS(LSID.MainBaseSize), mainTree.RecordsCount.ToString()) + CRLF);
            }

            List<int> fragments = new List<int>();
            if (selfTest) {
                var tmpFrags = TreeTools.SearchTreeFragments(mainTree, null);
                for (int i = 0; i < tmpFrags.Count; i++) {
                    fragments.Add(tmpFrags[i].Count);
                }

                tmpFrags = TreeTools.SearchTreeFragments(extTree, null);
                for (int i = 0; i < tmpFrags.Count; i++) {
                    fragments.Add(tmpFrags[i].Count);
                }
            }

            using (var repMap = new GDMXRefReplacer()) {
                extTree.Header.Clear();
                while (extTree.RecordsCount > 0) {
                    GDMRecord rec = extTree.Extract(0);
                    var oldXRef = rec.XRef;
                    var newXRef = mainTree.NewXRef(rec);
                    repMap.AddXRef(rec, oldXRef, newXRef);
                    rec.ResetTree(mainTree);
                    mainTree.AddRecord(rec);
                }

                repMap.ReplaceAll();

                if (logBox != null) {
                    logBox.AppendText(string.Format(LangMan.LS(LSID.MainBaseSize), mainTree.RecordsCount.ToString()) + CRLF);
                }
            }

            if (selfTest) {
                var tmpFrags = TreeTools.SearchTreeFragments(mainTree, null);
                if (fragments.Count != tmpFrags.Count) {
                    ThrowError(logBox, "The number of fragments is not as expected.");
                }
                for (int i = 0; i < tmpFrags.Count; i++) {
                    if (fragments[i] != tmpFrags[i].Count) {
                        ThrowError(logBox, "The number of persons in the fragment is not as expected.");
                    }
                }
            }
        }

        private static void ThrowError(ITextOutput logBox, string message)
        {
            if (logBox != null) {
                logBox.AppendText(message + CRLF);
            } else {
                throw new GKException(message);
            }
        }

        public static void MergeTreeFile(GDMTree mainTree, string fileName, ITextOutput logBox, bool selfTest = false)
        {
            if (mainTree == null)
                throw new ArgumentNullException(nameof(mainTree));

            if (string.IsNullOrEmpty(fileName))
                throw new ArgumentNullException(nameof(fileName));

            using (var extTree = new GDMTree()) {
                var gedcomProvider = new GEDCOMProvider(extTree);
                gedcomProvider.LoadFromFile(fileName);

                MergeTree(mainTree, extTree, logBox, selfTest);
            }
        }

        public static async Task MergeRecord(BaseContext baseContext, GDMRecord targetRec, GDMRecord sourceRec, bool bookmark)
        {
            if (baseContext == null)
                throw new ArgumentNullException(nameof(baseContext));

            if (targetRec == null)
                throw new ArgumentNullException(nameof(targetRec));

            if (sourceRec == null)
                throw new ArgumentNullException(nameof(sourceRec));

            if (targetRec.RecordType == GDMRecordType.rtRepository) {
                var res = await AppHost.StdDialogs.ShowQuestion(LangMan.LS(LSID.RepoRecsMergeWarning));
                if (!res) {
                    return;
                }
            }

            using (var repMap = new GDMXRefReplacer()) {
                repMap.AddXRef(sourceRec, sourceRec.XRef, targetRec.XRef);

                GDMTree tree = baseContext.Tree;
                int num = tree.RecordsCount;
                for (int i = 0; i < num; i++) {
                    tree[i].ReplaceXRefs(repMap);
                }

                sourceRec.MoveTo(targetRec);
                await baseContext.DeleteRecord(sourceRec);

                if (targetRec.RecordType == GDMRecordType.rtIndividual && bookmark) {
                    ((GDMIndividualRecord)targetRec).Bookmark = true;
                }

                baseContext.NotifyRecord(targetRec, RecordAction.raEdit);
                baseContext.RefreshLists(false);
            }
        }

        #endregion

        #region Tree Split

        private static void CheckRelations_AddRel(List<GDMRecord> splitList, GDMRecord rec, bool required = false)
        {
            if (rec != null && (rec.RecordType > GDMRecordType.rtFamily || required) && splitList.IndexOf(rec) < 0) {
                splitList.Add(rec);
            }
        }

        private static void CheckRelations_CheckNotes(GDMTree tree, List<GDMRecord> splitList, IGDMStructWithNotes tag)
        {
            if (tag == null || !tag.HasNotes) return;

            for (int i = 0, num = tag.Notes.Count; i < num; i++) {
                CheckRelations_AddRel(splitList, tree.GetPtrValue<GDMRecord>(tag.Notes[i]));
            }
        }

        private static void CheckRelations_CheckSourceCit(GDMTree tree, List<GDMRecord> splitList, IGDMStructWithSourceCitations tag)
        {
            if (tag == null || !tag.HasSourceCitations) return;

            for (int i = 0, num = tag.SourceCitations.Count; i < num; i++) {
                CheckRelations_AddRel(splitList, tree.GetPtrValue<GDMRecord>(tag.SourceCitations[i]));
            }
        }

        private static void CheckRelations_CheckMediaLink(GDMTree tree, List<GDMRecord> splitList, IGDMStructWithMultimediaLinks tag)
        {
            if (tag == null || !tag.HasMultimediaLinks) return;

            for (int i = 0, num = tag.MultimediaLinks.Count; i < num; i++) {
                CheckRelations_AddRel(splitList, tree.GetPtrValue<GDMRecord>(tag.MultimediaLinks[i]));
            }
        }

        private static void CheckRelations_CheckSWL(GDMTree tree, List<GDMRecord> splitList, IGDMStructWithLists tag)
        {
            if (tag == null) return;

            CheckRelations_CheckNotes(tree, splitList, tag);
            CheckRelations_CheckSourceCit(tree, splitList, tag);
            CheckRelations_CheckMediaLink(tree, splitList, tag);
        }

        private static void CheckRelations_CheckEvent(GDMTree tree, List<GDMRecord> splitList, GDMCustomEvent evt, TreeSplitOptions options)
        {
            if (evt == null) return;

            CheckRelations_CheckSWL(tree, splitList, evt);

            if (options.IncludeLocations && evt.HasPlace) {
                CheckRelations_AddRel(splitList, tree.GetPtrValue<GDMLocationRecord>(evt.Place.Location));
            }
        }

        private static void CheckRelations_CheckRecord(GDMTree tree, List<GDMRecord> splitList, GDMRecord rec)
        {
            if (rec == null) return;

            CheckRelations_CheckSWL(tree, splitList, rec);
        }

        private static void CheckRelations_CheckIndividual(GDMTree tree, List<GDMRecord> splitList, GDMIndividualRecord iRec, TreeSplitOptions options)
        {
            if (iRec == null) return;

            CheckRelations_CheckRecord(tree, splitList, iRec);

            for (int i = 0, num = iRec.ChildToFamilyLinks.Count; i < num; i++) {
                var cfl = iRec.ChildToFamilyLinks[i];
                CheckRelations_CheckNotes(tree, splitList, cfl);
                CheckRelations_AddRel(splitList, tree.GetPtrValue(cfl));
            }

            for (int i = 0, num = iRec.SpouseToFamilyLinks.Count; i < num; i++) {
                var sfl = iRec.SpouseToFamilyLinks[i];
                CheckRelations_CheckNotes(tree, splitList, sfl);
                CheckRelations_AddRel(splitList, tree.GetPtrValue(sfl));
            }

            if (iRec.HasEvents) {
                for (int i = 0, num = iRec.Events.Count; i < num; i++) {
                    CheckRelations_CheckEvent(tree, splitList, iRec.Events[i], options);
                }
            }

            if (iRec.HasAssociations) {
                for (int i = 0, num = iRec.Associations.Count; i < num; i++) {
                    var asso = iRec.Associations[i];
                    CheckRelations_CheckNotes(tree, splitList, asso);
                    CheckRelations_CheckSourceCit(tree, splitList, asso);
                    CheckRelations_AddRel(splitList, tree.GetPtrValue(asso));
                }
            }

            if (options.IncludeGroups && iRec.HasGroups) {
                for (int i = 0, num = iRec.Groups.Count; i < num; i++) {
                    CheckRelations_AddRel(splitList, tree.GetPtrValue<GDMRecord>(iRec.Groups[i]));
                }
            }
        }

        private static void CheckRelations_CheckFamily(GDMTree tree, List<GDMRecord> splitList, GDMFamilyRecord fRec, TreeSplitOptions options)
        {
            if (fRec == null) return;

            CheckRelations_CheckRecord(tree, splitList, fRec);

            CheckRelations_AddRel(splitList, tree.GetPtrValue<GDMRecord>(fRec.Husband));
            CheckRelations_AddRel(splitList, tree.GetPtrValue<GDMRecord>(fRec.Wife));

            for (int i = 0, num = fRec.Children.Count; i < num; i++) {
                CheckRelations_AddRel(splitList, tree.GetPtrValue<GDMRecord>(fRec.Children[i]));
            }

            if (fRec.HasEvents) {
                for (int i = 0, num = fRec.Events.Count; i < num; i++) {
                    CheckRelations_CheckEvent(tree, splitList, fRec.Events[i], options);
                }
            }
        }

        private static void CheckRelations_CheckSource(GDMTree tree, List<GDMRecord> splitList, GDMSourceRecord sRec)
        {
            if (sRec == null) return;

            CheckRelations_CheckRecord(tree, splitList, sRec);

            for (int i = 0, num = sRec.RepositoryCitations.Count; i < num; i++) {
                CheckRelations_AddRel(splitList, tree.GetPtrValue<GDMRecord>(sRec.RepositoryCitations[i]));
            }
        }

        private static void CheckRelations_RequireFamily(GDMTree tree, List<GDMRecord> splitList, GDMFamilyRecord fRec)
        {
            if (fRec == null) return;

            if (splitList.Contains(tree.GetPtrValue<GDMRecord>(fRec.Husband))) {
                CheckRelations_AddRel(splitList, fRec, true);
                return;
            }

            if (splitList.Contains(tree.GetPtrValue<GDMRecord>(fRec.Wife))) {
                CheckRelations_AddRel(splitList, fRec, true);
                return;
            }

            for (int i = 0, num = fRec.Children.Count; i < num; i++) {
                if (splitList.Contains(tree.GetPtrValue<GDMRecord>(fRec.Children[i]))) {
                    CheckRelations_AddRel(splitList, fRec, true);
                    return;
                }
            }
        }

        private static void CheckRelations_CheckResearches(GDMTree tree, List<GDMRecord> splitList)
        {
            // tasks and communications do not depend on research
            int num = tree.RecordsCount;
            for (int i = 0; i < num; i++) {
                var rec = tree[i];

                switch (rec.RecordType) {
                    case GDMRecordType.rtTask: {
                            var taskRec = rec as GDMTaskRecord;
                            if (taskRec == null) continue;

                            var goal = GKUtils.GetTaskGoal(tree, taskRec);
                            if (goal.GoalType != GDMGoalType.gtOther && goal.GoalRec != null && splitList.IndexOf(goal.GoalRec) >= 0) {
                                CheckRelations_AddRel(splitList, taskRec);
                            }
                        }
                        break;

                    case GDMRecordType.rtCommunication: {
                            var commRec = tree[i] as GDMCommunicationRecord;
                            if (commRec == null) continue;

                            GDMRecord corrRec = tree.GetPtrValue<GDMRecord>(commRec.Corresponder);
                            if (corrRec != null && splitList.IndexOf(corrRec) >= 0) {
                                CheckRelations_AddRel(splitList, commRec);
                            }
                        }
                        break;
                }
            }

            // researches – dependent records, meaningless without their constituent parts
            for (int i = 0; i < num; i++) {
                var resRec = tree[i] as GDMResearchRecord;
                if (resRec == null) continue;

                bool hasTask = false;
                for (int j = 0, num2 = resRec.Tasks.Count; j < num2; j++) {
                    GDMRecord taskRec = tree.GetPtrValue<GDMRecord>(resRec.Tasks[j]);
                    if (taskRec != null && splitList.IndexOf(taskRec) >= 0) {
                        hasTask = true;
                        break;
                    }
                }

                bool hasComm = false;
                for (int j = 0, num2 = resRec.Communications.Count; j < num2; j++) {
                    GDMRecord commRec = tree.GetPtrValue<GDMRecord>(resRec.Communications[j]);
                    if (commRec != null && splitList.IndexOf(commRec) >= 0) {
                        hasComm = true;
                        break;
                    }
                }

                if (hasTask || hasComm) {
                    CheckRelations_AddRel(splitList, resRec);
                }
            }
        }

        private static void CheckRelations_CheckLocation(GDMTree tree, List<GDMRecord> splitList, GDMLocationRecord locRec)
        {
            if (locRec == null) return;

            CheckRelations_CheckRecord(tree, splitList, locRec);

            // hierarchy of subordination?
        }

        public static void CheckRelations(GDMTree tree, List<GDMRecord> splitList, TreeSplitOptions options = null)
        {
            if (splitList == null)
                throw new ArgumentNullException(nameof(splitList));

            if (options == null) {
                options = new TreeSplitOptions();
            }

            // check relations betweeen individuals from list
            // put in the relationship queue only the families between the persons of the primary queue
            int num = splitList.Count;
            for (int k = 0; k < num; k++) {
                var iRec = splitList[k] as GDMIndividualRecord;
                if (iRec == null) continue;

                for (int i = 0; i < iRec.ChildToFamilyLinks.Count; i++) {
                    var cfl = iRec.ChildToFamilyLinks[i];
                    CheckRelations_RequireFamily(tree, splitList, tree.GetPtrValue(cfl));
                }

                for (int i = 0; i < iRec.SpouseToFamilyLinks.Count; i++) {
                    var sfl = iRec.SpouseToFamilyLinks[i];
                    CheckRelations_RequireFamily(tree, splitList, tree.GetPtrValue(sfl));
                }
            }

            // collect auxiliary records, linked to the selected persons and their families
            if (options.IncludeResearches) {
                CheckRelations_CheckResearches(tree, splitList);
            }

            // check all other relations
            int m = 0;
            while (m < splitList.Count) {
                GDMRecord rec = splitList[m];

                switch (rec.RecordType) {
                    case GDMRecordType.rtIndividual:
                        CheckRelations_CheckIndividual(tree, splitList, rec as GDMIndividualRecord, options);
                        break;

                    case GDMRecordType.rtFamily:
                        CheckRelations_CheckFamily(tree, splitList, rec as GDMFamilyRecord, options);
                        break;

                    case GDMRecordType.rtNote:
                        CheckRelations_CheckRecord(tree, splitList, rec);
                        break;

                    case GDMRecordType.rtMultimedia:
                        CheckRelations_CheckRecord(tree, splitList, rec);
                        break;

                    case GDMRecordType.rtSource:
                        CheckRelations_CheckSource(tree, splitList, rec as GDMSourceRecord);
                        break;

                    case GDMRecordType.rtRepository:
                        CheckRelations_CheckRecord(tree, splitList, rec);
                        break;

                    case GDMRecordType.rtGroup:
                    case GDMRecordType.rtResearch:
                    case GDMRecordType.rtTask:
                    case GDMRecordType.rtCommunication:
                        CheckRelations_CheckRecord(tree, splitList, rec);
                        break;

                    case GDMRecordType.rtLocation:
                        CheckRelations_CheckLocation(tree, splitList, rec as GDMLocationRecord);
                        break;

                    case GDMRecordType.rtSubmitter:
                        CheckRelations_CheckRecord(tree, splitList, rec);
                        break;
                }

                m += 1;
            }
        }

        #endregion

        #region Tree Compare

        public class IndividualRecordComparer : IComparer<ULIndividual>
        {
            public int Compare(ULIndividual x, ULIndividual y)
            {
                return string.Compare(x.Family, y.Family, false);
            }
        }

        public class ULIndividual
        {
            public string Family;
            public GDMIndividualRecord IRec;
        }

        public static List<ULIndividual> GetUnlinkedNamesakes(IBaseWindow baseWin, IProgressController progress)
        {
            if (baseWin == null)
                throw new ArgumentNullException(nameof(baseWin));

            GDMTree tree = baseWin.Context.Tree;

            List<ULIndividual> result = new List<ULIndividual>();

            Dictionary<string, List<GDMIndividualRecord>> families = new Dictionary<string, List<GDMIndividualRecord>>();

            progress.Begin(LangMan.LS(LSID.Stage) + "1", tree.RecordsCount, true);

            // make a table of surnames and persons, related to these surnames
            int num = tree.RecordsCount;
            for (int i = 0; i < num; i++) {
                GDMRecord rec = tree[i];

                if (rec.RecordType == GDMRecordType.rtIndividual) {
                    GDMIndividualRecord iRec = (GDMIndividualRecord)rec;

                    string[] fams = baseWin.Context.GetIndividualSurnames(iRec);

                    for (int k = 0; k < fams.Length; k++) {
                        string f = fams[k];
                        if (f.Length > 1) {
                            List<GDMIndividualRecord> ps;
                            if (!families.TryGetValue(f, out ps)) {
                                ps = new List<GDMIndividualRecord>();
                                families.Add(f, ps);
                            }
                            ps.Add(iRec);
                        }
                    }
                }

                if (progress.IsCanceled) break;
                progress.Increment();
            }

            progress.Begin(LangMan.LS(LSID.Stage) + "2", families.Count, true);

            // find all persons of one surname, not related by ties of kinship
            foreach (KeyValuePair<string, List<GDMIndividualRecord>> entry in families) {
                string fam = entry.Key;
                List<GDMIndividualRecord> ps = entry.Value;

                int i = 0;
                while (i < ps.Count) {
                    GDMIndividualRecord iRec = ps[i];

                    List<GDMRecord> lst = new List<GDMRecord>();
                    WalkTree(tree, iRec, TreeWalkMode.twmAll, lst);

                    int num3 = lst.Count;
                    for (int k = 0; k < num3; k++) {
                        GDMIndividualRecord item = lst[k] as GDMIndividualRecord;

                        int idx = ps.IndexOf(item);
                        if (item != iRec && idx >= 0 && idx > i) ps.RemoveAt(idx);
                    }

                    i++;
                }

                int num2 = ps.Count;
                for (i = 0; i < num2; i++) {
                    ULIndividual indiv = new ULIndividual();
                    indiv.Family = fam;
                    indiv.IRec = ps[i];
                    result.Add(indiv);
                }

                if (progress.IsCanceled) break;
                progress.Increment();
            }

            result.Sort(new IndividualRecordComparer());

            progress.End();

            return result;
        }

        public delegate void DuplicateFoundFunc(GDMIndividualRecord indivA, GDMIndividualRecord indivB);

        public static void FindDuplicates(GDMTree treeA, GDMTree treeB, float matchThreshold,
                                          DuplicateFoundFunc foundFunc, IProgressController pc)
        {
            if (treeA == null)
                throw new ArgumentNullException(nameof(treeA));

            if (treeB == null)
                throw new ArgumentNullException(nameof(treeB));

            if (foundFunc == null)
                throw new ArgumentNullException(nameof(foundFunc));

            if (pc == null)
                throw new ArgumentNullException(nameof(pc));

            MatchParams mParams;
            //mParams.IndistinctMatching = true;
            mParams.IndistinctThreshold = 90.0f / 100.0f;
            mParams.DatesCheck = true;
            mParams.YearsInaccuracy = 3;
            mParams.CheckEventPlaces = false;

            pc.Begin(LangMan.LS(LSID.DuplicatesSearch), treeA.RecordsCount, true);
            try {
                for (int i = 0; i < treeA.RecordsCount; i++) {
                    GDMRecord recA = treeA[i];
                    if (recA.RecordType == GDMRecordType.rtIndividual) {
                        for (int k = 0; k < treeB.RecordsCount; k++) {
                            GDMRecord recB = treeB[k];
                            if (recB.RecordType == GDMRecordType.rtIndividual) {
                                GDMIndividualRecord indivA = (GDMIndividualRecord)recA;
                                GDMIndividualRecord indivB = (GDMIndividualRecord)recB;

                                if (indivA != indivB && indivA.IsMatch(indivB, mParams) >= matchThreshold) {
                                    foundFunc(indivA, indivB);
                                }
                            }
                        }
                    }

                    if (pc.IsCanceled) break;
                    pc.Increment();
                }
            } finally {
                pc.End();
            }
        }

        public static void CompareTree(BaseContext context, string fileName, ITextBox logBox)
        {
            if (context == null)
                throw new ArgumentNullException(nameof(context));

            if (logBox == null)
                throw new ArgumentNullException(nameof(logBox));

            using (var tempTree = new GDMTree()) {
                var gedcomProvider = new GEDCOMProvider(tempTree);
                gedcomProvider.LoadFromFile(fileName);

                CompareTree(context, tempTree, logBox);
            }
        }

        public static void CompareTree(BaseContext context, GDMTree tempTree, ITextBox logBox)
        {
            if (context == null)
                throw new ArgumentNullException(nameof(context));

            if (tempTree == null)
                throw new ArgumentNullException(nameof(tempTree));

            if (logBox == null)
                throw new ArgumentNullException(nameof(logBox));

            GDMTree mainTree = context.Tree;

            StringList fams = new StringList();
            StringList names = new StringList();

            try {
                logBox.AppendText(LangMan.LS(LSID.SearchMatches) + CRLF);

                int mainCount = mainTree.RecordsCount;
                for (int i = 0; i < mainCount; i++) {
                    GDMIndividualRecord iRec = mainTree[i] as GDMIndividualRecord;
                    if (iRec != null) {
                        int idx = names.AddObject(GKUtils.GetNameString(iRec, true, false), new List<GDMIndividualRecord>());
                        ((IList<GDMIndividualRecord>)names.GetObject(idx)).Add(iRec);

                        var parts = GKUtils.GetNameParts(mainTree, iRec);
                        fams.AddObject(context.Culture.NormalizeSurname(parts.Surname, iRec.Sex == GDMSex.svFemale), null);
                    }
                }

                int tempCount = tempTree.RecordsCount;
                for (int i = 0; i < tempCount; i++) {
                    GDMIndividualRecord iRec = tempTree[i] as GDMIndividualRecord;
                    if (iRec != null) {
                        string tm = GKUtils.GetNameString(iRec, true, false);
                        int idx = names.IndexOf(tm);
                        if (idx >= 0) {
                            ((IList<GDMIndividualRecord>)names.GetObject(idx)).Add(iRec);
                        }

                        var parts = GKUtils.GetNameParts(tempTree, iRec);
                        tm = context.Culture.NormalizeSurname(parts.Surname, iRec.Sex == GDMSex.svFemale);
                        idx = fams.IndexOf(tm);
                        if (idx >= 0) {
                            fams.SetObject(idx, 1);
                        }
                    }
                }

                for (int i = fams.Count - 1; i >= 0; i--) {
                    if (fams.GetObject(i) == null || fams[i] == "?")
                        fams.Delete(i);
                }

                for (int i = names.Count - 1; i >= 0; i--) {
                    var lst = (IList<GDMIndividualRecord>)names.GetObject(i);

                    if (lst.Count == 1) {
                        names.Delete(i);
                    }
                }

                int famsCount = fams.Count;
                if (famsCount != 0) {
                    logBox.AppendText(LangMan.LS(LSID.SimilarSurnames) + CRLF);
                    for (int i = 0; i < famsCount; i++) {
                        logBox.AppendText("    " + fams[i] + CRLF);
                    }
                }

                int namesCount = names.Count;
                if (namesCount != 0) {
                    logBox.AppendText(LangMan.LS(LSID.SimilarNames) + CRLF);
                    for (int i = 0; i < namesCount; i++) {
                        logBox.AppendText("    " + names[i] + CRLF);
                        var lst = (IList<GDMIndividualRecord>)names.GetObject(i);

                        int num5 = lst.Count;
                        for (int j = 0; j < num5; j++) {
                            GDMIndividualRecord iRec = lst[j];
                            logBox.AppendText("      * " + GKUtils.GetNameString(iRec, true, false) + " " + GKUtils.GetLifeStr(iRec) + CRLF);
                        }
                    }
                }

                if (famsCount == 0 && namesCount == 0) {
                    logBox.AppendText(LangMan.LS(LSID.MatchesNotFound) + CRLF);
                }
            } finally {
                int namesCount = names.Count;
                for (int i = 0; i < namesCount; i++) {
                    IDisposable inst = names.GetObject(i) as IDisposable;
                    if (inst != null) inst.Dispose();
                }
                names.Dispose();

                fams.Dispose();
            }
        }

        #endregion

        #region Places Management

        private static string fMask;
        private static Regex fRegexMask;

        private static bool IsMatchesMask(string str, string mask)
        {
            if (string.IsNullOrEmpty(mask) || mask == "*") {
                return true;
            }

            if (fMask != mask) {
                fMask = mask;
                fRegexMask = new Regex(GKUtils.PrepareMask(fMask), GKUtils.RegexOpts);
            }

            return fRegexMask.IsMatch(str, 0);
        }

        public static void SearchPlaces_Clear(StringList placesList)
        {
            if (placesList == null)
                throw new ArgumentNullException(nameof(placesList));

            placesList.Clear();
        }

        private static void SearchPlaces_CheckEventPlace(GDMTree tree, StringList placesList, GDMCustomEvent evt, string filter, bool checkLocation)
        {
            if (!evt.HasPlace) return;
            string placeStr = evt.Place.StringValue;
            if (string.IsNullOrEmpty(placeStr)) return;

            if (!IsMatchesMask(placeStr, filter)) return;

            if (checkLocation) {
                var locRec = tree.GetPtrValue<GDMLocationRecord>(evt.Place.Location);
                if (locRec != null) {
                    if (locRec.Names.Count > 1 || locRec.TopLevels.Count > 0) {
                        placeStr = "[**] " + placeStr;
                    } else {
                        placeStr = "[*] " + placeStr;
                    }
                }
            }

            int idx = placesList.IndexOf(placeStr);

            PlaceObj placeObj;
            if (idx >= 0) {
                placeObj = (PlaceObj)placesList.GetObject(idx);
            } else {
                placeObj = new PlaceObj(placeStr);
                placesList.AddObject(placeStr, placeObj);
            }
            placeObj.Facts.Add(evt);
        }

        public static void SearchPlaces(GDMTree tree, StringList placesList, IProgressController pc, string filter = "*", bool checkLocation = true)
        {
            if (tree == null)
                throw new ArgumentNullException(nameof(tree));

            if (placesList == null)
                throw new ArgumentNullException(nameof(placesList));

            if (pc == null)
                throw new ArgumentNullException(nameof(pc));

            SearchPlaces_Clear(placesList);

            try {
                int recsCount = tree.RecordsCount;
                pc.Begin(LangMan.LS(LSID.PlacesPrepare), recsCount);

                for (int i = 0; i < recsCount; i++) {
                    pc.Increment();

                    var evsRec = tree[i] as GDMRecordWithEvents;
                    if (evsRec != null && evsRec.HasEvents) {
                        int num2 = evsRec.Events.Count;
                        for (int j = 0; j < num2; j++) {
                            GDMCustomEvent evt = evsRec.Events[j];

                            SearchPlaces_CheckEventPlace(tree, placesList, evt, filter, checkLocation);
                        }
                    }
                }
            } finally {
                pc.End();
            }
        }

        #endregion

        #region Tree fragments

        public static List<List<GDMRecord>> SearchTreeFragments(GDMTree tree, IProgressController progress)
        {
            var result = new List<List<GDMRecord>>();

            if (progress != null) {
                progress.Begin(LangMan.LS(LSID.CheckFamiliesConnection), tree.RecordsCount);
            }

            var prepared = new List<GDMRecord>();
            try {
                int num = tree.RecordsCount;
                for (int i = 0; i < num; i++) {
                    GDMIndividualRecord iRec = tree[i] as GDMIndividualRecord;
                    if (iRec != null) {
                        if (prepared.IndexOf(iRec) < 0) {
                            var groupRecords = new List<GDMRecord>();
                            WalkTree(tree, iRec, TreeWalkMode.twmAll, groupRecords);
                            result.Add(groupRecords);
                            prepared.AddRange(groupRecords);
                        }
                    }

                    if (progress != null) {
                        progress.Increment();
                    }
                }
            } finally {
                prepared.Clear();

                if (progress != null) {
                    progress.End();
                }
            }

            return result;
        }

        #endregion
    }
}
