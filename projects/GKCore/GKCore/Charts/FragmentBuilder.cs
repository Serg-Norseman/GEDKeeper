/*
 *  GEDKeeper, the personal genealogical database editor.
 *  Copyright (C) 2009-2026 by Sergey V. Zhdanovskih.
 *
 *  Licensed under the GNU General Public License (GPL) v3.
 *  See LICENSE file in the project root for full license information.
 */

/*
 * Collection of the off-center fragment candidates for the composed tree
 * mode. The bridges are the persons of the central model marked with the
 * invisible-continuation flags: the external kin (spouses of the descendants,
 * pfOutsideKin) and the clan branches behind the walk limits (pfHasInvAnc /
 * pfHasInvDesc). The candidates are grouped by the blood components of the
 * bridges (TreeTools.WalkTree, twmBlood: the spouse links are not walked, so
 * unrelated external clans keep their own fragments); the anchor of a group
 * is its common blood link (TreeTools.FindCommonLink). Only blood relations
 * drive the links; spouses enter the fragment content without taking part in
 * the link determination.
 */

using System;
using System.Collections.Generic;
using GDModel;
using GKCore.Tools;

namespace GKCore.Charts
{
    /// <summary>
    ///   A candidate of an off-center fragment: the anchor person (the future
    ///   root of the fragment view with the suggested view kind), the bridge
    ///   persons of the central model that led to this component, and the
    ///   fragment content - the database component minus the persons already
    ///   shown by the central model.
    /// </summary>
    public sealed class FragmentCandidate
    {
        public GDMIndividualRecord AnchorRec;
        public CommonLinkKind LinkKind;
        public TreeChartKind ChartKind;
        public readonly List<GDMIndividualRecord> Bridges;
        public readonly List<GDMIndividualRecord> Persons;

        public FragmentCandidate(List<GDMIndividualRecord> bridges, List<GDMIndividualRecord> persons)
        {
            Bridges = bridges;
            Persons = persons;
        }
    }

    /// <summary>
    ///   Builder of the off-center fragment candidates for the composed tree
    ///   mode; works directly on the GDM objects, isolated from the diagram.
    /// </summary>
    public static class FragmentBuilder
    {
        /// <summary>
        ///   A component remaining with fewer new persons than this does not
        ///   become a fragment (returning marriages into the shown clan and
        ///   other self-loops are filtered out this way).
        /// </summary>
        public const int MinFragmentSize = 2;

        private sealed class BridgeInfo
        {
            public GDMIndividualRecord Rec;
            public bool OutsideKin;
        }

        private sealed class ComponentCollector
        {
            // the walk order is the deterministic order of the fragment content
            public readonly List<GDMIndividualRecord> Order = new List<GDMIndividualRecord>();
            public readonly HashSet<GDMIndividualRecord> Seen = new HashSet<GDMIndividualRecord>();

            public bool WalkProc(GDMIndividualRecord iRec, GDMIndividualRecord prevRec,
                                 Kinships.KinshipType kinshipType, int generation, TreeWalkMode mode, ComponentCollector extData)
            {
                if (Seen.Add(iRec)) {
                    Order.Add(iRec);
                    return true;
                }
                return false;
            }
        }

        public static List<FragmentCandidate> CollectFragments(TreeChartModel model)
        {
            var result = new List<FragmentCandidate>();

            if (model == null || model.Base == null || model.Base.Context == null) return result;

            GDMTree tree = model.Base.Context.Tree;

            List<BridgeInfo> bridges = CollectBridges(model);
            if (bridges.Count == 0) return result;

            // the records shown by the central model: the fragment content
            // must not duplicate them
            var shown = new HashSet<GDMIndividualRecord>();
            int num = model.Persons.Count;
            for (int i = 0; i < num; i++) {
                TreeChartPerson person = model.Persons[i];
                if (person.Rec != null) shown.Add(person.Rec);
            }

            var handled = new HashSet<GDMIndividualRecord>();

            for (int i = 0; i < bridges.Count; i++) {
                BridgeInfo bridge = bridges[i];
                if (handled.Contains(bridge.Rec)) continue;

                // the whole blood component of the bridge, one linear walk;
                // the spouse links are not walked, so unrelated external
                // clans do not glue into one component and their bridges
                // stay separate
                var collector = new ComponentCollector();
                TreeTools.WalkTree<ComponentCollector>(tree, bridge.Rec, TreeWalkMode.twmBlood, collector.WalkProc, collector);

                // all not yet handled bridges of the same component form
                // a single candidate
                var groupBridges = new List<BridgeInfo>();
                var groupRecs = new List<GDMIndividualRecord>();
                for (int j = i; j < bridges.Count; j++) {
                    BridgeInfo other = bridges[j];
                    if (!handled.Contains(other.Rec) && collector.Seen.Contains(other.Rec)) {
                        groupBridges.Add(other);
                        groupRecs.Add(other.Rec);
                        handled.Add(other.Rec);
                    }
                }

                // the fragment content: the component minus the shown persons
                var persons = new List<GDMIndividualRecord>();
                int compNum = collector.Order.Count;
                for (int j = 0; j < compNum; j++) {
                    GDMIndividualRecord iRec = collector.Order[j];
                    if (!shown.Contains(iRec)) {
                        persons.Add(iRec);
                    }
                }

                if (persons.Count < MinFragmentSize) continue;

                CommonLinkKind linkKind;
                GDMIndividualRecord anchor = TreeTools.FindCommonLink(tree, groupRecs, out linkKind);

                bool allOutside = true;
                for (int j = 0; j < groupBridges.Count; j++) {
                    allOutside &= groupBridges[j].OutsideKin;
                }

                TreeChartKind chartKind;
                if (allOutside && groupRecs.Count == 1) {
                    // the external kin: the bridge itself is the door to the
                    // foreign clan; the clan is looked at upwards
                    anchor = groupRecs[0];
                    linkKind = CommonLinkKind.Single;
                    chartKind = TreeChartKind.ckAncestors;
                } else if (allOutside && anchor != null && linkKind == CommonLinkKind.CommonAncestor) {
                    // blood-related external spouses: the clan is looked at
                    // downwards from their common ancestor
                    chartKind = TreeChartKind.ckDescendants;
                } else if (anchor == null || shown.Contains(anchor)) {
                    // the clan continuation: the anchor must lie beyond the
                    // shown frontier; a join point inside the shown clan (the
                    // walked parents of the root joined at their common child)
                    // and a missing link are replaced by the clan patriarch of
                    // the component
                    anchor = TreeTools.FindComponentPatriarch(tree, persons);
                    linkKind = CommonLinkKind.Single;

                    if (anchor == null) continue;

                    chartKind = TreeChartKind.ckDescendants; // the patriarch fragment looks down the clan
                } else {
                    chartKind = (linkKind == CommonLinkKind.CommonDescendant) ? TreeChartKind.ckAncestors : TreeChartKind.ckDescendants;
                }

                var cand = new FragmentCandidate(groupRecs, persons);
                cand.AnchorRec = anchor;
                cand.LinkKind = linkKind;
                cand.ChartKind = chartKind;
                result.Add(cand);
            }

            return result;
        }

        private static List<BridgeInfo> CollectBridges(TreeChartModel model)
        {
            var result = new List<BridgeInfo>();
            var added = new HashSet<GDMIndividualRecord>();

            int num = model.Persons.Count;
            for (int i = 0; i < num; i++) {
                TreeChartPerson person = model.Persons[i];
                GDMIndividualRecord rec = person.Rec;
                if (rec == null || added.Contains(rec)) continue;

                bool outsideKin = person.HasFlag(PersonFlag.pfOutsideKin);
                bool hasInv = person.HasFlag(PersonFlag.pfHasInvAnc) || person.HasFlag(PersonFlag.pfHasInvDesc);

                bool bridge;
                if (outsideKin) {
                    // the external kin: the bridge exists only when something
                    // exists behind the person - own parents or other families
                    bridge = (rec.ChildToFamilyLinks.Count > 0 || rec.SpouseToFamilyLinks.Count > 1);
                } else {
                    bridge = hasInv;
                }

                if (bridge) {
                    var info = new BridgeInfo();
                    info.Rec = rec;
                    info.OutsideKin = outsideKin;
                    result.Add(info);
                    added.Add(rec);
                }
            }

            return result;
        }
    }
}
