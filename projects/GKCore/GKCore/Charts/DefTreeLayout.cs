/*
 *  GEDKeeper, the personal genealogical database editor.
 *  Copyright (C) 2009-2026 by Sergey V. Zhdanovskih.
 *
 *  Licensed under the GNU General Public License (GPL) v3.
 *  See LICENSE file in the project root for full license information.
 */

//#define DESK_METHOD

using System;
using GDModel;

namespace GKCore.Charts
{
    public class DefTreeLayout : ITreeLayout
    {
        private const int EDGES_SIZE = 255; // -127..+127, 0..254, 255, 1 unused

#if !DESK_METHOD
        private int[] fEdges;
#else
        private TreeChartDesk fDesk;
#endif
        private TreeChartModel fModel;


        private int fBranchDistance; // distance between spouses in descendants
        private bool fExtendedTree;
        private bool fInvertedTree;
        private int fLevelDistance; // distance between generations
        private int fMargins;
        private bool fMinimizingWidth;
        private TreeChartPerson fRoot;
        private int fSpouseDistance; // distance between spouses in ancestors
        private bool fStaggeredLayout;


        public DefTreeLayout()
        {
#if !DESK_METHOD
            fEdges = new int[EDGES_SIZE];
#else
            fDesk = new TreeChartDesk();
#endif
        }

        public void SetModel(ChartModel model)
        {
            fModel = (TreeChartModel)model;
        }

        public void RecalcChart()
        {
            //ClearEdges();

            fRoot = fModel.Root;
            fMargins = fModel.Margins;
            fBranchDistance = fModel.BranchDistance;
            fExtendedTree = fModel.IsExtendedTree();
            fInvertedTree = fModel.Options.InvertedTree;
            fLevelDistance = fModel.LevelDistance;
            fMinimizingWidth = fModel.Options.MinimizingWidth;
            fStaggeredLayout = fModel.Options.DescStaggeredLayout;
            fSpouseDistance = fModel.SpouseDistance;

            switch (fModel.Kind) {
                case TreeChartKind.ckAncestors:
                    RecalcAncestorsChart();
                    break;

                case TreeChartKind.ckDescendants:
                    RecalcDescendantsChart(true);
                    break;

                case TreeChartKind.ckBoth:
                    RecalcAncestorsChart();
                    RecalcDescendantsChart(false);
                    break;
            }
        }

        #region Common

#if !DESK_METHOD
        private void ClearEdges()
        {
            Array.Clear(fEdges, 0, EDGES_SIZE);
        }
#endif

        private void SetEdge(int generation, int value)
        {
#if !DESK_METHOD
            if (generation < -127 || generation > 127)
                throw new ArgumentOutOfRangeException(nameof(generation));

            int index = generation + 127;
            fEdges[index] = value;
#endif
        }

        private void SetEdge(TreeChartPerson person)
        {
            SetEdge(person.Generation, person.Rect.Right);
        }

        /// <summary>
        /// If the option to minimize the diagram width is not selected,
        /// the function takes the right edge from the previous branch of the given generation,
        /// otherwise it searches for the rightmost edge from the current generation and all subsequent ones.
        /// </summary>
        private int GetEdge(TreeChartPerson person, bool ancestors)
        {
#if !DESK_METHOD
            int generation = person.Generation;

            if (generation < -127 || generation > 127)
                throw new ArgumentOutOfRangeException(nameof(generation));

            int index = generation + 127;
            int result = fEdges[index];

            if (result > 0 && !fMinimizingWidth) {
                if (ancestors) {
                    for (int i = index - 1; i >= 0; i--) {
                        int edge = fEdges[i];
                        if (edge == 0) break;
                        result = Math.Max(result, edge);
                    }
                } else {
                    for (int i = index + 1; i < EDGES_SIZE; i++) {
                        int edge = fEdges[i];
                        if (edge == 0) break;
                        result = Math.Max(result, edge);
                    }
                }
            }

            return result;
#else
            var left = fDesk.GetBefore(person);

            if (left == null) {
                return 0;
            } else {
                return left.Rect.Right;
            }
#endif
        }

        private int GetCurrentBranchLeftBound(TreeChartPerson person, bool ancestors)
        {
            int branchDist = (ancestors) ? fBranchDistance : GetBranchDistance(person);
            int edge = GetEdge(person, ancestors);
            int offset = (edge > 0) ? branchDist : fMargins;
            int bound = edge + offset;
            return bound;
        }

        private int GetBranchDistance(TreeChartPerson person)
        {
            int mdWidth = person.MarriageDateWidth;
            return (mdWidth == 0) ? fBranchDistance : Math.Max(fBranchDistance, mdWidth + fModel.NodePadding * 2);
        }

        /// <summary>
        /// The function returns the Y-coordinate of the next generation,
        /// depending on the type of movement (ancestors, descendants) and the chart inversion option.
        /// </summary>
        private int NextGenY(TreeChartPerson person, bool ancestors)
        {
            int sign = (ancestors) ? -1 : +1;
            int sign2 = (!fInvertedTree) ? +1 : -1;
            int offset = (fLevelDistance + person.Height) * sign * sign2;
            return person.PtY + offset;
        }

        #endregion

        #region Ancestors

        /// <summary>
        /// A recursive shift of previously passed generations of descendants is needed in this case:
        /// if the previously passed generation did not intersect on the left, and on the current generation
        /// the left branch hangs over the previous ones, only the current generation will be broken to the right,
        /// and the underlying ones will remain under the overhanging left branch.
        /// </summary>
        private void ShiftAnc(TreeChartPerson person, int offset)
        {
            TreeChartPerson pp = person;
            while (pp != null && pp.Generation <= 0) {
                pp.PtX += offset;
                SetEdge(pp);
                pp = (pp.GetChildsCount() < 1) ? null : pp.GetChild(0);
            }
        }

        private void RecalcAnc(TreeChartPerson person, int ptX, int ptY)
        {
            if (person == null) return;

            person.SetPt(ptX, ptY);
            int bound = GetCurrentBranchLeftBound(person, true);
            if (person.Rect.Left < bound) {
                ShiftAnc(person, bound - person.Rect.Left);
            }
            SetEdge(person);

            person.IsVisible = true;
            if (person.IsCollapsed) {
                return;
            }

            int nextY = NextGenY(person, true);
            if (person.Father != null && person.Mother != null) {
                RecalcAnc(person.Father, person.PtX - (fSpouseDistance + person.Father.Width / 2), nextY);
                RecalcAnc(person.Mother, person.PtX + (fSpouseDistance + person.Mother.Width / 2), nextY);

                // alignment of child coordinates between parents
                person.PtX = (person.Father.PtX + person.Mother.PtX) / 2;
                SetEdge(person);
            } else {
                TreeChartPerson parent = null;
                if (person.Father != null) {
                    parent = person.Father;
                } else if (person.Mother != null) {
                    parent = person.Mother;
                }

                if (parent != null) {
                    RecalcAnc(parent, person.PtX, nextY);
                }
            }
        }

        private void RecalcAncestorsChart()
        {
#if !DESK_METHOD
            ClearEdges();
#endif

            if (fExtendedTree) {
                // the man's spouses align to his right
                if (fRoot.Sex == GDMSex.svMale) {
                    RecalcAnc(fRoot, fMargins, fMargins);
                }

                int spousesCount = fRoot.GetSpousesCount();
                for (int i = 0; i < spousesCount; i++) {
                    TreeChartPerson sp = fRoot.GetSpouse(i);
                    RecalcAnc(sp, fMargins, fMargins);
                }

                // the woman's spouses align to her left
                if (fRoot.Sex != GDMSex.svMale) {
                    RecalcAnc(fRoot, fMargins, fMargins);
                }
            } else {
                RecalcAnc(fRoot, fMargins, fMargins);
            }
        }

        #endregion

        #region Descendants

        /// <summary>
        /// Shift spouse and central person (if female) if needed to shift their descendants.
        /// </summary>
        /// <param name="person"></param>
        /// <param name="offset"></param>
        /// <returns>
        ///     if true, then the shift of the previous iteration can be performed
        /// </returns>
        private bool ShiftSpousesFrom(TreeChartPerson person, int offset)
        {
            // can not move the ancestors of the spouses to the left,
            // because there may be ancestors of the central person or another spouse;
            // it is impossible to find out exactly where the other branch is on the left,
            // because at this stage, we do not know which branch is being processed
            if (offset < 0)
                return false;

            TreeChartPerson basePerson, lastPers = null;
            int startIndex;

            if (person.BaseSpouse == null) {
                // root
                basePerson = person;
                startIndex = (person.Sex == GDMSex.svMale) ? 0 : basePerson.GetSpousesCount();
            } else {
                // root spouse
                basePerson = person.BaseSpouse;
                startIndex = basePerson.IndexOfSpouse(person);

                // only a woman can be on the right as a central person,
                // so if we move her spouse, we need to move her
                if (person.Sex == GDMSex.svMale) {
                    lastPers = basePerson;
                }

                // if the base spouse of the current person is a man
                // and there is only one marriage, we also shift his
                if (person.BaseSpouse.Sex == GDMSex.svMale && person.BaseSpouse.GetSpousesCount() == 1) {
                    lastPers = basePerson;
                }
            }

            for (int i = startIndex; i < basePerson.GetSpousesCount(); i++) {
                var sp = basePerson.GetSpouse(i);
                if (!ShiftPerson(sp, offset, false)) return false;
            }

            if (lastPers != null) {
                if (!ShiftPerson(lastPers, offset, false)) return false;
            }

            return true;
        }

        /// <summary>
        /// Recursive shift of all higher ancestors (straight line).
        /// </summary>
        /// <param name="person"></param>
        /// <param name="offset"></param>
        /// <param name="ext">
        ///     If true - use additional checks.
        /// </param>
        /// <param name="verify">
        ///     If true - check for violation of the boundary of the left branch,
        ///     taking into account the distance between the branches and the offset.
        /// </param>
        /// <returns>
        ///     If the result is false, then abort the process
        ///     (without shifting the current node and all previously passed).
        /// </returns>
        private bool ShiftPerson(TreeChartPerson person, int offset, bool ext, bool verify = false)
        {
            if (person == null || offset == 0) return true;

            int branchDist = GetBranchDistance(person);

            // fix #189
            if (verify && (person.Rect.Left + offset < GetEdge(person, true) + branchDist)) {
                return false;
            }

            if (ext && fExtendedTree && person.HasFlag(PersonFlag.pfRootSpouse)) {
                return ShiftSpousesFrom(person, offset);
            } else if (ext && person.BaseSpouse != null && (person.BaseSpouse.Sex == GDMSex.svFemale || person.BaseSpouse.GetSpousesCount() == 1)) {
                if (!ShiftPerson(person.BaseSpouse, offset, true, verify))
                    return false;
            } else {
                if (person.Generation <= 0) {
                    // shifts the parents of the central person
                    // following its shifts due to the growth of branches of descendants

                    if (!ShiftPerson(person.Father, offset, false, verify))
                        return false;

                    if (!ShiftPerson(person.Mother, offset, false, verify))
                        return false;
                } else {
                    // following the shifts of a person due to the growth of branches of descendants,
                    // shifts that of her parents, along which the branch came

                    TreeChartPerson parent = null;
                    if (person.HasFlag(PersonFlag.pfDescByFather)) {
                        parent = person.Father;
                    } else if (person.HasFlag(PersonFlag.pfDescByMother)) {
                        parent = person.Mother;
                    }
                    if (!ShiftPerson(parent, offset, true, verify))
                        return false;
                }
            }

            person.PtX += offset;
            return true;
        }

        /// <summary>
        /// Children are always attached to the spouse of the person through whom the bypass/calculation came.
        /// </summary>
        private void RecalcDescChilds(TreeChartPerson person)
        {
            if (person.IsCollapsed) return;

            int childrenCount = person.GetChildsCount();
            if (childrenCount == 0) return;

            int centX = 0;

            // If the entry person has one spouse, the children's lines come from the midpoint between the spouses (alignPair case).
            // If the entry person has several spouses, the children's lines come from the corresponding spouse.
            bool alignPair = person.BaseSpouse != null && person.BaseSpouse.GetSpousesCount() == 1;
            if (alignPair) {
                switch (person.Sex) {
                    case GDMSex.svMale:
                        centX = (person.Rect.Right + person.BaseSpouse.Rect.Left) / 2;
                        break;

                    case GDMSex.svFemale:
                        centX = (person.BaseSpouse.Rect.Right + person.Rect.Left) / 2;
                        break;
                }
            } else {
                centX = person.PtX;
            }

            int curY = NextGenY(person, false);

            if (fStaggeredLayout && childrenCount >= 3) {
                RecalcDescChildsStaggered(person, childrenCount, centX, curY);
                return;
            }

            // the total width of the area that includes all children
            int childrenWidth = (childrenCount - 1) * fBranchDistance;
            for (int i = 0; i < childrenCount; i++) {
                childrenWidth += person.GetChild(i).Width;
            }

            int curX = centX - childrenWidth / 2;

            for (int i = 0; i < childrenCount; i++) {
                TreeChartPerson child = person.GetChild(i);
                RecalcDesc(child, curX + child.Width / 2, curY, true);
                curX = child.Rect.Right + fBranchDistance;
            }

            #region deprecated
            // This code is designed to align parents in the center of the location of children (across width),
            // because in the process of drawing children, various kinds of displacement are formed,
            // and the initial arrangement of the parents can be very laterally,
            // after the formation of a complete tree of their descendants.
            // However, this may be a problem (reason of #189) in the case if a shift initiated from descendants,
            // must be performed to the left with an overlay on an already formed side branch.

            /*if (IsExtPerson(person)) return;

            curX = person.GetChild(0).PtX;
            if (childrenCount > 1) {
                curX += (person.GetChild(childrenCount - 1).PtX - curX) / 2;
            }

            // FIXME: displacement #1
            if (alignPair) {
                int offset;
                switch (person.Sex) {
                    case GDMSex.svMale:
                        // fix #189
                        offset = curX - (fBranchDistance + person.Width) / 2 + 1 - person.PtX;
                        if (person.Rect.Left + offset < GetEdge(person, false)) {
                            return;
                        }

                        ShiftPerson(person, curX - (fBranchDistance + person.Width) / 2 + 1 - person.PtX, true);
                        ShiftPerson(person.BaseSpouse, curX + (fBranchDistance + person.BaseSpouse.Width) / 2 - person.BaseSpouse.PtX, true);
                        break;

                    case GDMSex.svFemale:
                        // fix #189
                        offset = curX - (fBranchDistance + person.BaseSpouse.Width) / 2 + 1 - person.BaseSpouse.PtX;
                        if (person.BaseSpouse.Rect.Left + offset < GetEdge(person.BaseSpouse, false)) {
                            return;
                        }

                        ShiftPerson(person, curX + (fBranchDistance + person.Width) / 2 - person.PtX, true);
                        ShiftPerson(person.BaseSpouse, curX - (fBranchDistance + person.BaseSpouse.Width) / 2 + 1 - person.BaseSpouse.PtX, true);
                        break;
                }
            } else {
                ShiftPerson(person, curX - person.PtX, true, true);
            }*/
            #endregion
        }

        /// <summary>
        /// Staggered ("chessboard") layout of the children row: the children odd by count
        /// (1st, 3rd, ...) are packed tightly in the first row, as usual; the children even
        /// by count (2nd, 4th, ...) are moved down by the height of the generation, each one
        /// into the gap between the adjacent cards of the first row, so their connector
        /// lines pass between the first-row children. Used by TreesAlbumExporter only.
        /// </summary>
        private void RecalcDescChildsStaggered(TreeChartPerson person, int childrenCount, int centX, int curY)
        {
            int aCount = (childrenCount + 1) / 2; // first row: indexes 0, 2, 4, ...
            int bCount = childrenCount - aCount;  // second row: indexes 1, 3, 5, ...

            // relative left positions of the first row cards (tight packing, as usual)
            var aLeft = new int[aCount];
            int relX = 0;
            for (int j = 0; j < aCount; j++) {
                aLeft[j] = relX;
                relX += person.GetChild(2 * j).Width - 1 + fBranchDistance;
            }

            // relative left positions of the second row cards, each one anchored to the
            // midpoint of the gap between the adjacent first row cards; the last card
            // without a gap on the right is packed after the last first row card
            var bLeft = new int[bCount];
            int prevBRight = int.MinValue;
            for (int i = 0; i < bCount; i++) {
                TreeChartPerson child = person.GetChild(2 * i + 1);
                int gapMid;
                if (i < aCount - 1) {
                    gapMid = (aLeft[i] + person.GetChild(2 * i).Width - 1 + aLeft[i + 1]) / 2;
                } else {
                    gapMid = aLeft[aCount - 1] + person.GetChild(2 * (aCount - 1)).Width - 1 + fBranchDistance + child.Width / 2;
                }
                int left = Math.Max(gapMid - child.Width / 2, prevBRight + fBranchDistance);
                bLeft[i] = left;
                prevBRight = left + child.Width - 1;
            }

            // centering of the whole band on the family midpoint
            int minLeft = 0;
            int maxRight = aLeft[aCount - 1] + person.GetChild(2 * (aCount - 1)).Width - 1;
            for (int i = 0; i < bCount; i++) {
                TreeChartPerson child = person.GetChild(2 * i + 1);
                minLeft = Math.Min(minLeft, bLeft[i]);
                maxRight = Math.Max(maxRight, bLeft[i] + child.Width - 1);
            }
            int offset = centX - (maxRight + minLeft) / 2;

            // the branch left bound is checked for the band as a whole: the per-child checks
            // would push the second row children out of their gaps between the first row cards
            TreeChartPerson firstChild = person.GetChild(0);
            int bound = GetCurrentBranchLeftBound(firstChild, false);
            if (minLeft + offset < bound) {
                offset += bound - (minLeft + offset);
            }

            // the second row is lowered by the height of the generation relative
            // to the tallest card of the first row
            int maxAHeight = 0;
            for (int j = 0; j < aCount; j++) {
                maxAHeight = Math.Max(maxAHeight, person.GetChild(2 * j).Height);
            }
            int curY2 = curY + (fLevelDistance + maxAHeight) * ((!fInvertedTree) ? +1 : -1);

            for (int i = 0; i < childrenCount; i++) {
                TreeChartPerson child = person.GetChild(i);
                bool firstRow = (i % 2 == 0);
                int left = firstRow ? aLeft[i / 2] : bLeft[i / 2];
                RecalcDesc(child, left + offset + child.Width / 2, firstRow ? curY : curY2, true, false);
            }
        }

        private bool IsExtRootSpouse(TreeChartPerson person)
        {
            return fExtendedTree && person != null && person.HasFlag(PersonFlag.pfRootSpouse);
        }

        private void RecalcDesc(TreeChartPerson person, int ptX, int ptY, bool predef, bool checkBranchBound = true)
        {
            if (person == null) return;

            person.IsVisible = true;

            if (predef && !IsExtRootSpouse(person)) {
                person.SetPt(ptX, ptY);
            }

            if (checkBranchBound) {
                int bound = GetCurrentBranchLeftBound(person, false);
                if (person.Rect.Left < bound) {
                    ShiftPerson(person, bound - person.Rect.Left, true);
                }
            }

            // the man's spouses align to his right
            if (person.Sex == GDMSex.svMale) {
                RecalcDescChilds(person);
                SetEdge(person);
            }

            int spousesCount = person.GetSpousesCount();
            if (spousesCount > 0) {
                TreeChartPerson prev = person;
                for (int i = 0; i < spousesCount; i++) {
                    TreeChartPerson sp = person.GetSpouse(i);
                    int branchDist = GetBranchDistance(sp);

                    // position of spouses by default
                    // without regard to other factors and subsequent children
                    int spX = 0;
                    int spOffset = (branchDist + sp.Width / 2);
                    switch (sp.Sex) {
                        case GDMSex.svMale:
                            spX = prev.Rect.Left - spOffset;
                            break;

                        case GDMSex.svFemale:
                            spX = prev.Rect.Right + spOffset;
                            break;
                    }

                    RecalcDesc(sp, spX, ptY, true);

                    // spouses arranged from first to last from left to right
                    // therefore for several wifes of one man, the previous node is the previous wife
                    // however, for several husbands of one woman, the previous node is a woman
                    if (sp.Sex == GDMSex.svFemale) {
                        prev = sp;
                    }
                }
            }

            // the woman's spouses align to her left
            if (person.Sex == GDMSex.svFemale) {
                RecalcDescChilds(person);
                SetEdge(person);
            }

            // a person of undetermined sex has no spouse nodes (the walk attaches
            // children directly to the person), so the children are laid out here,
            // breaking the normal male/female sequence of coordinate formation
            if (person.Sex == GDMSex.svUnknown || person.Sex == GDMSex.svIntersex) {
                RecalcDescChilds(person);
                SetEdge(person);
            }

            #region deprecated
            // Fix of long-distance displacement of male nodes in the presence of more than
            // one marriage and a large tree of descendants from the first wife.
            // Warning: hard breaks ancestors location in case of extended tree mode!
            // FIXME: displacement #2
            /*if (!IsExtendedTree() && (person.Sex == GDMSex.svMale && spousesCount >= 2)) {
                var firstWife = person.GetSpouse(0);
                if (firstWife.GetChildsCount() > 0) {
                    int d = firstWife.Rect.Left - person.Rect.Right;
                    if (d > fBranchDistance * 1.5f) {
                        //person.SetFlag(PersonFlag.pfSpecialMark);
                        int offset = (d - fBranchDistance);
                        ShiftPerson(person, offset, true);
                    }
                }
            }*/
            #endregion
        }

        private void RecalcDescendantsChart(bool predef)
        {
#if !DESK_METHOD
            ClearEdges();
#endif
            RecalcDesc(fRoot, fMargins, fMargins, predef);
        }

        #endregion
    }
}
