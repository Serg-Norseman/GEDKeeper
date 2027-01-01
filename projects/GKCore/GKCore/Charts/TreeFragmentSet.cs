/*
 *  GEDKeeper, the personal genealogical database editor.
 *  Copyright (C) 2009-2026 by Sergey V. Zhdanovskih.
 *
 *  Licensed under the GNU General Public License (GPL) v3.
 *  See LICENSE file in the project root for full license information.
 */

/*
 * The composition state of the mosaic mode: the central fragment (item 0 of
 * the box model chain) and the satellite fragments placed around it by the
 * word-cloud engine on the unbounded surface (the central fragment is a
 * reserved obstacle of the placement). Satellite fragments are plain
 * TreeChartModel instances with a null view; they are drawn in their own
 * model coordinates shifted by the placement offset, the per-fragment
 * culling is the viewport translated back into the fragment coordinates.
 * The bridge lines between the bridge persons of the central fragment and
 * the satellite rectangles are routed once per rebuild (composition
 * coordinates) with the same router as the association/reduction lines.
 * The set works only in the composition (canvas) coordinates; all platform
 * coordinate conversions stay in the chart box.
 */

using System;
using System.Collections.Generic;
using System.Linq;
using BSLib;
using GDModel;
using GKCore.Design.Graphics;
using GKCore.Options;
using GKUI.Themes;

namespace GKCore.Charts
{
    /// <summary>
    ///   The unified hit of the composition hit-test: the person, its
    ///   fragment (null for the central fragment) and the action resolved
    ///   by the fragment rules. The central fragment persons allow the
    ///   full set of the actions, the satellite fragments only the
    ///   read-only ones (the selection with the centering, the brief info,
    ///   the limited context menu). A card hit is reported even with the
    ///   None action (the chart box suppresses the drag on a person press).
    /// </summary>
    public sealed class ChartHit
    {
        public TreeChartPerson Person;
        public FragmentView View;
        public MouseAction Action;

        public bool IsCentral
        {
            get { return View == null; }
        }
    }

    /// <summary>
    ///   A satellite fragment view of the mosaic composition: its own model,
    ///   the placement rectangle on the composition canvas and the bridge
    ///   persons of the central fragment that led to it.
    /// </summary>
    public sealed class FragmentView
    {
        public TreeChartModel Model;
        public ExtRect Placement;
        public GDMIndividualRecord AnchorRec;
        public readonly List<GDMIndividualRecord> BridgeRecs;

        public FragmentView()
        {
            BridgeRecs = new List<GDMIndividualRecord>();
        }
    }

    /// <summary>
    ///   A routed bridge line between a bridge person of the central fragment
    ///   and a satellite fragment (composition coordinates). The segments are
    ///   handles (with the dash offset and the distance) to animate the
    ///   marching ants of the selected bridge.
    /// </summary>
    public sealed class FragmentLine
    {
        public GDMIndividualRecord BridgeRec;
        public readonly List<LineHandle> Segments;
        public ExtRect Bounds;

        public FragmentLine(GDMIndividualRecord bridgeRec, List<ExtPoint> segments)
        {
            BridgeRec = bridgeRec;

            // the min/max union of all points; an IsEmpty()-guarded seed
            // never leaves the seed state (ExtRect.IsEmpty() is true even
            // for the 1x1 rect), so the bounds degenerated into the last
            // segment point and DrawBridges culled every bridge
            Bounds = ExtRect.CreateEmpty();
            int num = segments.Count;
            if (num > 0) {
                ExtPoint pt0 = segments[0];
                int minX = pt0.X, minY = pt0.Y, maxX = pt0.X, maxY = pt0.Y;
                for (int i = 1; i < num; i++) {
                    ExtPoint pt = segments[i];
                    if (pt.X < minX) minX = pt.X;
                    if (pt.Y < minY) minY = pt.Y;
                    if (pt.X > maxX) maxX = pt.X;
                    if (pt.Y > maxY) maxY = pt.Y;
                }
                Bounds = ExtRect.CreateBounds(minX, minY, maxX - minX + 1, maxY - minY + 1);
            }

            Segments = new List<LineHandle>(num);
            for (int i = 1; i < num; i++) {
                ExtPoint prevPt = segments[i - 1];
                ExtPoint currPt = segments[i];
                Segments.Add(new LineHandle(prevPt.X, prevPt.Y, currPt.X, currPt.Y));
            }
        }
    }

    /// <summary>
    ///   The composition set of the mosaic mode; works only in the composition
    ///   (canvas) coordinates, isolated from the diagram box.
    /// </summary>
    public sealed class TreeFragmentSet : BaseObject
    {
        private static readonly float[] BridgeDashPattern = new float[] { 4f, 2f };

        private readonly List<FragmentView> fFragments;
        private readonly List<FragmentLine> fBridges;
        private IPen fBridgePen;
        private IPen fBridgeSelPen;

        // the actual gap between the placements and the page margin of the
        // export: from the options, read at the central registration
        private int fGap = DefaultPlacementGap;

        // the central model of the current placement (the bridge refinement
        // is deferred to the first draw pass, when the map of the regular
        // segments is already gathered)
        private TreeChartModel fCentral;
        private bool fBridgesRefined;
        private FragmentLine fSelectedBridge;

        // the highlighted person of a satellite fragment: the read-only
        // selection; the edit-capable selection stays in the chart box
        private TreeChartPerson fSatSelected;

        private ExtRect fCentralRect;
        private ExtRect fBounds;

        public bool HasFragments
        {
            get { return fFragments.Count > 0; }
        }

        public bool HasSelection
        {
            get { return fSelectedBridge != null; }
        }

        /// <summary>
        ///   The highlighted person of a satellite fragment (the read-only
        ///   selection), or null.
        /// </summary>
        public TreeChartPerson SatSelected
        {
            get { return fSatSelected; }
        }

        /// <summary>
        ///   The central fragment of the composition (null until registered).
        /// </summary>
        public TreeChartModel Central
        {
            get { return fCentral; }
        }

        /// <summary>
        ///   The actual gap between the placements; also the page margin of
        ///   the exported composition.
        /// </summary>
        public int Gap
        {
            get { return fGap; }
        }

        /// <summary>
        ///   The animation is running (the marching ants of the selected
        ///   bridge or the tracked sources lines of the satellite
        ///   fragments): the chart box keeps its animation timer while
        ///   this is true.
        /// </summary>
        public bool NeedsTick
        {
            get {
                if (fSelectedBridge != null) return true;

                TreeChartOptions options = (fCentral != null) ? fCentral.Options : null;
                return (options != null && options.TrackMatchedSources && fFragments.Count > 0);
            }
        }

        public IList<FragmentView> Fragments
        {
            get { return fFragments; }
        }

        public IList<FragmentLine> Bridges
        {
            get { return fBridges; }
        }

        public ExtSize CompositionSize
        {
            get { return new ExtSize(fBounds.Width, fBounds.Height); }
        }

        /// <summary>
        ///   The composition bounds are valid (the central fragment is
        ///   registered and sized).
        /// </summary>
        public bool HasComposition
        {
            get { return !fBounds.IsEmpty(); }
        }

        public TreeFragmentSet()
        {
            fFragments = new List<FragmentView>();
            fBridges = new List<FragmentLine>();
        }

        protected override void Dispose(bool disposing)
        {
            if (disposing) {
                Clear();
                ResetThemedPens();
            }
            base.Dispose(disposing);
        }

        public void Clear()
        {
            for (int i = 0; i < fFragments.Count; i++) {
                fFragments[i].Model.Dispose();
            }
            fFragments.Clear();
            fBridges.Clear();
            fCentral = null;
            fSelectedBridge = null;
            fSatSelected = null;
            fBridgesRefined = false;
            fCentralRect = ExtRect.CreateEmpty();
            fBounds = ExtRect.CreateEmpty();
        }

        /// <summary>
        ///   Drops the satellites and the bridges, keeping the central
        ///   fragment: the flat (no mosaic) mode of the chart box is this
        ///   set with an empty satellite list.
        /// </summary>
        public void ClearSatellites()
        {
            for (int i = 0; i < fFragments.Count; i++) {
                fFragments[i].Model.Dispose();
            }
            fFragments.Clear();
            fBridges.Clear();
            fSatSelected = null;
            fSelectedBridge = null;
            fBridgesRefined = false;
            if (fCentral != null) {
                fCentralRect = ExtRect.CreateBounds(0, 0, fCentral.ImageWidth, fCentral.ImageHeight);
                fBounds = fCentralRect;
            }
        }

        /// <summary>
        ///   Registers the central fragment and refreshes the composition
        ///   bounds of the flat mode: the composition coordinates are
        ///   anchored to the central fragment, it always occupies the
        ///   origin of the canvas. With the satellites placed, the bounds
        ///   are owned by the placement (see PlaceAndRoute).
        /// </summary>
        public void SetCentral(TreeChartModel central)
        {
            fCentral = central;
            if (central != null && central.Options != null) {
                fGap = central.Options.PlacementGap;
            }
            if (fFragments.Count == 0 && central != null) {
                fCentralRect = ExtRect.CreateBounds(0, 0, central.ImageWidth, central.ImageHeight);
                fBounds = fCentralRect;
            }
        }

        public void Rebuild(TreeChartModel central, ChartRenderer renderer)
        {
            Clear();
            SetCentral(central);

            try {
                var candidates = FragmentBuilder.CollectFragments(central);
                int num = candidates.Count;
                if (num == 0) return; // the flat mode: no satellites, the central fragment stays

                // satellite models first: their image sizes drive the placement
                var satModels = new List<TreeChartModel>(num);
                for (int i = 0; i < num; i++) {
                    FragmentCandidate cand = candidates[i];

                    var satModel = new TreeChartModel(null);
                    satModel.Base = central.Base;
                    satModel.Options = central.Options;
                    satModel.UseThemeFont = central.UseThemeFont;
                    satModel.SetRenderer(renderer);

                    // the common zoom: the satellites share the scale of the
                    // central fragment
                    satModel.Scale = central.Scale;

                    // the routed auxiliary lines (associations, reductions) are
                    // a feature of the central model: the satellites skip them,
                    // the router is linear on the model size for every path
                    // edge and a full-clan satellite (thousands of cards and
                    // line segments) hung the first paint (see RoutedLinesEnabled)
                    satModel.RoutedLinesEnabled = false;

                    // the read-only fragment: no expand/collapse signs
                    satModel.IsSatellite = true;

                    satModel.GenChart(cand.AnchorRec, cand.ChartKind);
                    satModel.RecalcChart();

                    var view = new FragmentView();
                    view.Model = satModel;
                    view.AnchorRec = cand.AnchorRec;
                    view.BridgeRecs.AddRange(cand.Bridges);
                    fFragments.Add(view);
                    satModels.Add(satModel);
                }

                PlaceAndRoute(central);
            } catch (Exception ex) {
                Logger.WriteError("TreeFragmentSet.Rebuild()", ex);
                Clear();
            }
        }

        /// <summary>
        ///   The common zoom: the satellite models re-layout at the new
        ///   scale and the constellation is re-packed by the deterministic
        ///   packer. The content scales almost proportionally, so the packed
        ///   result is close to the proportional scaling of the previous
        ///   layout - the fragments shift only by the drift of the rounded
        ///   layout metrics (the font heights truncate per line, the paddings
        ///   truncate, the drift grows with the fragment size), and the
        ///   overlaps are impossible by construction. The heavy part runs
        ///   once per zoom gesture - the chart box debounces it, the scale
        ///   slider stays responsive.
        /// </summary>
        public void SyncZoom(TreeChartModel central)
        {
            int num = fFragments.Count;
            if (num == 0) return;

            try {
                for (int i = 0; i < num; i++) {
                    FragmentView view = fFragments[i];
                    view.Model.Scale = central.Scale;
                    view.Model.RecalcChart();
                }

                PlaceAndRoute(central);
            } catch (Exception ex) {
                Logger.WriteError("TreeFragmentSet.SyncZoom()", ex);
                Clear();
            }
        }

        /// <summary>
        ///   Places the satellite constellation by the deterministic compact
        ///   packing and routes the bridge lines; the composition
        ///   coordinates are always anchored to the central fragment (the
        ///   origin of the canvas).
        /// </summary>
        private void PlaceAndRoute(TreeChartModel central)
        {
            fCentralRect = ExtRect.CreateBounds(0, 0, central.ImageWidth, central.ImageHeight);

            // the deterministic compact packing: the satellites are ordered
            // by the area (the largest ones first, the stable order), every
            // satellite takes the position touching the already placed
            // rects that grows the bounding box of the composition the
            // least (the ties prefer the proximity to the central fragment,
            // then the top-left direction). The free space beside the wide
            // central band is taken before the new rows below it: the old
            // radial spiral of the word cloud always hugged the nearest
            // free direction (below the band), the sides at the large
            // radius were out of its reach
            var placed = new List<ExtRect>() { fCentralRect };
            ExtRect bounds = fCentralRect;
            int anchorX = fCentralRect.Left + fCentralRect.Width / 2;
            int anchorY = fCentralRect.Top + fCentralRect.Height / 2;

            var ordered = fFragments.OrderBy(
                v => -((long)v.Model.ImageWidth * v.Model.ImageHeight)).ToList();

            foreach (FragmentView view in ordered) {
                int w = view.Model.ImageWidth;
                int h = view.Model.ImageHeight;

                if (w <= 0 || h <= 0) {
                    view.Placement = ExtRect.CreateEmpty();
                    continue;
                }

                long bestScore = 0;
                long bestDist = 0;
                int bestX = 0, bestY = 0;
                bool found = false;

                foreach (ExtRect r in placed) {
                    for (int s = 0; s < 8; s++) {
                        int x, y;
                        switch (s) {
                            case 0: x = r.Right + fGap; y = r.Top; break;
                            case 1: x = r.Right + fGap; y = r.Bottom - h + 1; break;
                            case 2: x = r.Left - w - fGap; y = r.Top; break;
                            case 3: x = r.Left - w - fGap; y = r.Bottom - h + 1; break;
                            case 4: x = r.Left; y = r.Bottom + fGap; break;
                            case 5: x = r.Right - w + 1; y = r.Bottom + fGap; break;
                            case 6: x = r.Left; y = r.Top - h - fGap; break;
                            default: x = r.Right - w + 1; y = r.Top - h - fGap; break;
                        }
                        if (x < 0 || y < 0) continue;

                        var cand = ExtRect.CreateBounds(x, y, w, h);
                        if (OverlapsPlaced(cand, placed)) continue;

                        int nleft = Math.Min(bounds.Left, cand.Left);
                        int ntop = Math.Min(bounds.Top, cand.Top);
                        int nright = Math.Max(bounds.Right, cand.Right);
                        int nbottom = Math.Max(bounds.Bottom, cand.Bottom);
                        long score = (long)(nright - nleft + 1) * (nbottom - ntop + 1);

                        long ddx = (x + w / 2) - anchorX;
                        long ddy = (y + h / 2) - anchorY;
                        long dist = ddx * ddx + ddy * ddy;

                        bool better = !found || score < bestScore ||
                            (score == bestScore && (dist < bestDist ||
                                (dist == bestDist && (x < bestX || (x == bestX && y < bestY)))));
                        if (better) {
                            found = true;
                            bestScore = score;
                            bestDist = dist;
                            bestX = x;
                            bestY = y;
                        }
                    }
                }

                if (found) {
                    view.Placement = ExtRect.CreateBounds(bestX, bestY, w, h);
                } else {
                    // no touching spot: the row below the whole constellation
                    int x = Math.Max(0, bounds.Right - w + 1);
                    int y = bounds.Bottom + fGap;
                    view.Placement = ExtRect.CreateBounds(x, y, w, h);
                }

                placed.Add(view.Placement);
                bounds = UnionRect(bounds, view.Placement);
            }

            fBounds = bounds;

            // the bridges are rebuilt from scratch on every placement (the
            // zoom sync path re-enters without the full clear); the map of
            // the regular segments is empty here, the crossings of the tree
            // lines are avoided in the deferred refinement (see DrawBridges)
            fCentral = central;
            fBridgesRefined = false;
            fSelectedBridge = null;
            fBridges.Clear();
            BuildBridges(central, false);
        }

        // the default free space kept between the fragment placements; the
        // actual gap comes from the options (the future "Atlas" group of the
        // tree design). It also serves as the page margin of the exported
        // composition
        public const int DefaultPlacementGap = 10;

        private bool OverlapsPlaced(ExtRect rect, List<ExtRect> placed)
        {
            for (int i = 0; i < placed.Count; i++) {
                ExtRect r = placed[i];
                var inflated = ExtRect.CreateBounds(r.Left - fGap, r.Top - fGap,
                    r.Width + fGap * 2, r.Height + fGap * 2);
                if (rect.IntersectsWith(inflated)) return true;
            }
            return false;
        }

        private void BuildBridges(TreeChartModel central, bool withLines)
        {
            int num = fFragments.Count;
            if (num == 0) return;

            // the central cards: the candidates of the corridor filter (the
            // cheap substitute of the deferred spatial index of the router)
            var centralRects = new List<ExtRect>();
            int num2 = central.Persons.Count;
            for (int i = 0; i < num2; i++) {
                centralRects.Add(central.Persons[i].Rect);
            }

            // the map of the regular segments: when available (the deferred
            // refinement after the first draw pass), the router penalizes
            // the crossings of the tree lines by the bridges
            IList<LineHandle> treeLines = null;
            if (withLines) {
                var lines = new List<LineHandle>(central.GetLines());
                for (int i = 0; i < num; i++) {
                    lines.AddRange(fFragments[i].Model.GetLines());
                }
                treeLines = lines;
            }

            for (int i = 0; i < num; i++) {
                FragmentView view = fFragments[i];

                // the cards of the fragment view: the candidates of the
                // corridor filter for the path section inside the fragment
                var fragRects = new List<ExtRect>();
                int num3 = view.Model.Persons.Count;
                for (int j = 0; j < num3; j++) {
                    fragRects.Add(view.Model.Persons[j].Rect.GetOffset(view.Placement.Left, view.Placement.Top));
                }

                for (int j = 0; j < view.BridgeRecs.Count; j++) {
                    GDMIndividualRecord bridgeRec = view.BridgeRecs[j];
                    TreeChartPerson person = central.FindPersonByRec(bridgeRec, true);
                    if (person == null) continue;

                    // the bridge connects the person with its own card in the
                    // fragment: it shows the place of the central person in
                    // the satellite clan. The anchor card is the fallback for
                    // the persons the fragment view does not show, the
                    // placement rect is the last resort
                    ExtRect targetRect = view.Placement;
                    TreeChartPerson satPerson = view.Model.FindPersonByRec(bridgeRec);
                    if (satPerson != null && !satPerson.Rect.IsEmpty()) {
                        targetRect = satPerson.Rect.GetOffset(view.Placement.Left, view.Placement.Top);
                    } else {
                        TreeChartPerson anchor = (view.Model.Root != null && !view.Model.Root.Rect.IsEmpty()) ? view.Model.Root : null;
                        if (anchor != null) {
                            targetRect = anchor.Rect.GetOffset(view.Placement.Left, view.Placement.Top);
                        }
                    }

                    // the obstacles of this bridge: the other satellites and
                    // the central and fragment cards near the straight path
                    var obstacles = new List<ExtRect>(num);
                    for (int k = 0; k < num; k++) {
                        if (k != i) obstacles.Add(fFragments[k].Placement);
                    }
                    obstacles.AddRange(CollectObstaclesNearPath(centralRects, person.Rect, targetRect));
                    obstacles.AddRange(CollectObstaclesNearPath(fragRects, person.Rect, targetRect));

                    List<ExtPoint> segments = RouteBridge(obstacles, treeLines, centralRects, fragRects, person.Rect, targetRect);
                    fBridges.Add(new FragmentLine(bridgeRec, segments));
                }
            }
        }

        /// <summary>
        ///   The cards the straight bridge path can cross: the cards whose
        ///   inflation contains a section of the straight path between the
        ///   bridge card and the target card. The landing zone cards (the
        ///   source and the target) are skipped: the bridge starts on the
        ///   first and ends on the second, as an obstacle each of them
        ///   walls off the router; the cap guards the pathological
        ///   corridors of huge fragments (the router scans its obstacles
        ///   linearly on every edge of every path).
        /// </summary>
        private const int MaxPathObstacles = 512;

        // the refinement iterations of one bridge: the violators of the
        // post-validation join the corridor obstacles and the bridge is
        // re-routed; every routed path is validated (a re-route may weave
        // differently and hit the cards outside of the grown obstacle set)
        private const int MaxRouteIterations = 8;

        private static List<ExtRect> CollectObstaclesNearPath(List<ExtRect> rects, ExtRect fromRect, ExtRect toRect)
        {
            var result = new List<ExtRect>();

            const int margin = 40;
            var fromPt = new ExtPoint(fromRect.Left + fromRect.Width / 2, fromRect.Top + fromRect.Height / 2);
            var toPt = new ExtPoint(toRect.Left + toRect.Width / 2, toRect.Top + toRect.Height / 2);

            for (int i = 0; i < rects.Count; i++) {
                // the landing zone: the source and the target cards
                if (RectsEqual(rects[i], fromRect) || RectsEqual(rects[i], toRect)) continue;

                ExtRect inflated = ExtRect.CreateBounds(rects[i].Left - margin, rects[i].Top - margin,
                    rects[i].Width + margin * 2, rects[i].Height + margin * 2);

                if (LineRouter.IsLineIntersectingRect(fromPt, toPt, inflated)) {
                    result.Add(rects[i]);
                    if (result.Count >= MaxPathObstacles) {
                        // the corridor is too wide: the collection stops, the
                        // post-validation catches the rest of the violators
                        break;
                    }
                }
            }

            return result;
        }

        /// <summary>
        ///   Routes one bridge: the corridor-bounded obstacles keep the
        ///   router fast, but they cover only the cards near the straight
        ///   path, so an orthogonal detour may cross the cards outside of
        ///   the corridor. The final path is validated against the full
        ///   card sets, the violators join the obstacles and the bridge is
        ///   re-routed (bounded); the straight bridge stays the last resort
        ///   of a failed router.
        /// </summary>
        private static List<ExtPoint> RouteBridge(List<ExtRect> obstacles, IList<LineHandle> treeLines,
            List<ExtRect> centralRects, List<ExtRect> fragRects, ExtRect fromRect, ExtRect toRect)
        {
            var routeObstacles = new List<ExtRect>(obstacles);
            List<ExtPoint> segments = null;
            List<ExtPoint> lastGood = null;

            for (int iteration = 0; ; iteration++) {
                var router = new LineRouter(routeObstacles, treeLines ?? new List<LineHandle>());
                segments = router.RouteBetween(fromRect, toRect);
                if (segments == null || segments.Count < 2) {
                    // the router can fail on the enriched obstacle set: the
                    // last routed path is better than the straight line
                    // through everything
                    if (lastGood != null) return lastGood;
                    return BuildStraightBridge(fromRect, toRect);
                }
                lastGood = segments;

                // the post-validation: the violators join the obstacles and
                // the bridge is re-routed until the clean path (or the cap)
                var violators = new List<ExtRect>();
                CollectPathViolators(segments, centralRects, fromRect, toRect, violators);
                CollectPathViolators(segments, fragRects, fromRect, toRect, violators);
                if (violators.Count == 0 || iteration >= MaxRouteIterations) break;

                routeObstacles.AddRange(violators);
            }

            return segments;
        }

        private static void CollectPathViolators(List<ExtPoint> segments, List<ExtRect> rects,
            ExtRect skipRect1, ExtRect skipRect2, List<ExtRect> violators)
        {
            int num = rects.Count;
            for (int i = 0; i < num; i++) {
                ExtRect rect = rects[i];
                if (RectsEqual(rect, skipRect1) || RectsEqual(rect, skipRect2)) continue;

                int num2 = segments.Count;
                for (int j = 1; j < num2; j++) {
                    ExtPoint p1 = segments[j - 1];
                    ExtPoint p2 = segments[j];
                    if (LineRouter.IsLineIntersectingRect(p1, p2, rect)) {
                        violators.Add(rect);
                        break;
                    }
                }
            }
        }

        private static bool RectsEqual(ExtRect r1, ExtRect r2)
        {
            return r1.Left == r2.Left && r1.Top == r2.Top && r1.Right == r2.Right && r1.Bottom == r2.Bottom;
        }

        private static List<ExtPoint> BuildStraightBridge(ExtRect personRect, ExtRect fragRect)
        {
            var result = new List<ExtPoint>(2);

            int px = personRect.Left + personRect.Width / 2;
            int py = personRect.Top + personRect.Height / 2;
            int fx = fragRect.Left + fragRect.Width / 2;
            int fy = fragRect.Top + fragRect.Height / 2;

            // exit towards the nearest side of the fragment
            ExtPoint p1, p2;
            if (Math.Abs(fx - px) < Math.Abs(fy - py)) {
                bool above = fy < py;
                p1 = new ExtPoint(px, above ? personRect.Top : personRect.Bottom);
                p2 = new ExtPoint(fx, above ? fragRect.Bottom : fragRect.Top);
            } else {
                bool leftSide = fx < px;
                p1 = new ExtPoint(leftSide ? personRect.Left : personRect.Right, py);
                p2 = new ExtPoint(leftSide ? fragRect.Right : fragRect.Left, fy);
            }

            result.Add(p1);
            result.Add(p2);
            return result;
        }

        /// <summary>
        ///   Draws the satellite fragments: each model paints in its own
        ///   coordinates shifted by the total offset (the central offsets plus
        ///   the placement); the per-fragment culling is the viewport
        ///   translated back into the fragment coordinates. The viewport
        ///   semantics differ by the box canvas: for the virtual canvas
        ///   (WinForms, the composition coordinates) the culling subtracts
        ///   only the placement; for the mapped canvas it subtracts the
        ///   whole offset.
        /// </summary>
        public void Draw(ChartRenderer renderer, ChartDrawMode drawMode, ExtPoint centralOffsets, ExtRect viewport, bool virtualCanvas)
        {
            int num = fFragments.Count;
            for (int i = 0; i < num; i++) {
                FragmentView view = fFragments[i];

                int offX = centralOffsets.X + view.Placement.Left;
                int offY = centralOffsets.Y + view.Placement.Top;

                // the whole-fragment culling in the viewport space: for the
                // virtual canvas the viewport is in the composition
                // coordinates (the raw placement), for the mapped canvas it
                // is in the drawn coordinates (the placement plus the
                // central offsets)
                var destRect = virtualCanvas
                    ? view.Placement
                    : ExtRect.CreateBounds(offX, offY, view.Placement.Width, view.Placement.Height);
                if (!viewport.IntersectsWith(destRect)) continue;

                TreeChartModel model = view.Model;
                if (virtualCanvas) {
                    // the virtual canvas (WinForms): the viewport is in the
                    // composition coordinates already, the fragment cards are
                    // in the fragment coordinates - the culling translates
                    // only by the placement (subtracting the full offset
                    // would double the scroll and hide the fragments
                    // during the pan)
                    model.VisibleArea = ExtRect.CreateBounds(viewport.Left - view.Placement.Left,
                        viewport.Top - view.Placement.Top, viewport.Width, viewport.Height);
                } else {
                    model.VisibleArea = ExtRect.CreateBounds(viewport.Left - offX, viewport.Top - offY,
                        viewport.Width, viewport.Height);
                }
                model.SetOffsets(offX, offY);
                model.Draw(drawMode);
            }
        }

        /// <summary>
        ///   Draws the bridge lines: each line paints in the composition
        ///   coordinates shifted by the central offsets. The viewport
        ///   semantics follow the box canvas (see Draw): for the virtual
        ///   canvas the viewport is in the composition coordinates (the
        ///   culling compares the raw bounds), for the mapped canvas it is
        ///   in the drawn coordinates (the bounds shift by the central
        ///   offsets for the culling).
        /// </summary>
        public void DrawBridges(ChartRenderer renderer, ExtPoint centralOffsets, ExtRect viewport, bool virtualCanvas)
        {
            // the deferred refinement: on the first draw pass the map of the
            // regular segments is already gathered (the central model draws
            // before the mosaic, every fragment draws before the bridges),
            // so the bridges are re-routed once with the crossings of the
            // tree lines penalized
            if (!fBridgesRefined && fCentral != null && fBridges.Count > 0) {
                fBridgesRefined = true;
                fBridges.Clear();
                BuildBridges(fCentral, true);
            }

            int num = fBridges.Count;
            if (num == 0) return;

            if (fBridgePen == null) {
                // the theme override beats the option color (the atlas
                // bridges)
                IColor bridgeColor;
                if (ChartThemeProvider.ChartOverrideEnabled && ChartThemeProvider.TryGetColor(ThemeElement.TreeBridgeLine, out IColor themedColor)) {
                    bridgeColor = themedColor;
                } else {
                    bridgeColor = (fCentral != null && fCentral.Options != null) ?
                        fCentral.Options.FragmentLineColor :
                        ChartRenderer.GetColor(TreeChartOptions.FRAGMENT_LINE_COLOR);
                }

                fBridgePen = renderer.CreatePen(bridgeColor, 1.0f, BridgeDashPattern);
                fBridgeSelPen = renderer.CreatePen(bridgeColor, 2.4f, BridgeDashPattern);
            }

            int offX = centralOffsets.X;
            int offY = centralOffsets.Y;

            for (int i = 0; i < num; i++) {
                FragmentLine line = fBridges[i];
                var lineRect = virtualCanvas ? line.Bounds : line.Bounds.GetOffset(offX, offY);
                if (!viewport.IntersectsWith(lineRect)) continue;

                bool isSelected = (line == fSelectedBridge);
                IPen pen = isSelected ? fBridgeSelPen : fBridgePen;

                var segments = line.Segments;
                for (int j = 0; j < segments.Count; j++) {
                    LineHandle seg = segments[j];
                    // the marching ants of the selected bridge run to the
                    // direction of the destination (the decreasing dash
                    // offset, the same convention as the routed lines)
                    pen.DashOffset = isSelected ? seg.DashOffset : 0.0f;
                    renderer.DrawLine(pen, seg.X1 + offX, seg.Y1 + offY, seg.X2 + offX, seg.Y2 + offY);
                }
            }
        }

        /// <summary>
        ///   The bridge line at the given point of the composition
        ///   coordinates, or null.
        /// </summary>
        public FragmentLine FindBridgeAt(int locX, int locY, int threshold = 3)
        {
            int num = fBridges.Count;
            for (int i = 0; i < num; i++) {
                FragmentLine line = fBridges[i];
                var segments = line.Segments;
                for (int k = 0; k < segments.Count; k++) {
                    LineHandle seg = segments[k];
                    if (TreeChartModel.PointSegmentDistance(locX, locY, seg.X1, seg.Y1, seg.X2, seg.Y2) <= threshold) {
                        return line;
                    }
                }
            }
            return null;
        }

        /// <summary>
        ///   Selects the bridge line (null drops the selection); the selected
        ///   bridge runs its marching ants.
        /// </summary>
        public void SelectBridge(FragmentLine bridge)
        {
            fSelectedBridge = bridge;
        }

        /// <summary>
        ///   Selects the satellite fragment person (null drops the
        ///   selection); the read-only highlight of the mosaic.
        /// </summary>
        public void SelectSatellite(TreeChartPerson person)
        {
            if (fSatSelected != null) fSatSelected.Selected = false;
            fSatSelected = person;
            if (fSatSelected != null) fSatSelected.Selected = true;
        }

        /// <summary>
        ///   Drops the themed bridge pens: they are re-created lazily on the
        ///   next draw (the theme engine notification).
        /// </summary>
        public void ResetThemedPens()
        {
            if (fBridgePen != null) fBridgePen.Dispose();
            if (fBridgeSelPen != null) fBridgeSelPen.Dispose();
            fBridgePen = null;
            fBridgeSelPen = null;
        }

        /// <summary>
        ///   Drops the satellite fragment selection.
        /// </summary>
        public void ClearSatSelection()
        {
            if (fSatSelected != null) fSatSelected.Selected = false;
            fSatSelected = null;
        }

        /// <summary>
        ///   The unified hit-test of the composition (the composition
        ///   coordinates): the satellite fragments first (they are drawn
        ///   above the central tree), then the central fragment. Every
        ///   person is resolved against its card and the service zones (the
        ///   expander, the collapse, the info); the action follows the
        ///   fragment rules.
        /// </summary>
        public ChartHit HitTest(int aX, int aY, MouseEvent mouseEvent, bool primaryButton, bool alternateButton)
        {
            int num = fFragments.Count;
            for (int i = 0; i < num; i++) {
                FragmentView frag = fFragments[i];
                int locX = aX - frag.Placement.Left;
                int locY = aY - frag.Placement.Top;

                ChartHit hit = HitTestFragment(frag.Model, frag, locX, locY, mouseEvent, primaryButton, alternateButton);
                if (hit != null) return hit;
            }

            if (fCentral != null) {
                return HitTestFragment(fCentral, null, aX, aY, mouseEvent, primaryButton, alternateButton);
            }

            return null;
        }

        private static ChartHit HitTestFragment(TreeChartModel model, FragmentView view, int aX, int aY,
            MouseEvent mouseEvent, bool primaryButton, bool alternateButton)
        {
            bool isCentral = (view == null);

            int num = model.Persons.Count;
            for (int i = 0; i < num; i++) {
                TreeChartPerson p = model.Persons[i];
                if (!p.IsVisible) continue;
                ExtRect persRt = p.Rect;

                // the card body
                if (persRt.Contains(aX, aY)) {
                    MouseAction action;
                    if (isCentral) {
                        if (primaryButton && mouseEvent == MouseEvent.meDown) {
                            action = MouseAction.Select;
                        } else if (alternateButton && mouseEvent == MouseEvent.meUp) {
                            action = MouseAction.Properties;
                        } else if (mouseEvent == MouseEvent.meMove) {
                            action = MouseAction.Highlight;
                        } else {
                            action = MouseAction.None;
                        }
                    } else {
                        // the read-only interactions: the selection (the view
                        // moves to the card on the release), the brief info,
                        // the limited context menu
                        if (alternateButton && mouseEvent == MouseEvent.meUp) {
                            action = MouseAction.Properties;
                        } else if (primaryButton && (mouseEvent == MouseEvent.meDown || mouseEvent == MouseEvent.meUp)) {
                            action = MouseAction.Select;
                        } else {
                            action = MouseAction.None;
                        }
                    }

                    var hit = new ChartHit();
                    hit.Person = p;
                    hit.View = view;
                    hit.Action = action;
                    return hit;
                }

                // the service zones above the card (the primary button on the
                // up only); the satellite fragments are read-only: the info
                // zone only, no expand/collapse
                if (primaryButton && mouseEvent == MouseEvent.meUp) {
                    MouseAction action = MouseAction.None;

                    if (isCentral) {
                        ExtRect expRt = model.GetExpanderRect(persRt);
                        if (expRt.Contains(aX, aY)) {
                            action = MouseAction.Expand;
                        } else {
                            expRt = model.GetCollapseRect(p);
                            if (expRt.Contains(aX, aY)) {
                                action = MouseAction.CollapseBranch;
                            } else {
                                expRt = model.GetInfoRect(persRt);
                                if (expRt.Contains(aX, aY)) {
                                    action = MouseAction.Info;
                                }
                            }
                        }
                    } else if (model.GetInfoRect(persRt).Contains(aX, aY)) {
                        action = MouseAction.Info;
                    }

                    if (action != MouseAction.None) {
                        var hit = new ChartHit();
                        hit.Person = p;
                        hit.View = view;
                        hit.Action = action;
                        return hit;
                    }
                }
            }

            return null;
        }

        /// <summary>
        ///   Advances the animation phase of the composition: the marching
        ///   ants of the selected bridge and the tracked sources lines of
        ///   the satellite fragments (their own timers are disabled: the
        ///   view-less models are ticked here). Returns true when a repaint
        ///   is needed (the 100 ms timer of the chart box).
        /// </summary>
        public bool Tick()
        {
            bool reqInv = false;

            if (fSelectedBridge != null) {
                var segments = fSelectedBridge.Segments;
                for (int i = 0; i < segments.Count; i++) {
                    LineHandle seg = segments[i];
                    float dashOffset = seg.DashOffset - 1;
                    if (dashOffset <= 0f) {
                        dashOffset = seg.Distance;
                    }
                    seg.DashOffset = dashOffset;
                }
                reqInv = true;
            }

            int num = fFragments.Count;
            for (int i = 0; i < num; i++) {
                if (fFragments[i].Model.TickAnimation()) {
                    reqInv = true;
                }
            }

            return reqInv;
        }

        private static ExtRect UnionRect(ExtRect r1, ExtRect r2)
        {
            int left = Math.Min(r1.Left, r2.Left);
            int top = Math.Min(r1.Top, r2.Top);
            int right = Math.Max(r1.Right, r2.Right);
            int bottom = Math.Max(r1.Bottom, r2.Bottom);
            return ExtRect.CreateBounds(left, top, right - left, bottom - top);
        }
    }
}
