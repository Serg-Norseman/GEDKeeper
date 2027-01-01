/*
 *  GEDKeeper, the personal genealogical database editor.
 *  Copyright (C) 2009-2026 by Sergey V. Zhdanovskih.
 *
 *  Licensed under the GNU General Public License (GPL) v3.
 *  See LICENSE file in the project root for full license information.
 */

/*
 * Tests of the mosaic composition set: the satellite fragments are built
 * from the bridge candidates of the central model, placed by the word-cloud
 * engine around the reserved central rectangle without overlaps, the
 * composition size covers everything, and the bridge lines connect the
 * bridge persons with their fragments. The placement is deterministic.
 */

using System;
using BSLib;
using GDModel;
using GKCore.Options;
using GKCore.Tools;
using GKTests;
using GKTests.Stubs;
using NSubstitute;
using NUnit.Framework;

namespace GKCore.Charts
{
    [TestFixture]
    public class TreeFragmentSetTests
    {
        public TreeFragmentSetTests()
        {
            TestUtils.InitUITest();
        }

        private static GDMIndividualRecord CreatePerson(GDMTree tree, GDMSex sex)
        {
            GDMIndividualRecord result = tree.CreateIndividual();
            result.Sex = sex;
            return result;
        }

        private static GDMFamilyRecord CreateFamily(GDMTree tree, GDMIndividualRecord husb, GDMIndividualRecord wife, params GDMIndividualRecord[] children)
        {
            GDMFamilyRecord result = tree.CreateFamily();
            if (husb != null) result.AddSpouse(husb);
            if (wife != null) result.AddSpouse(wife);
            for (int i = 0; i < children.Length; i++) {
                result.AddChild(children[i]);
            }
            return result;
        }

        private static TreeChartModel RunModel(BaseContext context, GDMIndividualRecord root, TreeChartKind kind)
        {
            var baseWin = new BaseWindowStub(context);

            var model = new TreeChartModel(null);
            model.Base = baseWin;
            model.Options = new TreeChartOptions();
            model.SetRenderer(new TXTRenderer("unittest_fragset.txt"));
            model.GenChart(root, kind);
            model.RecalcChart();
            return model;
        }

        [Test]
        public void Test_PlacementAndBridges()
        {
            var ctx = new BaseContext(null);
            GDMTree tree = ctx.Tree;

            // the central clan with an external spouse having own parents
            // and a sibling (the same fixture as in FragmentBuilderTests)
            GDMIndividualRecord root = CreatePerson(tree, GDMSex.svMale);
            GDMIndividualRecord wife = CreatePerson(tree, GDMSex.svFemale);
            GDMIndividualRecord child = CreatePerson(tree, GDMSex.svMale);
            CreateFamily(tree, root, wife, child);

            GDMIndividualRecord outFather = CreatePerson(tree, GDMSex.svMale);
            GDMIndividualRecord outMother = CreatePerson(tree, GDMSex.svFemale);
            GDMIndividualRecord outSpouse = CreatePerson(tree, GDMSex.svFemale);
            GDMIndividualRecord outSibling = CreatePerson(tree, GDMSex.svFemale);
            CreateFamily(tree, outFather, outMother, outSpouse, outSibling);

            GDMIndividualRecord grandChild = CreatePerson(tree, GDMSex.svMale);
            CreateFamily(tree, child, outSpouse, grandChild);

            using (var central = RunModel(ctx, root, TreeChartKind.ckDescendants)) {
                var renderer = new TXTRenderer("unittest_fragset.txt");
                using (var set = new TreeFragmentSet()) {
                    set.Rebuild(central, renderer);

                    Assert.AreEqual(1, set.Fragments.Count, "one candidate - one satellite");
                    Assert.IsTrue(set.HasFragments);

                    FragmentView frag = set.Fragments[0];
                    Assert.AreEqual(outSpouse, frag.AnchorRec);
                    Assert.IsFalse(frag.Placement.IsEmpty(), "the satellite has a placement");

                    // the satellite skips the routed auxiliary lines (the router
                    // is linear on the model size per path edge; a full-clan
                    // satellite hung the first paint)
                    Assert.IsFalse(frag.Model.RoutedLinesEnabled, "the satellite skips the routed auxiliary lines");

                    // the central rectangle is at the origin and the satellite
                    // does not overlap it
                    var centralRect = ExtRect.CreateBounds(0, 0, central.ImageWidth, central.ImageHeight);
                    Assert.IsFalse(centralRect.IntersectsWith(frag.Placement), "the satellite avoids the reserved central fragment");

                    // the composition covers the central fragment and the satellite
                    var size = set.CompositionSize;
                    Assert.IsTrue(size.Width >= centralRect.Width, "the composition is at least as wide as the central fragment");
                    Assert.IsTrue(size.Height >= centralRect.Height);

                    // the bridge line connects the bridge person with the fragment
                    Assert.AreEqual(1, set.Bridges.Count);
                    FragmentLine bridge = set.Bridges[0];
                    Assert.AreEqual(outSpouse, bridge.BridgeRec);
                    Assert.IsTrue(bridge.Segments.Count >= 2, "the bridge line has at least one segment");

                    // the bounds cover the whole line: a degenerate (inverted)
                    // bounds culled every bridge in DrawBridges (inclusive
                    // ExtRect trap of a 0x0 seed)
                    Assert.IsFalse(bridge.Bounds.IsEmpty(), "the bridge bounds are not degenerate");
                    LineHandle firstSeg = bridge.Segments[0];
                    LineHandle lastSeg = bridge.Segments[bridge.Segments.Count - 1];
                    Assert.IsTrue(bridge.Bounds.Contains(firstSeg.X1, firstSeg.Y1), "the bounds contain the line start");
                    Assert.IsTrue(bridge.Bounds.Contains(lastSeg.X2, lastSeg.Y2), "the bounds contain the line end");

                    // the bridge lands on the card of the same person in the
                    // fragment: it shows the place of the central person in
                    // the satellite clan (in this fixture the fragment view is
                    // rooted at the bridge person itself)
                    TreeChartPerson satPerson = frag.Model.FindPersonByRec(bridge.BridgeRec);
                    Assert.IsNotNull(satPerson, "the fragment shows the bridge person");
                    ExtRect targetRect = satPerson.Rect.GetOffset(frag.Placement.Left, frag.Placement.Top);
                    ExtRect targetZone = ExtRect.CreateBounds(targetRect.Left - 6, targetRect.Top - 6,
                        targetRect.Width + 12, targetRect.Height + 12);
                    Assert.IsTrue(targetZone.Contains(lastSeg.X2, lastSeg.Y2), "the bridge ends on the fragment card of the same person");

                    // the satellites share the scale of the central fragment
                    Assert.AreEqual(central.Scale, frag.Model.Scale, "the satellites share the common scale");

                    // the bridge lines are hit-tested by the point distance
                    FragmentLine hitBridge = set.FindBridgeAt(firstSeg.X1, firstSeg.Y1);
                    Assert.IsNotNull(hitBridge, "the bridge is found at its own start point");
                    Assert.AreEqual(bridge, hitBridge);
                    set.SelectBridge(hitBridge);
                    Assert.IsTrue(set.HasSelection, "the bridge selection is set");
                    set.SelectBridge(null);
                    Assert.IsFalse(set.HasSelection);

                    // the placement is deterministic
                    using (var set2 = new TreeFragmentSet()) {
                        set2.Rebuild(central, renderer);
                        Assert.AreEqual(1, set2.Fragments.Count);
                        Assert.AreEqual(frag.Placement.Left, set2.Fragments[0].Placement.Left, "the placement must be deterministic");
                        Assert.AreEqual(frag.Placement.Top, set2.Fragments[0].Placement.Top, "the placement must be deterministic");
                    }
                }
            }
        }

        [Test]
        public void Test_CommonScale()
        {
            var ctx = new BaseContext(null);
            GDMTree tree = ctx.Tree;

            // the same fixture as in Test_PlacementAndBridges
            GDMIndividualRecord root = CreatePerson(tree, GDMSex.svMale);
            GDMIndividualRecord wife = CreatePerson(tree, GDMSex.svFemale);
            GDMIndividualRecord child = CreatePerson(tree, GDMSex.svMale);
            CreateFamily(tree, root, wife, child);

            GDMIndividualRecord outFather = CreatePerson(tree, GDMSex.svMale);
            GDMIndividualRecord outMother = CreatePerson(tree, GDMSex.svFemale);
            GDMIndividualRecord outSpouse = CreatePerson(tree, GDMSex.svFemale);
            GDMIndividualRecord outSibling = CreatePerson(tree, GDMSex.svFemale);
            CreateFamily(tree, outFather, outMother, outSpouse, outSibling);

            GDMIndividualRecord grandChild = CreatePerson(tree, GDMSex.svMale);
            CreateFamily(tree, child, outSpouse, grandChild);

            using (var central = RunModel(ctx, root, TreeChartKind.ckDescendants)) {
                var renderer = new TXTRenderer("unittest_fragset.txt");
                using (var set = new TreeFragmentSet()) {
                    set.Rebuild(central, renderer);
                    Assert.AreEqual(1, set.Fragments.Count);
                    Assert.AreEqual(1, set.Bridges.Count);

                    // the common zoom: the satellites re-layout at the new
                    // scale and the constellation is re-packed (the content
                    // of the layout metrics does not scale exactly
                    // proportionally - the packer keeps the composition
                    // consistent, the result stays close to the previous
                    // layout); no database walks
                    central.Scale = 0.7f;
                    central.RecalcChart();

                    set.SyncZoom(central);

                    Assert.AreEqual(1, set.Fragments.Count, "the zoom sync keeps the fragments");
                    FragmentView frag = set.Fragments[0];
                    Assert.AreEqual(central.Scale, frag.Model.Scale, "the satellite takes the common scale");
                    Assert.IsFalse(frag.Placement.IsEmpty(), "the satellite has a placement after the zoom sync");

                    // the composition invariant survives the zoom: no overlap
                    // with the central fragment
                    var centralRect = ExtRect.CreateBounds(0, 0, central.ImageWidth, central.ImageHeight);
                    Assert.IsFalse(centralRect.IntersectsWith(frag.Placement),
                        "the zoom sync keeps the satellite off the central fragment");
                    Assert.AreEqual(1, set.Bridges.Count, "the bridge is re-routed after the zoom sync");

                    FragmentLine bridge = set.Bridges[0];
                    Assert.AreEqual(outSpouse, bridge.BridgeRec);
                    LineHandle lastSeg = bridge.Segments[bridge.Segments.Count - 1];
                    TreeChartPerson satPerson = frag.Model.FindPersonByRec(bridge.BridgeRec);
                    Assert.IsNotNull(satPerson);
                    ExtRect targetRect = satPerson.Rect.GetOffset(frag.Placement.Left, frag.Placement.Top);
                    ExtRect targetZone = ExtRect.CreateBounds(targetRect.Left - 6, targetRect.Top - 6,
                        targetRect.Width + 12, targetRect.Height + 12);
                    Assert.IsTrue(targetZone.Contains(lastSeg.X2, lastSeg.Y2), "the bridge ends on the fragment card after the rescale");

                    var size = set.CompositionSize;
                    Assert.IsTrue(size.Width > 0 && size.Height > 0, "the composition has a size after the rescale");
                }
            }
        }

        [Test]
        public void Test_CompositionCentering()
        {
            // the draw offset of the central fragment must be computed from
            // the real canvas size (the mosaic composition), not from the
            // own model size: the centering by the own size shifted the
            // origin-anchored composition down inside a canvas sized without
            // this shift, and the satellites stuck out of the canvas
            var ctx = new BaseContext(null);
            GDMTree tree = ctx.Tree;

            GDMIndividualRecord root = CreatePerson(tree, GDMSex.svMale);
            GDMIndividualRecord child = CreatePerson(tree, GDMSex.svMale);
            CreateFamily(tree, root, null, child);

            var view = Substitute.For<ITreeChart>();
            view.VirtualCanvas.Returns(false);
            view.Viewport.Returns(ExtRect.CreateBounds(0, 0, 1000, 800));
            // the composition: the central fragment at the origin plus a
            // satellite strip below (higher than the central model)
            view.GetImageSize().Returns(new ExtSize(500, 600));
            view.ImageViewport.Returns(ExtRect.CreateBounds(0, 0, 500, 600));

            var central = new TreeChartModel(view);
            central.Base = new BaseWindowStub(ctx);
            central.Options = new TreeChartOptions();
            central.SetRenderer(new TXTRenderer("unittest_fragcenter.txt"));
            central.GenChart(root, TreeChartKind.ckDescendants);
            central.RecalcChart();

            central.PrepareDraw(ChartDrawMode.dmInteractive);

            ExtPoint offsets = central.GetOffsets();

            // the composition (500x600) is centered in the viewport
            // (1000x800); the drawn extent covers
            // [100 .. 699] inside the canvas of 800 - no overflow
            Assert.AreEqual((1000 - 500) / 2, offsets.X, "the composition is centered horizontally");
            Assert.AreEqual((800 - 600) / 2, offsets.Y, "the composition is centered vertically");

            ExtRect drawn = ExtRect.CreateBounds(offsets.X, offsets.Y,
                central.ImageWidth, central.ImageHeight);
            var canvas = ExtRect.CreateBounds(0, 0, 1000, 800);
            Assert.IsTrue(canvas.Contains(drawn.Left, drawn.Top), "the drawn composition starts inside the canvas");
            Assert.IsTrue(canvas.Contains(drawn.Right, drawn.Bottom), "the drawn composition ends inside the canvas");

            central.Dispose();
        }

        [Test]
        public void Test_EmptyWithoutBridges()
        {
            var ctx = new BaseContext(null);
            GDMTree tree = ctx.Tree;

            // no external kin with own parents: no candidates, no composition
            GDMIndividualRecord root = CreatePerson(tree, GDMSex.svMale);
            GDMIndividualRecord child = CreatePerson(tree, GDMSex.svMale);
            CreateFamily(tree, root, null, child);

            GDMIndividualRecord outSpouse = CreatePerson(tree, GDMSex.svFemale);
            GDMIndividualRecord grandChild = CreatePerson(tree, GDMSex.svMale);
            CreateFamily(tree, child, outSpouse, grandChild);

            using (var central = RunModel(ctx, root, TreeChartKind.ckDescendants)) {
                var renderer = new TXTRenderer("unittest_fragset.txt");
                using (var set = new TreeFragmentSet()) {
                    set.Rebuild(central, renderer);

                    Assert.IsFalse(set.HasFragments, "a returning marriage without own clan is a self-loop");
                    Assert.AreEqual(0, set.Bridges.Count);
                    Assert.AreEqual(central.ImageWidth, set.CompositionSize.Width, "the composition falls back to the central size");
                }
            }
        }

        private static bool SameRect(ExtRect r1, ExtRect r2)
        {
            return r1.Left == r2.Left && r1.Top == r2.Top && r1.Right == r2.Right && r1.Bottom == r2.Bottom;
        }

        // the fixture of the central clan with an external spouse having
        // own parents and a sibling (the same as in Test_PlacementAndBridges)
        private static BaseContext PrepareKinFixture(out GDMIndividualRecord root, out GDMIndividualRecord outSpouse)
        {
            var ctx = new BaseContext(null);
            GDMTree tree = ctx.Tree;

            root = CreatePerson(tree, GDMSex.svMale);
            GDMIndividualRecord wife = CreatePerson(tree, GDMSex.svFemale);
            GDMIndividualRecord child = CreatePerson(tree, GDMSex.svMale);
            CreateFamily(tree, root, wife, child);

            GDMIndividualRecord outFather = CreatePerson(tree, GDMSex.svMale);
            GDMIndividualRecord outMother = CreatePerson(tree, GDMSex.svFemale);
            outSpouse = CreatePerson(tree, GDMSex.svFemale);
            GDMIndividualRecord outSibling = CreatePerson(tree, GDMSex.svFemale);
            CreateFamily(tree, outFather, outMother, outSpouse, outSibling);

            GDMIndividualRecord grandChild = CreatePerson(tree, GDMSex.svMale);
            CreateFamily(tree, child, outSpouse, grandChild);

            return ctx;
        }

        [Test]
        public void Test_FlatModeFacade()
        {
            // the plain (no mosaic) mode is the set with the central
            // fragment only: the same facade API serves both modes
            GDMIndividualRecord root, outSpouse;
            BaseContext ctx = PrepareKinFixture(out root, out outSpouse);

            using (var central = RunModel(ctx, root, TreeChartKind.ckDescendants)) {
                using (var set = new TreeFragmentSet()) {
                    set.SetCentral(central);

                    Assert.IsTrue(set.HasComposition, "the flat mode has the composition bounds");
                    Assert.AreEqual(central, set.Central);
                    Assert.AreEqual(central.ImageWidth, set.CompositionSize.Width, "the flat size is the central size");
                    Assert.AreEqual(central.ImageHeight, set.CompositionSize.Height);
                    Assert.IsFalse(set.NeedsTick, "nothing is animated in the flat mode");

                    // the draw paths are no-ops without the satellites
                    var renderer = new TXTRenderer("unittest_fragset.txt");
                    set.Draw(renderer, ChartDrawMode.dmInteractive, new ExtPoint(0, 0),
                        ExtRect.CreateBounds(0, 0, 800, 600), false);
                    set.DrawBridges(renderer, new ExtPoint(0, 0), ExtRect.CreateBounds(0, 0, 800, 600), false);
                    Assert.IsFalse(set.Tick(), "the tick is a no-op without the animations");

                    // the unified hit-test resolves the central persons
                    TreeChartPerson rootPerson = central.FindPersonByRec(root);
                    Assert.IsNotNull(rootPerson);
                    ExtRect cardRt = rootPerson.Rect;
                    int cx = cardRt.Left + cardRt.Width / 2;
                    int cy = cardRt.Top + cardRt.Height / 2;

                    ChartHit hit = set.HitTest(cx, cy, MouseEvent.meDown, true, false);
                    Assert.IsNotNull(hit, "the central person is hit");
                    Assert.IsTrue(hit.IsCentral);
                    Assert.AreEqual(rootPerson, hit.Person);
                    Assert.AreEqual(MouseAction.Select, hit.Action);

                    hit = set.HitTest(cx, cy, MouseEvent.meUp, false, true);
                    Assert.IsNotNull(hit);
                    Assert.AreEqual(MouseAction.Properties, hit.Action, "the right button gives the full menu");

                    // the service zones above the card are resolved in the
                    // order of the old box hit-test (the expander, then the
                    // collapse, then the info); in the text renderer metrics
                    // the zones of a narrow card overlap completely (the
                    // card is 15x6 px, all three zones cover the same 16px
                    // band above it), so the point of the info zone resolves
                    // to the first match of the order
                    ExtRect infoRt = central.GetInfoRect(cardRt);
                    hit = set.HitTest(infoRt.Left + infoRt.Width / 2, infoRt.Top + infoRt.Height / 2, MouseEvent.meUp, true, false);
                    Assert.IsNotNull(hit);
                    Assert.AreEqual(rootPerson, hit.Person, "the zone hit points to the card person");
                    Assert.AreEqual(MouseAction.CollapseBranch, hit.Action, "the zone order: the collapse wins the overlap");
                    hit = set.HitTest(infoRt.Left + infoRt.Width / 2, infoRt.Top + infoRt.Height / 2, MouseEvent.meMove, false, false);
                    Assert.IsNull(hit, "the zones are the up-only actions: no hit on the move");

                    hit = set.HitTest(1000000, 1000000, MouseEvent.meDown, true, false);
                    Assert.IsNull(hit, "the empty place is not a hit");

                    // the mosaic off: dropping the satellites keeps the flat mode
                    set.ClearSatellites();
                    Assert.AreEqual(central.ImageWidth, set.CompositionSize.Width, "the flat bounds survive ClearSatellites");
                }
            }
        }

        [Test]
        public void Test_HitTestMosaic()
        {
            GDMIndividualRecord root, outSpouse;
            BaseContext ctx = PrepareKinFixture(out root, out outSpouse);

            using (var central = RunModel(ctx, root, TreeChartKind.ckDescendants)) {
                var renderer = new TXTRenderer("unittest_fragset.txt");
                using (var set = new TreeFragmentSet()) {
                    set.Rebuild(central, renderer);
                    Assert.AreEqual(1, set.Fragments.Count);

                    FragmentView frag = set.Fragments[0];
                    Assert.IsTrue(frag.Model.IsSatellite, "the satellite model is marked read-only");
                    Assert.IsFalse(central.IsSatellite, "the central model stays full");

                    // the satellite card: the read-only rules (the selection,
                    // the brief info, the limited menu; no expand/collapse)
                    TreeChartPerson satPerson = frag.Model.FindPersonByRec(outSpouse);
                    Assert.IsNotNull(satPerson);
                    ExtRect satRt = satPerson.Rect.GetOffset(frag.Placement.Left, frag.Placement.Top);
                    int sx = satRt.Left + satRt.Width / 2;
                    int sy = satRt.Top + satRt.Height / 2;

                    ChartHit hit = set.HitTest(sx, sy, MouseEvent.meDown, true, false);
                    Assert.IsNotNull(hit);
                    Assert.IsFalse(hit.IsCentral, "the satellite card is hit in the satellite fragment");
                    Assert.AreEqual(satPerson, hit.Person);
                    Assert.AreEqual(MouseAction.Select, hit.Action);

                    hit = set.HitTest(sx, sy, MouseEvent.meUp, false, true);
                    Assert.AreEqual(MouseAction.Properties, hit.Action, "the right button gives the limited menu");

                    ExtRect satInfoRt = frag.Model.GetInfoRect(satPerson.Rect);
                    int ix = frag.Placement.Left + satInfoRt.Left + satInfoRt.Width / 2;
                    int iy = frag.Placement.Top + satInfoRt.Top + satInfoRt.Height / 2;
                    hit = set.HitTest(ix, iy, MouseEvent.meUp, true, false);
                    Assert.IsNotNull(hit);
                    Assert.IsFalse(hit.IsCentral);
                    Assert.AreEqual(MouseAction.Info, hit.Action, "the info zone of the satellite card");

                    hit = set.HitTest(sx, sy, MouseEvent.meMove, false, false);
                    Assert.IsNotNull(hit);
                    Assert.AreEqual(MouseAction.None, hit.Action, "the satellites have no hover highlight");

                    // the expand/collapse zones are not resolved in the
                    // satellites: the expander zone produces no Expand
                    ExtRect satExpRt = frag.Model.GetExpanderRect(satPerson.Rect);
                    int ex = frag.Placement.Left + satExpRt.Left + satExpRt.Width / 2;
                    int ey = frag.Placement.Top + satExpRt.Top + satExpRt.Height / 2;
                    hit = set.HitTest(ex, ey, MouseEvent.meUp, true, false);
                    if (hit != null && !hit.IsCentral) {
                        Assert.AreNotEqual(MouseAction.Expand, hit.Action, "no expand in the satellite fragments");
                    }

                    // the satellite selection: the set owns it
                    set.SelectSatellite(satPerson);
                    Assert.AreEqual(satPerson, set.SatSelected);
                    Assert.IsTrue(satPerson.Selected);
                    set.ClearSatSelection();
                    Assert.IsNull(set.SatSelected);
                    Assert.IsFalse(satPerson.Selected);
                }
            }
        }

        [Test]
        public void Test_SatelliteAnimationTick()
        {
            GDMIndividualRecord root, outSpouse;
            BaseContext ctx = PrepareKinFixture(out root, out outSpouse);

            using (var central = RunModel(ctx, root, TreeChartKind.ckDescendants)) {
                var renderer = new TXTRenderer("unittest_fragset.txt");
                using (var set = new TreeFragmentSet()) {
                    set.Rebuild(central, renderer);
                    Assert.AreEqual(1, set.Fragments.Count);

                    // nothing is animated without the option
                    Assert.IsFalse(set.NeedsTick, "nothing is animated without the option");

                    central.Options.TrackMatchedSources = true;

                    // the satellites share the options of the central model
                    Assert.IsTrue(set.NeedsTick, "the tracked sources lines of the satellites are animated");

                    // the segments map is empty before the first draw
                    Assert.IsFalse(set.Tick(), "the tick skips the empty phase");

                    // the draw gathers the segments map: the satellite phase
                    // advances (the view-less models have no own timer)
                    FragmentView frag = set.Fragments[0];
                    frag.Model.Draw(ChartDrawMode.dmInteractive);
                    Assert.IsTrue(set.Tick(), "the satellite phase advances");

                    // the marching ants of the selected bridge
                    Assert.AreEqual(1, set.Bridges.Count);
                    FragmentLine bridge = set.Bridges[0];
                    LineHandle seg = bridge.Segments[0];
                    set.SelectBridge(bridge);
                    Assert.IsTrue(set.Tick(), "the selected bridge runs the ants");
                    Assert.AreEqual(seg.Distance, seg.DashOffset, "the ants run to the destination");
                    set.SelectBridge(null);
                }
            }
        }

        [Test]
        public void Test_BridgesAvoidCards()
        {
            GDMIndividualRecord root, outSpouse;
            BaseContext ctx = PrepareKinFixture(out root, out outSpouse);

            using (var central = RunModel(ctx, root, TreeChartKind.ckDescendants)) {
                var renderer = new TXTRenderer("unittest_fragset.txt");
                using (var set = new TreeFragmentSet()) {
                    set.Rebuild(central, renderer);

                    Assert.AreEqual(1, set.Fragments.Count);
                    Assert.AreEqual(1, set.Bridges.Count);
                    FragmentLine bridge = set.Bridges[0];
                    FragmentView frag = set.Fragments[0];

                    // the landing zone: the source card of the central
                    // fragment and the target card of the satellite
                    TreeChartPerson satPerson = frag.Model.FindPersonByRec(bridge.BridgeRec);
                    Assert.IsNotNull(satPerson);
                    ExtRect targetRect = satPerson.Rect.GetOffset(frag.Placement.Left, frag.Placement.Top);
                    TreeChartPerson srcPerson = central.FindPersonByRec(bridge.BridgeRec, true);
                    Assert.IsNotNull(srcPerson);

                    // the bridge segments cross no card of the target
                    // fragment (except the target card itself): the router
                    // used to wall the landing zone off and fall back to
                    // the straight line through the cards
                    int num = frag.Model.Persons.Count;
                    for (int i = 0; i < num; i++) {
                        ExtRect cardRt = frag.Model.Persons[i].Rect.GetOffset(frag.Placement.Left, frag.Placement.Top);
                        if (SameRect(cardRt, targetRect)) continue;

                        for (int j = 1; j < bridge.Segments.Count; j++) {
                            LineHandle seg = bridge.Segments[j];
                            var p1 = new ExtPoint(seg.X1, seg.Y1);
                            var p2 = new ExtPoint(seg.X2, seg.Y2);
                            Assert.IsFalse(LineRouter.IsLineIntersectingRect(p1, p2, cardRt),
                                string.Format("the bridge crosses the satellite card {0}", i));
                        }
                    }

                    // and no card of the central fragment (except the source)
                    int num2 = central.Persons.Count;
                    for (int i = 0; i < num2; i++) {
                        ExtRect cardRt = central.Persons[i].Rect;
                        if (SameRect(cardRt, srcPerson.Rect)) continue;

                        for (int j = 1; j < bridge.Segments.Count; j++) {
                            LineHandle seg = bridge.Segments[j];
                            var p1 = new ExtPoint(seg.X1, seg.Y1);
                            var p2 = new ExtPoint(seg.X2, seg.Y2);
                            Assert.IsFalse(LineRouter.IsLineIntersectingRect(p1, p2, cardRt),
                                string.Format("the bridge crosses the central card {0}", i));
                        }
                    }
                }
            }
        }
    }
}
