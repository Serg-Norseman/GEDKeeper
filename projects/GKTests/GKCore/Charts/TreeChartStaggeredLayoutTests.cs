/*
 *  GEDKeeper, the personal genealogical database editor.
 *  Copyright (C) 2009-2026 by Sergey V. Zhdanovskih.
 *
 *  Licensed under the GNU General Public License (GPL) v3.
 *  See LICENSE file in the project root for full license information.
 */

/*
 * Specialized tests for the staggered ("chessboard") layout of the descendants
 * children row (DescStaggeredLayout, used by TreesAlbumExporter only): the
 * children odd by count (1st, 3rd, ...) are packed tightly in the first row,
 * as usual; the children even by count (2nd, 4th, ...) are moved down by the
 * height of the generation, each one into the gap between the adjacent cards
 * of the first row, so their connector lines pass between the first-row
 * children. The chart gets about a half of the width for the price of one
 * extra row of height.
 */

using System;
using BSLib;
using GDModel;
using GDModel.Providers.GEDCOM;
using GKCore.Options;
using GKTests;
using GKTests.Stubs;
using NSubstitute;
using NUnit.Framework;

namespace GKCore.Charts
{
    [TestFixture]
    public class TreeChartStaggeredLayoutTests
    {
        public TreeChartStaggeredLayoutTests()
        {
            TestUtils.InitUITest();
        }

        private static GDMIndividualRecord CreatePerson(GDMTree tree, GDMSex sex, string name, string patronymic, string surname)
        {
            GDMIndividualRecord result = tree.CreateIndividual();
            result.Sex = sex;
            var persName = new GDMPersonalName();
            GKUtils.SetNameParts(persName, surname, name, patronymic);
            result.AddPersonalName(persName);
            return result;
        }

        private static void AssertStaggeredChildren(TreeChartPerson holder, int childrenCount)
        {
            Assert.AreEqual(childrenCount, holder.GetChildsCount());

            int aCount = (childrenCount + 1) / 2;
            int bCount = childrenCount - aCount;

            var rowA = new TreeChartPerson[aCount];
            var rowB = new TreeChartPerson[bCount];
            int maxAHeight = 0;
            for (int i = 0; i < childrenCount; i++) {
                TreeChartPerson child = holder.GetChild(i);
                if (i % 2 == 0) {
                    rowA[i / 2] = child;
                    maxAHeight = Math.Max(maxAHeight, child.Height);
                } else {
                    rowB[i / 2] = child;
                }
            }

            // the first row keeps the usual single line
            for (int j = 1; j < aCount; j++) {
                Assert.AreEqual(rowA[0].PtY, rowA[j].PtY);
            }

            // the second row is uniform and lowered by the height of the generation
            // relative to the tallest card of the first row
            for (int i = 0; i < bCount; i++) {
                Assert.AreEqual(rowB[0].PtY, rowB[i].PtY);
                Assert.Greater(rowB[i].PtY, rowA[0].PtY);
                Assert.GreaterOrEqual(rowB[i].PtY, rowA[0].PtY + maxAHeight + 1);
            }

            // the horizontal order of all children is preserved
            for (int i = 1; i < childrenCount; i++) {
                Assert.Less(holder.GetChild(i - 1).PtX, holder.GetChild(i).PtX);
            }

            // the even-by-count children sit in the gaps between the adjacent
            // first-row cards; the last one without a gap is packed after the
            // last first-row card; the rows do not overlap
            for (int i = 0; i < bCount; i++) {
                TreeChartPerson evenChild = rowB[i];
                if (i < aCount - 1) {
                    Assert.Greater(evenChild.PtX, rowA[i].Rect.Right);
                    Assert.Less(evenChild.PtX, rowA[i + 1].Rect.Left);
                } else {
                    Assert.Greater(evenChild.Rect.Left, rowA[aCount - 1].Rect.Right);
                }
                for (int j = 0; j < aCount; j++) {
                    Assert.IsFalse(evenChild.Rect.IntersectsWith(rowA[j].Rect));
                }
            }
        }

        private static void SetBirth(GDMIndividualRecord rec, int year)
        {
            var evt = rec.AddEvent(new GDMIndividualEvent((int)GEDCOMTagType.BIRT, string.Empty));
            evt.Date.ParseString(string.Format("01 JAN {0}", year));
        }

        private static BaseContext CreateFamilyBase(int childrenCount, bool withBirthDates, out GDMIndividualRecord patriarch, out GDMIndividualRecord wife)
        {
            var ctx = new BaseContext(null);

            patriarch = CreatePerson(ctx.Tree, GDMSex.svMale, "Иван", "Петрович", "Иванов");
            wife = CreatePerson(ctx.Tree, GDMSex.svFemale, "Анна", "Николаевна", "Петрова");

            var fam = ctx.Tree.CreateFamily();
            Assert.IsTrue(fam.AddSpouse(patriarch));
            Assert.IsTrue(fam.AddSpouse(wife));

            string[] names = { "Александр", "Мария", "Владимир", "Ольга", "Николай", "Софья", "Анастасия", "Константин" };
            for (int i = 0; i < childrenCount; i++) {
                bool male = (i % 2 == 0);
                var child = CreatePerson(
                    ctx.Tree,
                    male ? GDMSex.svMale : GDMSex.svFemale,
                    names[i],
                    male ? "Иванович" : "Ивановна",
                    male ? "Иванов" : "Иванова");
                Assert.IsTrue(fam.AddChild(child));

                if (withBirthDates) {
                    SetBirth(patriarch, 1900);
                    SetBirth(wife, 1905);
                    SetBirth(child, 1930 + i);
                }
            }

            return ctx;
        }

        [Test]
        public void Test_Staggered_SixChildren_TwoRows()
        {
            GDMIndividualRecord patriarch, wife;
            BaseContext ctx = CreateFamilyBase(6, false, out patriarch, out wife);

            var baseWin = new BaseWindowStub(ctx);

            ExtSize sizeStag;
            ExtSize sizeNorm;

            using (var model = new TreeChartModel(null)) {
                model.Base = baseWin;
                model.Options = new TreeChartOptions();
                model.Options.DescStaggeredLayout = true;
                model.SetRenderer(new TXTRenderer("unittest_treechart.txt"));

                model.GenChart(patriarch, TreeChartKind.ckDescendants);
                model.RecalcChart();

                // the children are attached to the spouse node
                TreeChartPerson wifeNode = model.FindPersonByRec(wife);
                Assert.IsNotNull(wifeNode);

                AssertStaggeredChildren(wifeNode, 6);

                foreach (TreeChartPerson person in model.Persons) {
                    Assert.IsTrue(person.IsVisible);
                }

                sizeStag = model.ImageSize;
                Assert.Greater(sizeStag.Width, 0);
                Assert.Greater(sizeStag.Height, 0);
            }

            // without the flag: all the children in one row
            using (var model = new TreeChartModel(null)) {
                model.Base = baseWin;
                model.Options = new TreeChartOptions();
                model.SetRenderer(new TXTRenderer("unittest_treechart.txt"));

                model.GenChart(patriarch, TreeChartKind.ckDescendants);
                model.RecalcChart();

                TreeChartPerson wifeNode = model.FindPersonByRec(wife);
                Assert.IsNotNull(wifeNode);
                Assert.AreEqual(6, wifeNode.GetChildsCount());

                for (int i = 1; i < 6; i++) {
                    Assert.AreEqual(wifeNode.GetChild(0).PtY, wifeNode.GetChild(i).PtY);
                }

                sizeNorm = model.ImageSize;
            }

            // the stagger narrows the chart for the price of one extra row
            Assert.Less(sizeStag.Width, sizeNorm.Width);
            Assert.Greater(sizeStag.Height, sizeNorm.Height);
        }

        [Test]
        public void Test_Staggered_FewChildren_KeepsUsualLayout()
        {
            // two children are not enough for the stagger: the layout must be
            // identical to the usual one
            GDMIndividualRecord patriarch, wife;
            BaseContext ctx = CreateFamilyBase(2, false, out patriarch, out wife);

            var baseWin = new BaseWindowStub(ctx);

            int[] ptXOff = new int[2];
            int[] ptYOff = new int[2];

            using (var model = new TreeChartModel(null)) {
                model.Base = baseWin;
                model.Options = new TreeChartOptions();
                model.SetRenderer(new TXTRenderer("unittest_treechart.txt"));

                model.GenChart(patriarch, TreeChartKind.ckDescendants);
                model.RecalcChart();

                TreeChartPerson wifeNode = model.FindPersonByRec(wife);
                Assert.IsNotNull(wifeNode);
                Assert.AreEqual(2, wifeNode.GetChildsCount());

                for (int i = 0; i < 2; i++) {
                    ptXOff[i] = wifeNode.GetChild(i).PtX;
                    ptYOff[i] = wifeNode.GetChild(i).PtY;
                }
            }

            using (var model = new TreeChartModel(null)) {
                model.Base = baseWin;
                model.Options = new TreeChartOptions();
                model.Options.DescStaggeredLayout = true;
                model.SetRenderer(new TXTRenderer("unittest_treechart.txt"));

                model.GenChart(patriarch, TreeChartKind.ckDescendants);
                model.RecalcChart();

                TreeChartPerson wifeNode = model.FindPersonByRec(wife);
                Assert.IsNotNull(wifeNode);
                Assert.AreEqual(2, wifeNode.GetChildsCount());

                for (int i = 0; i < 2; i++) {
                    Assert.AreEqual(ptXOff[i], wifeNode.GetChild(i).PtX);
                    Assert.AreEqual(ptYOff[i], wifeNode.GetChild(i).PtY);
                }
            }
        }

        [Test]
        public void Test_Staggered_TwoFamilies()
        {
            // the children of each marriage are laid out independently
            var ctx = new BaseContext(null);

            var patriarch = CreatePerson(ctx.Tree, GDMSex.svMale, "Иван", "Петрович", "Иванов");
            var wife1 = CreatePerson(ctx.Tree, GDMSex.svFemale, "Анна", "Николаевна", "Петрова");
            var wife2 = CreatePerson(ctx.Tree, GDMSex.svFemale, "Мария", "Семёновна", "Сидорова");

            var fam1 = ctx.Tree.CreateFamily();
            Assert.IsTrue(fam1.AddSpouse(patriarch));
            Assert.IsTrue(fam1.AddSpouse(wife1));
            var fam2 = ctx.Tree.CreateFamily();
            Assert.IsTrue(fam2.AddSpouse(patriarch));
            Assert.IsTrue(fam2.AddSpouse(wife2));

            string[][] names = {
                new string[] { "Александр", "Мария", "Владимир", "Ольга" },
                new string[] { "Анастасия", "Константин", "Елизавета", "Всеволод" }
            };

            for (int i = 0; i < 4; i++) {
                var child = CreatePerson(ctx.Tree, GDMSex.svMale, names[0][i], "Иванович", "Иванов");
                Assert.IsTrue(fam1.AddChild(child));
            }
            for (int i = 0; i < 4; i++) {
                var child = CreatePerson(ctx.Tree, GDMSex.svMale, names[1][i], "Иванович", "Иванов");
                Assert.IsTrue(fam2.AddChild(child));
            }

            var baseWin = new BaseWindowStub(ctx);

            using (var model = new TreeChartModel(null)) {
                model.Base = baseWin;
                model.Options = new TreeChartOptions();
                model.Options.DescStaggeredLayout = true;
                model.SetRenderer(new TXTRenderer("unittest_treechart.txt"));

                model.GenChart(patriarch, TreeChartKind.ckDescendants);
                model.RecalcChart();

                TreeChartPerson wifeNode1 = model.FindPersonByRec(wife1);
                TreeChartPerson wifeNode2 = model.FindPersonByRec(wife2);
                Assert.IsNotNull(wifeNode1);
                Assert.IsNotNull(wifeNode2);

                AssertStaggeredChildren(wifeNode1, 4);
                AssertStaggeredChildren(wifeNode2, 4);
            }
        }

        [Test]
        public void Test_Staggered_BandShiftedPastCenter_Draws()
        {
            // a patriarch with two marriages: the second family's couple sits inside
            // the first family's children band, so the second band is shifted right
            // of the family center by the branch left bound (the right edge of the
            // first band). In this configuration the first child of the second
            // family appears right of the bus center (cx); the connector comb must
            // not rely on the "first child is left of cx" invariant.
            var ctx = new BaseContext(null);

            var patriarch = CreatePerson(ctx.Tree, GDMSex.svMale, "Иван", "Петрович", "Иванов");
            var wife1 = CreatePerson(ctx.Tree, GDMSex.svFemale, "Анна", "Николаевна", "Петрова");
            var wife2 = CreatePerson(ctx.Tree, GDMSex.svFemale, "Мария", "Семёновна", "Сидорова");

            var fam1 = ctx.Tree.CreateFamily();
            Assert.IsTrue(fam1.AddSpouse(patriarch));
            Assert.IsTrue(fam1.AddSpouse(wife1));
            var fam2 = ctx.Tree.CreateFamily();
            Assert.IsTrue(fam2.AddSpouse(patriarch));
            Assert.IsTrue(fam2.AddSpouse(wife2));

            // the wide first-family band overlaps the second family's couple position
            string longName = "Всеволод-Аркадий Пржемыслович Забелинский-Шувалов";
            for (int i = 0; i < 8; i++) {
                var child = CreatePerson(ctx.Tree, GDMSex.svMale, longName, "Иванович", "Иванов");
                Assert.IsTrue(fam1.AddChild(child));
            }

            for (int i = 0; i < 3; i++) {
                var child = CreatePerson(ctx.Tree, GDMSex.svMale, "Пётр", "Иванович", "Иванов");
                Assert.IsTrue(fam2.AddChild(child));
            }

            var baseWin = new BaseWindowStub(ctx);

            using (var model = new TreeChartModel(Substitute.For<ITreeChart>())) {
                model.Base = baseWin;
                model.Options = new TreeChartOptions();
                model.Options.DescStaggeredLayout = true;

                var txt = new TXTRenderer();
                model.SetRenderer(txt);

                model.GenChart(patriarch, TreeChartKind.ckDescendants);
                model.RecalcChart();

                TreeChartPerson wifeNode1 = model.FindPersonByRec(wife1);
                TreeChartPerson wifeNode2 = model.FindPersonByRec(wife2);
                Assert.IsNotNull(wifeNode1);
                Assert.IsNotNull(wifeNode2);

                AssertStaggeredChildren(wifeNode1, 8);
                AssertStaggeredChildren(wifeNode2, 3);

                // the real drawing pipeline must survive the shifted band
                txt.SetViewBox(model.ImageWidth, model.ImageHeight);
                txt.BeginDrawing();
                try {
                    model.PrepareDraw(ChartDrawMode.dmStatic);
                    model.Draw(ChartDrawMode.dmStatic);
                } finally {
                    txt.EndDrawing();
                }

                Assert.Greater(txt.GetLines().Length, 0);
            }
        }

        [Test]
        public void Test_Staggered_DrawSmoke()
        {
            // the real drawing pipeline with the staggered routing of the
            // connector lines (the comb, per-child verticals) and the parent
            // ages anchored along the staggered children's own vertical lines
            GDMIndividualRecord patriarch, wife;
            BaseContext ctx = CreateFamilyBase(6, true, out patriarch, out wife);

            var baseWin = new BaseWindowStub(ctx);

            using (var model = new TreeChartModel(Substitute.For<ITreeChart>())) {
                model.Base = baseWin;
                model.Options = new TreeChartOptions();
                model.Options.DescStaggeredLayout = true;
                model.Options.ParentAges = true;

                var txt = new TXTRenderer();
                model.SetRenderer(txt);

                model.GenChart(patriarch, TreeChartKind.ckDescendants);
                model.RecalcChart();

                txt.SetViewBox(model.ImageWidth, model.ImageHeight);
                txt.BeginDrawing();
                try {
                    model.PrepareDraw(ChartDrawMode.dmStatic);
                    model.Draw(ChartDrawMode.dmStatic);
                } finally {
                    txt.EndDrawing();
                }

                Assert.Greater(txt.GetLines().Length, 0);
            }
        }
    }
}
