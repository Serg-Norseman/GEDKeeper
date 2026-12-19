/*
 *  GEDKeeper, the personal genealogical database editor.
 *  Copyright (C) 2009-2026 by Sergey V. Zhdanovskih.
 *
 *  Licensed under the GNU General Public License (GPL) v3.
 *  See LICENSE file in the project root for full license information.
 */

/*
 * Tests of the tree chart branch cut by the selected persons
 * (ChartFilter.BranchCutType.Persons) in both directions:
 * - in the descendants chart only the paths from the root to the selected
 *   persons are kept (DoDescendantsFilter);
 * - in the ancestors chart, symmetrically, only the paths from the root
 *   (descendant) up to the selected ancestors are kept (DoAncestorsFilter).
 */

using GDModel;
using GKCore.Options;
using GKTests;
using GKTests.Stubs;
using NUnit.Framework;

namespace GKCore.Charts
{
    [TestFixture]
    public class TreeChartFilterTests
    {
        public TreeChartFilterTests()
        {
            TestUtils.InitUITest();
        }

        private static GDMIndividualRecord CreatePerson(BaseContext ctx, GDMSex sex)
        {
            GDMIndividualRecord result = ctx.Tree.CreateIndividual();
            result.Sex = sex;
            return result;
        }

        [Test]
        public void Test_Ancestors_PersonsFilter()
        {
            var ctx = new BaseContext(null);

            // paternal line: FFF + FFM -> FF (+FM) -> F
            var fff = CreatePerson(ctx, GDMSex.svMale);
            var ffm = CreatePerson(ctx, GDMSex.svFemale);
            var famA = ctx.Tree.CreateFamily();
            Assert.IsTrue(famA.AddSpouse(fff));
            Assert.IsTrue(famA.AddSpouse(ffm));

            var ff = CreatePerson(ctx, GDMSex.svMale);
            Assert.IsTrue(famA.AddChild(ff));

            var fm = CreatePerson(ctx, GDMSex.svFemale);
            var famB = ctx.Tree.CreateFamily();
            Assert.IsTrue(famB.AddSpouse(ff));
            Assert.IsTrue(famB.AddSpouse(fm));

            var f = CreatePerson(ctx, GDMSex.svMale);
            Assert.IsTrue(famB.AddChild(f));

            // maternal line: GGF + GGM -> MM (+MMF) -> M
            var ggf = CreatePerson(ctx, GDMSex.svMale);
            var ggm = CreatePerson(ctx, GDMSex.svFemale);
            var famC = ctx.Tree.CreateFamily();
            Assert.IsTrue(famC.AddSpouse(ggf));
            Assert.IsTrue(famC.AddSpouse(ggm));

            var mm = CreatePerson(ctx, GDMSex.svFemale);
            Assert.IsTrue(famC.AddChild(mm));

            var mmf = CreatePerson(ctx, GDMSex.svMale);
            var famD = ctx.Tree.CreateFamily();
            Assert.IsTrue(famD.AddSpouse(mmf));
            Assert.IsTrue(famD.AddSpouse(mm));

            var m = CreatePerson(ctx, GDMSex.svFemale);
            Assert.IsTrue(famD.AddChild(m));

            // root couple
            var p = CreatePerson(ctx, GDMSex.svMale);
            var famE = ctx.Tree.CreateFamily();
            Assert.IsTrue(famE.AddSpouse(f));
            Assert.IsTrue(famE.AddSpouse(m));
            Assert.IsTrue(famE.AddChild(p));

            var baseWin = new BaseWindowStub(ctx);

            using (var model = new TreeChartModel(null)) {
                model.Base = baseWin;
                model.Options = new TreeChartOptions();
                model.SetRenderer(new TXTRenderer("unittest_treechart.txt"));

                // only the paternal grandfather and the maternal grandmother are selected:
                // the paths from the root up to them are kept, everything above is cut
                model.Filter.BranchCut = ChartFilter.BranchCutType.Persons;
                model.Filter.BranchPersons = ff.XRef + ";" + mm.XRef + ";";
                model.GenChart(p, TreeChartKind.ckAncestors);

                Assert.AreEqual(5, model.Persons.Count);

                Assert.IsNotNull(model.FindPersonByRec(p));
                Assert.IsNotNull(model.FindPersonByRec(f));
                Assert.IsNotNull(model.FindPersonByRec(m));
                Assert.IsNotNull(model.FindPersonByRec(ff));
                Assert.IsNotNull(model.FindPersonByRec(mm));

                Assert.IsNull(model.FindPersonByRec(fm));
                Assert.IsNull(model.FindPersonByRec(ffm));
                Assert.IsNull(model.FindPersonByRec(fff));
                Assert.IsNull(model.FindPersonByRec(mmf));
                Assert.IsNull(model.FindPersonByRec(ggm));
                Assert.IsNull(model.FindPersonByRec(ggf));

                var pNode = model.FindPersonByRec(p);
                var fNode = model.FindPersonByRec(f);
                var mNode = model.FindPersonByRec(m);
                var ffNode = model.FindPersonByRec(ff);
                var mmNode = model.FindPersonByRec(mm);

                Assert.AreEqual(fNode, pNode.Father);
                Assert.AreEqual(mNode, pNode.Mother);

                Assert.AreEqual(ffNode, fNode.Father);
                Assert.IsNull(fNode.Mother);
                Assert.IsNull(ffNode.Father);
                Assert.IsNull(ffNode.Mother);

                Assert.AreEqual(mmNode, mNode.Mother);
                Assert.IsNull(mNode.Father);
                Assert.IsNull(mmNode.Mother);
                Assert.IsNull(mmNode.Father);
            }
        }

        [Test]
        public void Test_Descendants_PersonsFilter()
        {
            var ctx = new BaseContext(null);

            var root = CreatePerson(ctx, GDMSex.svMale);
            var rootWife = CreatePerson(ctx, GDMSex.svFemale);
            var famA = ctx.Tree.CreateFamily();
            Assert.IsTrue(famA.AddSpouse(root));
            Assert.IsTrue(famA.AddSpouse(rootWife));

            var child1 = CreatePerson(ctx, GDMSex.svMale);
            Assert.IsTrue(famA.AddChild(child1));

            var child2 = CreatePerson(ctx, GDMSex.svFemale);
            Assert.IsTrue(famA.AddChild(child2));

            var child1Wife = CreatePerson(ctx, GDMSex.svFemale);
            var famB = ctx.Tree.CreateFamily();
            Assert.IsTrue(famB.AddSpouse(child1));
            Assert.IsTrue(famB.AddSpouse(child1Wife));

            var grandchild = CreatePerson(ctx, GDMSex.svMale);
            Assert.IsTrue(famB.AddChild(grandchild));

            var baseWin = new BaseWindowStub(ctx);

            using (var model = new TreeChartModel(null)) {
                model.Base = baseWin;
                model.Options = new TreeChartOptions();
                model.SetRenderer(new TXTRenderer("unittest_treechart.txt"));

                model.Filter.BranchCut = ChartFilter.BranchCutType.Persons;
                model.Filter.BranchPersons = grandchild.XRef + ";";
                model.GenChart(root, TreeChartKind.ckDescendants);

                // kept: the root couple, the line to the selected person and its spouse
                Assert.AreEqual(5, model.Persons.Count);

                Assert.IsNotNull(model.FindPersonByRec(root));
                Assert.IsNotNull(model.FindPersonByRec(rootWife));
                Assert.IsNotNull(model.FindPersonByRec(child1));
                Assert.IsNotNull(model.FindPersonByRec(child1Wife));
                Assert.IsNotNull(model.FindPersonByRec(grandchild));

                // the sibling branch without the selected persons is cut
                Assert.IsNull(model.FindPersonByRec(child2));
            }
        }
    }
}
