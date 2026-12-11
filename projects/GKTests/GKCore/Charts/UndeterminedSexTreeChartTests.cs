/*
 *  GEDKeeper, the personal genealogical database editor.
 *  Copyright (C) 2009-2026 by Sergey V. Zhdanovskih.
 *
 *  Licensed under the GNU General Public License (GPL) v3.
 *  See LICENSE file in the project root for full license information.
 */

/*
 * Specialized tests for one research problem: continuing the descendants tree
 * through a person of undetermined sex (svUnknown) with known parents
 * and children, but without a spouse record. The companion class of the data level
 * is UndeterminedSexFamilyTests; here the same chain is checked at the level of
 * TreeChartModel (walk) and DefTreeLayout (layout):
 * 1. A family of a person of undetermined sex without a spouse record lets the
 *    descendants walk continue; children are attached directly to the person,
 *    the layout places them by the single-parent pattern.
 * 2. A couple "undetermined person + known-sex spouse" keeps the strict mode:
 *    such a family is not laid out yet (deferred task, requires additional
 *    layout rules for the placement side).
 */

using GDModel;
using GKCore.Options;
using GKTests;
using GKTests.Stubs;
using NSubstitute;
using NUnit.Framework;

namespace GKCore.Charts
{
    [TestFixture]
    public class UndeterminedSexTreeChartTests
    {
        public UndeterminedSexTreeChartTests()
        {
            TestUtils.InitUITest();
        }

        private static GDMIndividualRecord CreatePerson(GDMTree tree, GDMSex sex)
        {
            GDMIndividualRecord result = tree.CreateIndividual();
            result.Sex = sex;
            return result;
        }

        private static void SetName(GDMIndividualRecord rec, string name, string patronymic, string surname)
        {
            var persName = new GDMPersonalName();
            GKUtils.SetNameParts(persName, surname, name, patronymic);
            rec.AddPersonalName(persName);
        }

        [Test]
        public void Test_Descendants_ThroughUndeterminedSex()
        {
            // the research chain: grandfather (male, no wife record) -> child of
            // undetermined sex with an own family without a spouse -> grandchild
            var ctx = new BaseContext(null);

            var grandfather = CreatePerson(ctx.Tree, GDMSex.svMale);
            var parentsFam = ctx.Tree.CreateFamily();
            Assert.IsTrue(parentsFam.AddSpouse(grandfather));

            var unkJr = CreatePerson(ctx.Tree, GDMSex.svUnknown);
            Assert.IsTrue(parentsFam.AddChild(unkJr));

            var ownFam = ctx.Tree.CreateFamily();
            Assert.IsTrue(ownFam.AddSpouse(unkJr));

            var grandchild = CreatePerson(ctx.Tree, GDMSex.svMale);
            Assert.IsTrue(ownFam.AddChild(grandchild));

            var baseWin = new BaseWindowStub(ctx);

            using (var model = new TreeChartModel(null)) {
                model.Base = baseWin;
                model.Options = new TreeChartOptions();
                model.Options.HideUnknownSpouses = true;
                model.SetRenderer(new TXTRenderer("unittest_treechart.txt"));

                model.GenChart(grandfather, TreeChartKind.ckDescendants);
                model.RecalcChart();

                // the walk passes through the undetermined person
                Assert.AreEqual(grandfather, model.Root.Rec);
                Assert.AreEqual(3, model.Persons.Count);

                TreeChartPerson unkPerson = model.FindPersonByRec(unkJr);
                Assert.IsNotNull(unkPerson);
                Assert.AreEqual(0, unkPerson.GetSpousesCount());
                Assert.AreEqual(1, unkPerson.GetChildsCount());

                // previously the grandchild subtree was missing entirely
                TreeChartPerson grandPerson = model.FindPersonByRec(grandchild);
                Assert.IsNotNull(grandPerson);
                Assert.AreEqual(unkPerson, grandPerson.Father);
                Assert.IsNull(grandPerson.Mother);
                Assert.IsTrue(grandPerson.HasFlag(PersonFlag.pfDescByFather));
                Assert.AreEqual(2, grandPerson.Generation);

                // the layout places all three persons on distinct generation rows
                Assert.IsTrue(model.Root.IsVisible);
                Assert.IsTrue(unkPerson.IsVisible);
                Assert.IsTrue(grandPerson.IsVisible);
                Assert.Greater(unkPerson.PtY, model.Root.PtY);
                Assert.Greater(grandPerson.PtY, unkPerson.PtY);
                Assert.Greater(model.ImageWidth, 0);
                Assert.Greater(model.ImageHeight, 0);
            }
        }

        [Test]
        public void Test_UndeterminedSex_WithKnownSpouse_KeepsStrictMode()
        {
            // the couple "undetermined person + known-sex wife" is creatable on the
            // data level (free-slot logic), but the descendants walk keeps the strict
            // mode: the family is not traversed until layout rules for the placement
            // side are defined
            var ctx = new BaseContext(null);

            var grandfather = CreatePerson(ctx.Tree, GDMSex.svMale);
            var parentsFam = ctx.Tree.CreateFamily();
            Assert.IsTrue(parentsFam.AddSpouse(grandfather));

            var unkJr = CreatePerson(ctx.Tree, GDMSex.svUnknown);
            Assert.IsTrue(parentsFam.AddChild(unkJr));

            var ownFam = ctx.Tree.CreateFamily();
            Assert.IsTrue(ownFam.AddSpouse(unkJr)); // HUSB slot
            var wife = CreatePerson(ctx.Tree, GDMSex.svFemale);
            Assert.IsTrue(ownFam.AddSpouse(wife)); // WIFE slot

            var grandchild = CreatePerson(ctx.Tree, GDMSex.svMale);
            Assert.IsTrue(ownFam.AddChild(grandchild));

            var baseWin = new BaseWindowStub(ctx);

            using (var model = new TreeChartModel(null)) {
                model.Base = baseWin;
                model.Options = new TreeChartOptions();
                model.Options.HideUnknownSpouses = true;
                model.SetRenderer(new TXTRenderer("unittest_treechart.txt"));

                model.GenChart(grandfather, TreeChartKind.ckDescendants);
                model.RecalcChart();

                // the undetermined person is shown, the own family is not traversed
                Assert.AreEqual(2, model.Persons.Count);

                TreeChartPerson unkPerson = model.FindPersonByRec(unkJr);
                Assert.IsNotNull(unkPerson);
                Assert.AreEqual(0, unkPerson.GetChildsCount());

                Assert.IsNull(model.FindPersonByRec(grandchild));
            }
        }

        [Test]
        public void Test_Descendants_GoldenRender()
        {
            // the same research chain rendered in text mode (TXTRenderer) and
            // compared with the golden reference picture embedded below; this
            // covers the real drawing pipeline (cards, box-drawing links, the
            // branch continuation through the undetermined-sex person)
            var ctx = new BaseContext(null);

            var grandfather = CreatePerson(ctx.Tree, GDMSex.svMale);
            SetName(grandfather, "Иван", "Петрович", "Иванов");

            var parentsFam = ctx.Tree.CreateFamily();
            Assert.IsTrue(parentsFam.AddSpouse(grandfather));

            var unkJr = CreatePerson(ctx.Tree, GDMSex.svUnknown);
            SetName(unkJr, "~", "~", "~");
            Assert.IsTrue(parentsFam.AddChild(unkJr));

            var ownFam = ctx.Tree.CreateFamily();
            Assert.IsTrue(ownFam.AddSpouse(unkJr));

            var grandchild = CreatePerson(ctx.Tree, GDMSex.svMale);
            SetName(grandchild, "Александр", "~", "Иванов");
            Assert.IsTrue(ownFam.AddChild(grandchild));

            var baseWin = new BaseWindowStub(ctx);

            using (var model = new TreeChartModel(Substitute.For<ITreeChart>())) {
                model.Base = baseWin;
                model.Options = new TreeChartOptions();
                model.Options.HideUnknownSpouses = true;

                var txt = new TXTRenderer();
                model.SetRenderer(txt);

                model.GenChart(grandfather, TreeChartKind.ckDescendants);
                model.RecalcChart();

                txt.SetViewBox(model.ImageWidth, model.ImageHeight);
                txt.BeginDrawing();
                try {
                    model.PrepareDraw(ChartDrawMode.dmStatic);
                    model.Draw(ChartDrawMode.dmStatic);
                } finally {
                    txt.EndDrawing();
                }

                TestUtils.AssertGoldenText(txt.GetLines(), GoldenTreePicture);
            }
        }

        // frozen from the first verified run; the vertical gaps are the real
        // non-graphics mode distances (one child per level in this chain)
        private const string GoldenTreePicture =
            @"
 ┌────────┐
 │ Иванов │
 │  Иван  │
 │Петрович│
 │ [ ? ]  │
 └────────┘
      │
      │
      │
      │
      │
      │
      │
      │
      │
   ┌─────┐
   │  ~  │
   │  ~  │
   │  ~  │
   │[ ? ]│
   └─────┘
      │
      │
      │
      │
      │
      │
      │
      │
      │
 ┌─────────┐
 │ Иванов  │
 │Александр│
 │    ~    │
 │  [ ? ]  │
 └─────────┘";
    }
}
