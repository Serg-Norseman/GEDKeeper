/*
 *  GEDKeeper, the personal genealogical database editor.
 *  Copyright (C) 2009-2026 by Sergey V. Zhdanovskih.
 *
 *  Licensed under the GNU General Public License (GPL) v3.
 *  See LICENSE file in the project root for full license information.
 */

/*
 * Tests of the off-center fragment candidates for the composed tree mode:
 * the bridge collection from the invisible-continuation flags of the central
 * model, the grouping of bridges by the database components, and the fast
 * blood-only determination of the common link (TreeTools.FindCommonLink).
 */

using System;
using System.Collections.Generic;
using GDModel;
using GKCore.Options;
using GKCore.Tools;
using GKTests;
using GKTests.Stubs;
using NUnit.Framework;

namespace GKCore.Charts
{
    [TestFixture]
    public class FragmentBuilderTests
    {
        public FragmentBuilderTests()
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
            model.SetRenderer(new TXTRenderer("unittest_fragbuilder.txt"));
            model.GenChart(root, kind);
            return model;
        }

        #region TreeTools.FindCommonLink

        [Test]
        public void Test_CommonLink_Single()
        {
            var ctx = new BaseContext(null);
            GDMTree tree = ctx.Tree;
            GDMIndividualRecord p = CreatePerson(tree, GDMSex.svMale);

            CommonLinkKind linkKind;
            GDMIndividualRecord anchor = TreeTools.FindCommonLink(tree, new List<GDMIndividualRecord>() { p }, out linkKind);

            Assert.AreEqual(CommonLinkKind.Single, linkKind);
            Assert.AreEqual(p, anchor);
        }

        [Test]
        public void Test_CommonLink_CommonAncestor()
        {
            var ctx = new BaseContext(null);
            GDMTree tree = ctx.Tree;

            // grandparents -> two siblings -> a child of the first sibling
            GDMIndividualRecord gFather = CreatePerson(tree, GDMSex.svMale);
            GDMIndividualRecord gMother = CreatePerson(tree, GDMSex.svFemale);
            GDMIndividualRecord p1 = CreatePerson(tree, GDMSex.svMale);
            GDMIndividualRecord p2 = CreatePerson(tree, GDMSex.svFemale);
            CreateFamily(tree, gFather, gMother, p1, p2);
            GDMIndividualRecord child = CreatePerson(tree, GDMSex.svMale);
            CreateFamily(tree, p1, null, child);

            // siblings share the parents: the nearest common ancestors are
            // the parents themselves (not the grandparents)
            CommonLinkKind linkKind;
            GDMIndividualRecord anchor = TreeTools.FindCommonLink(tree, new List<GDMIndividualRecord>() { p1, p2 }, out linkKind);
            Assert.AreEqual(CommonLinkKind.CommonAncestor, linkKind);
            Assert.AreEqual(gFather, anchor, "equal clan sizes, the XRef order breaks the tie");

            // a sibling and a nephew are not ancestor-related to each other:
            // their nearest common ancestor is still the grandparent
            anchor = TreeTools.FindCommonLink(tree, new List<GDMIndividualRecord>() { child, p2 }, out linkKind);
            Assert.AreEqual(CommonLinkKind.CommonAncestor, linkKind);
            Assert.AreEqual(gFather, anchor);
        }

        [Test]
        public void Test_CommonLink_CommonDescendant()
        {
            var ctx = new BaseContext(null);
            GDMTree tree = ctx.Tree;

            // two patriarchs; their descendants marry; the join point is
            // the child of the marriage
            GDMIndividualRecord patA = CreatePerson(tree, GDMSex.svMale);
            GDMIndividualRecord patB = CreatePerson(tree, GDMSex.svMale);
            GDMIndividualRecord descA = CreatePerson(tree, GDMSex.svFemale);
            GDMIndividualRecord descB = CreatePerson(tree, GDMSex.svMale);
            CreateFamily(tree, patA, null, descA);
            CreateFamily(tree, patB, null, descB);

            GDMIndividualRecord join = CreatePerson(tree, GDMSex.svMale);
            CreateFamily(tree, descB, descA, join);

            GDMIndividualRecord grandChild = CreatePerson(tree, GDMSex.svMale);
            CreateFamily(tree, join, null, grandChild);

            // the two patriarchs have no common ancestor: their lines join
            // at the marriage child
            CommonLinkKind linkKind;
            GDMIndividualRecord anchor = TreeTools.FindCommonLink(tree, new List<GDMIndividualRecord>() { patA, patB }, out linkKind);
            Assert.AreEqual(CommonLinkKind.CommonDescendant, linkKind);
            Assert.AreEqual(join, anchor, "the join child, not its own descendant");
        }

        [Test]
        public void Test_CommonLink_None()
        {
            var ctx = new BaseContext(null);
            GDMTree tree = ctx.Tree;
            GDMIndividualRecord x = CreatePerson(tree, GDMSex.svMale);
            GDMIndividualRecord y = CreatePerson(tree, GDMSex.svFemale);

            CommonLinkKind linkKind;
            GDMIndividualRecord anchor = TreeTools.FindCommonLink(tree, new List<GDMIndividualRecord>() { x, y }, out linkKind);

            Assert.AreEqual(CommonLinkKind.None, linkKind);
            Assert.IsNull(anchor);
        }

        [Test]
        public void Test_CommonLink_CycleSafety()
        {
            var ctx = new BaseContext(null);
            GDMTree tree = ctx.Tree;

            // erroneous data: a family where the ancestor is at the same time
            // the descendant of its own child line
            GDMIndividualRecord a = CreatePerson(tree, GDMSex.svMale);
            GDMIndividualRecord b = CreatePerson(tree, GDMSex.svFemale);
            GDMIndividualRecord c = CreatePerson(tree, GDMSex.svMale);
            GDMIndividualRecord d = CreatePerson(tree, GDMSex.svFemale);
            GDMIndividualRecord e = CreatePerson(tree, GDMSex.svMale);
            CreateFamily(tree, a, b, c);
            CreateFamily(tree, c, d, e);
            // the cycle: e becomes a child of the grandparent family
            CreateFamily(tree, a, b, c, e);

            CommonLinkKind linkKind;
            GDMIndividualRecord anchor = TreeTools.FindCommonLink(tree, new List<GDMIndividualRecord>() { c, e }, out linkKind);

            // no hang: the in-cycle nodes are cut by the guard
            Assert.AreEqual(CommonLinkKind.CommonAncestor, linkKind);
            Assert.IsNotNull(anchor);
        }

        #endregion

        #region FragmentBuilder.CollectFragments

        [Test]
        public void Test_Fragments_ExternalKinClan()
        {
            var ctx = new BaseContext(null);
            GDMTree tree = ctx.Tree;

            // the central clan: root -> child -> grandchild; the child is
            // married to an external spouse with own parents and a sibling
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

            using (var model = RunModel(ctx, root, TreeChartKind.ckDescendants)) {
                var fragments = FragmentBuilder.CollectFragments(model);

                Assert.AreEqual(1, fragments.Count, "the external kin clan is one fragment");
                var frag = fragments[0];
                Assert.AreEqual(outSpouse, frag.AnchorRec, "a single bridge is its own anchor");
                Assert.AreEqual(CommonLinkKind.Single, frag.LinkKind);
                Assert.AreEqual(TreeChartKind.ckAncestors, frag.ChartKind, "the external clan is looked at upwards");
                Assert.AreEqual(1, frag.Bridges.Count);

                // the content: the external clan without the shown persons
                Assert.AreEqual(3, frag.Persons.Count);
                CollectionAssert.Contains(frag.Persons, outFather);
                CollectionAssert.Contains(frag.Persons, outMother);
                CollectionAssert.Contains(frag.Persons, outSibling);
                CollectionAssert.DoesNotContain(frag.Persons, root);
                CollectionAssert.DoesNotContain(frag.Persons, child);
            }
        }

        [Test]
        public void Test_Fragments_UnrelatedExternalKin()
        {
            var ctx = new BaseContext(null);
            GDMTree tree = ctx.Tree;

            // the central clan with three unrelated external spouses (each
            // with own parents); their clans are not blood-related, so the
            // blood-only walk keeps three separate fragments (the spouse
            // links of twmAll glued them into one giant component)
            GDMIndividualRecord root = CreatePerson(tree, GDMSex.svMale);
            GDMIndividualRecord wife = CreatePerson(tree, GDMSex.svFemale);

            GDMIndividualRecord[] spouses = new GDMIndividualRecord[3];
            GDMIndividualRecord[] fathers = new GDMIndividualRecord[3];
            GDMIndividualRecord[] mothers = new GDMIndividualRecord[3];

            GDMIndividualRecord[] children = new GDMIndividualRecord[3];
            for (int i = 0; i < 3; i++) {
                children[i] = CreatePerson(tree, GDMSex.svMale);
            }
            CreateFamily(tree, root, wife, children[0], children[1], children[2]);

            for (int i = 0; i < 3; i++) {
                fathers[i] = CreatePerson(tree, GDMSex.svMale);
                mothers[i] = CreatePerson(tree, GDMSex.svFemale);
                spouses[i] = CreatePerson(tree, GDMSex.svFemale);
                CreateFamily(tree, fathers[i], mothers[i], spouses[i]);

                GDMIndividualRecord grandChild = CreatePerson(tree, GDMSex.svMale);
                CreateFamily(tree, children[i], spouses[i], grandChild);
            }

            using (var model = RunModel(ctx, root, TreeChartKind.ckDescendants)) {
                var fragments = FragmentBuilder.CollectFragments(model);

                Assert.AreEqual(3, fragments.Count, "each unrelated external clan is its own fragment");
                for (int i = 0; i < 3; i++) {
                    FragmentCandidate frag = null;
                    for (int k = 0; k < fragments.Count; k++) {
                        if (fragments[k].AnchorRec == spouses[i]) { frag = fragments[k]; break; }
                    }

                    Assert.IsNotNull(frag, "the spouse " + i.ToString() + " is its own anchor");
                    Assert.AreEqual(CommonLinkKind.Single, frag.LinkKind);
                    Assert.AreEqual(TreeChartKind.ckAncestors, frag.ChartKind);
                    Assert.AreEqual(1, frag.Bridges.Count, "one bridge per unrelated clan");
                    Assert.AreEqual(2, frag.Persons.Count, "the fragment content is the own parents");
                    CollectionAssert.Contains(frag.Persons, fathers[i]);
                    CollectionAssert.Contains(frag.Persons, mothers[i]);
                }
            }
        }

        [Test]
        public void Test_Fragments_SelfLoopFiltered()
        {
            var ctx = new BaseContext(null);
            GDMTree tree = ctx.Tree;

            // the external spouse without own parents and other families:
            // nothing exists behind the person, no bridge
            GDMIndividualRecord root = CreatePerson(tree, GDMSex.svMale);
            GDMIndividualRecord child = CreatePerson(tree, GDMSex.svMale);
            CreateFamily(tree, root, null, child);

            GDMIndividualRecord outSpouse = CreatePerson(tree, GDMSex.svFemale);
            GDMIndividualRecord grandChild = CreatePerson(tree, GDMSex.svMale);
            CreateFamily(tree, child, outSpouse, grandChild);

            using (var model = RunModel(ctx, root, TreeChartKind.ckDescendants)) {
                var fragments = FragmentBuilder.CollectFragments(model);
                Assert.AreEqual(0, fragments.Count, "a returning marriage into the shown clan is a self-loop");
            }
        }

        [Test]
        public void Test_Fragments_ClanContinuationBehindCut()
        {
            var ctx = new BaseContext(null);
            GDMTree tree = ctx.Tree;

            // grandparents with two sons; the root goes through the first one;
            // the ancestors walk stops at the parents (depth limit), so the
            // uncle and the grandparents are invisible
            GDMIndividualRecord gFather = CreatePerson(tree, GDMSex.svMale);
            GDMIndividualRecord gMother = CreatePerson(tree, GDMSex.svFemale);
            GDMIndividualRecord father = CreatePerson(tree, GDMSex.svMale);
            GDMIndividualRecord uncle = CreatePerson(tree, GDMSex.svMale);
            CreateFamily(tree, gFather, gMother, father, uncle);

            GDMIndividualRecord mother = CreatePerson(tree, GDMSex.svFemale);
            GDMIndividualRecord root = CreatePerson(tree, GDMSex.svMale);
            CreateFamily(tree, father, mother, root);

            var baseWin = new BaseWindowStub(ctx);
            using (var model = new TreeChartModel(null)) {
                model.Base = baseWin;
                model.Options = new TreeChartOptions();
                model.SetRenderer(new TXTRenderer("unittest_fragbuilder.txt"));
                model.DepthLimitAncestors = 1;
                model.GenChart(root, TreeChartKind.ckAncestors);

                var fragments = FragmentBuilder.CollectFragments(model);

                Assert.AreEqual(1, fragments.Count, "the clan continuation is one fragment");
                var frag = fragments[0];
                Assert.AreEqual(gFather, frag.AnchorRec, "the patriarch of the component, not the shown walked parent");
                Assert.AreEqual(CommonLinkKind.Single, frag.LinkKind);
                Assert.AreEqual(TreeChartKind.ckDescendants, frag.ChartKind, "the patriarch fragment looks down the clan");

                // only the father is a bridge: the mother has no own parents,
                // the flag pfHasInvAnc means 'something exists behind', not
                // just 'the walk stopped here'
                Assert.AreEqual(1, frag.Bridges.Count);
                CollectionAssert.Contains(frag.Bridges, father);

                Assert.AreEqual(3, frag.Persons.Count);
                CollectionAssert.Contains(frag.Persons, gFather);
                CollectionAssert.Contains(frag.Persons, gMother);
                CollectionAssert.Contains(frag.Persons, uncle);
            }
        }

        #endregion
    }
}
