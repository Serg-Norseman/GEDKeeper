/*
 *  GEDKeeper, the personal genealogical database editor.
 *  Copyright (C) 2009-2026 by Sergey V. Zhdanovskih.
 *
 *  Licensed under the GNU General Public License (GPL) v3.
 *  See LICENSE file in the project root for full license information.
 */

/*
 * Specialized tests for one research problem: a person of undetermined sex
 * (svUnknown) with known parents and children, but without a spouse
 * record (gaps of censuses, lost parish registers). Previously such a person could
 * not even get a family at the editing level (GDMFamilyRecord.AddSpouse refused
 * svUnknown; BaseContext.AddFamilyForSpouse and the spouse selection
 * dialogs required a defined sex), therefore the descendant tree was interrupted
 * on this person before the layout could even be considered.
 *
 * The contract fixed here:
 * 1. A person of undetermined sex is allowed only into a FREE slot of the family
 *    (the husband slot first, then the wife slot). This continues the genealogical
 *    branch, but does not create a couple of two persons of known identical sexes:
 *    known sexes are still strictly bound to their own slots, and an occupied slot
 *    is never overwritten.
 * 2. RemoveSpouse() clears the slot by the fact of occupation (XRef match), not by
 *    the sex of the record: it also repairs pre-existing inconsistencies of
 *    imported files, where the sex does not match the occupied slot.
 * 3. Reattachment of an existing spouse is idempotent, without duplication of the
 *    spouse-to-family link.
 */

using GKCore;
using NUnit.Framework;

namespace GDModel
{
    [TestFixture]
    public class UndeterminedSexFamilyTests
    {
        private static GDMIndividualRecord CreatePerson(GDMTree tree, GDMSex sex)
        {
            GDMIndividualRecord result = tree.CreateIndividual();
            result.Sex = sex;
            return result;
        }

        [Test]
        public void Test_UndeterminedSex_TakesFreeSlot()
        {
            GDMTree tree = new GDMTree();
            GDMFamilyRecord fam = tree.CreateFamily();

            var unk1 = CreatePerson(tree, GDMSex.svUnknown);
            Assert.IsTrue(fam.AddSpouse(unk1));
            Assert.AreEqual(unk1.XRef, fam.Husband.XRef);
            Assert.IsTrue(fam.Wife.IsEmpty());
            Assert.AreEqual(1, unk1.SpouseToFamilyLinks.Count);
            Assert.AreEqual(fam, tree.GetPtrValue(unk1.SpouseToFamilyLinks[0]));

            var unk2 = CreatePerson(tree, GDMSex.svIntersex);
            Assert.IsTrue(fam.AddSpouse(unk2));
            Assert.AreEqual(unk2.XRef, fam.Wife.XRef);
        }

        [Test]
        public void Test_KnownSex_StrictSlotBinding()
        {
            GDMTree tree = new GDMTree();
            GDMFamilyRecord fam = tree.CreateFamily();

            var male = CreatePerson(tree, GDMSex.svMale);
            Assert.IsTrue(fam.AddSpouse(male));
            Assert.AreEqual(male.XRef, fam.Husband.XRef);

            // the husband slot is occupied: another man is not attached
            // and does not invade the wife slot
            var male2 = CreatePerson(tree, GDMSex.svMale);
            Assert.IsFalse(fam.AddSpouse(male2));
            Assert.AreEqual(0, male2.SpouseToFamilyLinks.Count);
            Assert.IsTrue(fam.Wife.IsEmpty());

            var female = CreatePerson(tree, GDMSex.svFemale);
            Assert.IsTrue(fam.AddSpouse(female));
            Assert.AreEqual(female.XRef, fam.Wife.XRef);

            var female2 = CreatePerson(tree, GDMSex.svFemale);
            Assert.IsFalse(fam.AddSpouse(female2));
            Assert.AreEqual(0, female2.SpouseToFamilyLinks.Count);

            // the family is full: a person of undetermined sex is not attached either
            var unk = CreatePerson(tree, GDMSex.svUnknown);
            Assert.IsFalse(fam.AddSpouse(unk));
            Assert.AreEqual(0, unk.SpouseToFamilyLinks.Count);

            // resulting couple of known sexes is always husband + wife
            tree.GetSpouses(fam, out GDMIndividualRecord husband, out GDMIndividualRecord wife);
            Assert.AreEqual(male, husband);
            Assert.AreEqual(female, wife);
        }

        [Test]
        public void Test_AttachOrder_UndeterminedTakesRemainingSlot()
        {
            // the recommended order: the spouse of known sex occupies the canonical
            // slot first, the person of undetermined sex takes the remaining free slot
            GDMTree tree = new GDMTree();
            GDMFamilyRecord fam = tree.CreateFamily();

            var male = CreatePerson(tree, GDMSex.svMale);
            var unk = CreatePerson(tree, GDMSex.svUnknown);

            Assert.IsTrue(fam.AddSpouse(male));
            Assert.IsTrue(fam.AddSpouse(unk));
            Assert.AreEqual(male.XRef, fam.Husband.XRef);
            Assert.AreEqual(unk.XRef, fam.Wife.XRef);

            // the inverse order attaches the undetermined person first; the known-sex
            // spouse of the same slot is then honestly refused (see TreeChartWinController
            // for the known-first ordering of the attachment calls)
            GDMFamilyRecord fam2 = tree.CreateFamily();
            Assert.IsTrue(fam2.AddSpouse(unk));
            Assert.IsFalse(fam2.AddSpouse(male));
        }

        [Test]
        public void Test_Reattach_IsIdempotent()
        {
            GDMTree tree = new GDMTree();
            GDMFamilyRecord fam = tree.CreateFamily();

            var male = CreatePerson(tree, GDMSex.svMale);
            Assert.IsTrue(fam.AddSpouse(male));
            Assert.IsTrue(fam.AddSpouse(male));
            Assert.AreEqual(1, male.SpouseToFamilyLinks.Count);
            Assert.AreEqual(male.XRef, fam.Husband.XRef);
            Assert.IsTrue(fam.Wife.IsEmpty());
        }

        [Test]
        public void Test_RemoveSpouse_ClearsOccupiedSlot()
        {
            GDMTree tree = new GDMTree();
            GDMFamilyRecord fam = tree.CreateFamily();

            var male = CreatePerson(tree, GDMSex.svMale);
            var unk = CreatePerson(tree, GDMSex.svUnknown);
            Assert.IsTrue(fam.AddSpouse(male));
            Assert.IsTrue(fam.AddSpouse(unk));

            fam.RemoveSpouse(male);
            Assert.IsTrue(fam.Husband.IsEmpty());
            Assert.AreEqual(unk.XRef, fam.Wife.XRef);
            Assert.AreEqual(0, male.SpouseToFamilyLinks.Count);
            Assert.AreEqual(1, unk.SpouseToFamilyLinks.Count);

            // a record of undetermined sex is removed from its actual slot
            fam.RemoveSpouse(unk);
            Assert.IsTrue(fam.Wife.IsEmpty());
            Assert.AreEqual(0, unk.SpouseToFamilyLinks.Count);
        }

        [Test]
        public void Test_RemoveSpouse_FixesSexSlotInconsistency()
        {
            // simulation of an imported file state: the wife slot is occupied
            // by a man (the sex does not match the slot); the removal must clear
            // the occupied slot, not the slot prescribed by the sex
            GDMTree tree = new GDMTree();
            GDMFamilyRecord fam = tree.CreateFamily();

            var male = CreatePerson(tree, GDMSex.svMale);
            var female = CreatePerson(tree, GDMSex.svFemale);
            fam.Husband.XRef = female.XRef;
            fam.Wife.XRef = male.XRef;
            male.SpouseToFamilyLinks.Add(new GDMSpouseToFamilyLink(fam.XRef));

            fam.RemoveSpouse(male);
            Assert.AreEqual(0, male.SpouseToFamilyLinks.Count);
            Assert.IsTrue(fam.Wife.IsEmpty()); // male's actual slot is cleared
            Assert.IsFalse(fam.Husband.IsEmpty()); // another occupant untouched
            Assert.AreEqual(female.XRef, fam.Husband.XRef);
        }

        [Test]
        public void Test_DetachAttach_Roundtrip()
        {
            // the undo/redo pattern of OrdinaryOperation: detach, then attach again
            GDMTree tree = new GDMTree();
            GDMFamilyRecord fam = tree.CreateFamily();

            var unk = CreatePerson(tree, GDMSex.svUnknown);
            Assert.IsTrue(fam.AddSpouse(unk));
            Assert.AreEqual(unk.XRef, fam.Husband.XRef);

            fam.RemoveSpouse(unk);
            Assert.IsTrue(fam.Husband.IsEmpty());

            Assert.IsTrue(fam.AddSpouse(unk));
            Assert.AreEqual(unk.XRef, fam.Husband.XRef);
            Assert.AreEqual(1, unk.SpouseToFamilyLinks.Count);
        }

        [Test]
        public void Test_DescendantChain_ThroughUndeterminedSex()
        {
            // the target research case: grandfather's family is known, one of the
            // children has undetermined sex and no spouse record, but the grandchild
            // is known. The family of the undetermined person is now creatable,
            // so the descendants chain is not interrupted on him
            GDMTree tree = new GDMTree();

            var grandfather = CreatePerson(tree, GDMSex.svMale);
            var grandmother = CreatePerson(tree, GDMSex.svFemale);

            var parentsFam = tree.CreateFamily();
            Assert.IsTrue(parentsFam.AddSpouse(grandfather));
            Assert.IsTrue(parentsFam.AddSpouse(grandmother));

            var unkJr = CreatePerson(tree, GDMSex.svUnknown);
            Assert.IsTrue(parentsFam.AddChild(unkJr));

            var childlessSpousesFam = tree.CreateFamily();
            Assert.IsTrue(childlessSpousesFam.AddSpouse(unkJr));

            var grandchild = CreatePerson(tree, GDMSex.svMale);
            Assert.IsTrue(childlessSpousesFam.AddChild(grandchild));

            // links of the undetermined person: parents family + own family
            Assert.AreEqual(1, unkJr.ChildToFamilyLinks.Count);
            Assert.AreEqual(1, unkJr.SpouseToFamilyLinks.Count);
            Assert.AreEqual(parentsFam, tree.GetPtrValue(unkJr.ChildToFamilyLinks[0]));
            Assert.AreEqual(childlessSpousesFam, tree.GetPtrValue(unkJr.SpouseToFamilyLinks[0]));

            // the own family has no second spouse, but the child is attached
            tree.GetSpouses(childlessSpousesFam, out GDMIndividualRecord husband, out GDMIndividualRecord wife);
            Assert.AreEqual(unkJr, husband);
            Assert.IsNull(wife);
            Assert.AreEqual(1, childlessSpousesFam.Children.Count);
            Assert.AreEqual(grandchild, tree.GetPtrValue<GDMIndividualRecord>(childlessSpousesFam.Children[0]));
        }

        [Test]
        public void Test_AddFamilyForSpouse_UndeterminedSex()
        {
            // the context-level gate "sex is not defined" is removed: a family
            // for a person of undetermined sex is created and the person is attached
            using (BaseContext ctx = new BaseContext(null)) {
                var unk = CreatePerson(ctx.Tree, GDMSex.svUnknown);
                GDMFamilyRecord fam = ctx.AddFamilyForSpouse(unk);
                Assert.IsNotNull(fam);
                Assert.AreEqual(unk.XRef, fam.Husband.XRef);
                Assert.AreEqual(0, unk.IndexOfSpouse(fam));

                // the known-sex behavior of the context method is unchanged
                var male = CreatePerson(ctx.Tree, GDMSex.svMale);
                GDMFamilyRecord fam2 = ctx.AddFamilyForSpouse(male);
                Assert.IsNotNull(fam2);
                Assert.AreEqual(male.XRef, fam2.Husband.XRef);
            }
        }
    }
}
