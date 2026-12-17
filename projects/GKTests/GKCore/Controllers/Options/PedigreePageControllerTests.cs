/*
 *  GEDKeeper, the personal genealogical database editor.
 *  Copyright (C) 2009-2026 by Sergey V. Zhdanovskih.
 *
 *  Licensed under the GNU General Public License (GPL) v3.
 *  See LICENSE file in the project root for full license information.
 */

using GKCore.Design;
using GKCore.Design.Controls;
using GKCore.Design.Views;
using GKCore.Export;
using GKCore.Names;
using GKCore.Options;
using GKTests;
using NSubstitute;
using NUnit.Framework;

namespace GKCore.Controllers
{
    [TestFixture]
    public class PedigreePageControllerTests : ControllerTest
    {
        private IRadioButton _radExcess;
        private ICheckBox _chkNotes;
        private ICheckBox _chkAssociations;
        private IComboBox _cmbAscendNumbering;
        private IComboBox _cmbDescendNumbering;

        private IOptionsDlg CreateMockView()
        {
            var view = Substitute.For<IOptionsDlg>();

            SubstituteControl<IGroupBox>(view, "grpPedigree");
            SubstituteControl<IGroupBox>(view, "grpPedigreeFormat");
            _radExcess = SubstCtl<IRadioButton>(view, "radExcess");
            SubstituteControl<IRadioButton>(view, "radCompact");
            SubstituteControl<ICheckBox>(view, "chkAttributes");
            _chkNotes = SubstCtl<ICheckBox>(view, "chkNotes");
            SubstituteControl<ICheckBox>(view, "chkSources");
            SubstituteControl<ICheckBox>(view, "chkSourcePages");
            SubstituteControl<ICheckBox>(view, "chkSourceCitations");
            SubstituteControl<ICheckBox>(view, "chkGenerations");
            SubstituteControl<ICheckBox>(view, "chkPortraits");
            _chkAssociations = SubstCtl<ICheckBox>(view, "chkAssociations");
            SubstituteControl<ICheckBox>(view, "chkSortEvents");
            SubstituteControl<ILabel>(view, "lblAscendNumbering");
            _cmbAscendNumbering = SubstCtl<IComboBox>(view, "cmbAscendNumbering");
            SubstituteControl<ILabel>(view, "lblDescendNumbering");
            _cmbDescendNumbering = SubstCtl<IComboBox>(view, "cmbDescendNumbering");

            return view;
        }

        [Test]
        public void Test_PedigreesOptions()
        {
            IOptionsDlg view = CreateMockView();
            var controller = new PedigreePageController(view, GlobalOptions.Instance);

            controller.Init();
            controller.UpdateView();
            controller.ResetDefaults();

            _chkNotes.Checked = true;
            _chkAssociations.Checked = true;
            _radExcess.Checked = true;
            _cmbAscendNumbering.GetSelectedTag<PedigreeNumbering>().Returns(PedigreeNumbering.Sosa_Stradonitz);
            _cmbDescendNumbering.GetSelectedTag<PedigreeNumbering>().Returns(PedigreeNumbering.Aboville);

            controller.AcceptChanges();

            Assert.IsTrue(GlobalOptions.Instance.PedigreeOptions.IncludeNotes);
            Assert.IsTrue(GlobalOptions.Instance.PedigreeOptions.IncludeAssociations);
            Assert.AreEqual(PedigreeFormat.Excess, GlobalOptions.Instance.PedigreeOptions.Format);
            Assert.AreEqual(PedigreeNumbering.Sosa_Stradonitz, GlobalOptions.Instance.PedigreeOptions.AscendNumbering);
            Assert.AreEqual(PedigreeNumbering.Aboville, GlobalOptions.Instance.PedigreeOptions.DescendNumbering);
        }
    }
}
