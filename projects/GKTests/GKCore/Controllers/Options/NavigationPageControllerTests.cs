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
using GKCore.Filters;
using GKCore.Options;
using GKTests;
using NSubstitute;
using NUnit.Framework;

namespace GKCore.Controllers
{
    [TestFixture]
    public class NavigationPageControllerTests : ControllerTest
    {
        private ICheckBox _chkUseSurnamesInPSF;
        private IComboBox _cmbMatchPatternMethod;

        private IOptionsDlg CreateMockView()
        {
            var view = Substitute.For<IOptionsDlg>();

            _chkUseSurnamesInPSF = SubstCtl<ICheckBox>(view, "chkUseSurnamesInPSF");
            SubstituteControl<ICheckBox>(view, "chkUseBirthDatesInPSF");
            SubstituteControl<ILabel>(view, "lblMatchPatternMethod");
            _cmbMatchPatternMethod = SubstCtl<IComboBox>(view, "cmbMatchPatternMethod");
            SubstituteControl<ICheckBox>(view, "chkSAFByAllNames");
            SubstituteControl<ICheckBox>(view, "chkSourceFilterChecksEvents");
            SubstituteControl<ICheckBox>(view, "chkConvenientSourcesFormat");

            return view;
        }

        [Test]
        public void Test_MatchPatternMethod()
        {
            IOptionsDlg view = CreateMockView();
            var controller = new NavigationPageController(view, GlobalOptions.Instance);

            controller.Init();
            controller.UpdateView();

            _chkUseSurnamesInPSF.Checked = true;
            _cmbMatchPatternMethod.GetSelectedTag<MatchPatternMethod>().Returns(MatchPatternMethod.Fast);

            controller.AcceptChanges();

            Assert.IsTrue(GlobalOptions.Instance.UseSurnamesInPersonSelectionFilter);
            Assert.AreEqual(MatchPatternMethod.Fast, GlobalOptions.Instance.MatchPatternMethod);

            controller.ResetDefaults();
            Assert.IsFalse(GlobalOptions.Instance.UseSurnamesInPersonSelectionFilter);
            Assert.AreEqual(MatchPatternMethod.RegEx, GlobalOptions.Instance.MatchPatternMethod);
        }
    }
}
