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
using GKCore.Options;
using GKTests;
using NSubstitute;
using NUnit.Framework;

namespace GKCore.Controllers
{
    [TestFixture]
    public class CommonPageControllerTests : ControllerTest
    {
        private ICheckBox _chkShowOnStart;
        private ICheckBox _chkAutoCheckUpdates;
        private IComboBox _cmbCertaintyAlgorithm;

        private IOptionsDlg CreateMockView()
        {
            var view = Substitute.For<IOptionsDlg>();

            SubstituteControl<ITabPage>(view, "pageComOther");
            SubstituteControl<IGroupBox>(view, "grpInternet");
            SubstituteControl<ICheckBox>(view, "chkUseProxy");
            SubstituteControl<ILabel>(view, "lblProxyServer");
            SubstituteControl<ITextBox>(view, "txtProxyServer");
            SubstituteControl<ILabel>(view, "lblProxyPort");
            SubstituteControl<ITextBox>(view, "txtProxyPort");
            SubstituteControl<ILabel>(view, "lblProxyLogin");
            SubstituteControl<ITextBox>(view, "txtProxyLogin");
            SubstituteControl<ILabel>(view, "lblProxyPassword");
            SubstituteControl<ITextBox>(view, "txtProxyPass");
            SubstituteControl<IGroupBox>(view, "grpOther");
            _chkShowOnStart = SubstCtl<ICheckBox>(view, "chkShowOnStart");
            SubstituteControl<ICheckBox>(view, "chkShowEventsOnlyAlive");
            SubstituteControl<ICheckBox>(view, "chkLoadRecentFiles");
            _chkAutoCheckUpdates = SubstCtl<ICheckBox>(view, "chkAutoCheckUpdates");
            SubstituteControl<ICheckBox>(view, "chkDialogClosingWarn");
            SubstituteControl<ICheckBox>(view, "chkDisplayFullFileName");
            SubstituteControl<ILabel>(view, "lblChartWindowsShowMode");
            SubstituteControl<IComboBox>(view, "cmbChartWindowsShowMode");
            SubstituteControl<ICheckBox>(view, "chkKeepInfoPansOverallSize");
            SubstituteControl<ILabel>(view, "lblLanguage");
            SubstituteControl<IComboBox>(view, "cmbLanguages");
            SubstituteControl<ILabel>(view, "lblCertaintyAlgorithm");
            _cmbCertaintyAlgorithm = SubstCtl<IComboBox>(view, "cmbCertaintyAlgorithm");

            return view;
        }

        [Test]
        public void Test_OtherOptions()
        {
            IOptionsDlg view = CreateMockView();
            var controller = new CommonPageController(view, GlobalOptions.Instance);

            controller.Init();
            controller.UpdateView();
            controller.ChangeOtherOption();

            _chkShowOnStart.Checked = true;
            _chkAutoCheckUpdates.Checked = true;
            _cmbCertaintyAlgorithm.GetSelectedTag<CertaintyAlgorithm>().Returns(CertaintyAlgorithm.Maximum);

            controller.AcceptChanges();

            Assert.IsTrue(GlobalOptions.Instance.ShowTips);
            Assert.IsTrue(GlobalOptions.Instance.AutoCheckUpdates);
            Assert.AreEqual(CertaintyAlgorithm.Maximum, GlobalOptions.Instance.CertaintyAlgorithm);

            controller.ResetDefaults();
            Assert.IsTrue(GlobalOptions.Instance.AutoCheckUpdates);
            Assert.AreEqual(CertaintyAlgorithm.WeightedAverage, GlobalOptions.Instance.CertaintyAlgorithm);
        }
    }
}
