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
    public class GEDCOMPageControllerTests : ControllerTest
    {
        private ICheckBox _chkDisableNonStdFeatures;
        private ICheckBox _chkEnableStdValidation;
        private ICheckBox _chkKeepRichNames;
        private ICheckBox _chkFilesOverwriteWarn;

        private IOptionsDlg CreateMockView()
        {
            var view = Substitute.For<IOptionsDlg>();

            _chkDisableNonStdFeatures = SubstCtl<ICheckBox>(view, "chkDisableNonStdFeatures");
            _chkEnableStdValidation = SubstCtl<ICheckBox>(view, "chkEnableStdValidation");
            SubstituteControl<ICheckBox>(view, "chkUseExtendedNotes");
            _chkKeepRichNames = SubstCtl<ICheckBox>(view, "chkKeepRichNames");
            SubstituteControl<ICheckBox>(view, "chkKeepInfoPansOverallSize");
            _chkFilesOverwriteWarn = SubstCtl<ICheckBox>(view, "chkFilesOverwriteWarn");
            SubstituteControl<ILabel>(view, "lblChartWindowsShowMode");
            SubstituteControl<IComboBox>(view, "cmbChartWindowsShowMode");
            SubstituteControl<ICheckBox>(view, "chkCharsetDetection");

            return view;
        }

        [Test]
        public void Test_GEDCOMOptions()
        {
            IOptionsDlg view = CreateMockView();
            var controller = new GEDCOMPageController(view, GlobalOptions.Instance);

            controller.Init();
            controller.UpdateView();

            _chkDisableNonStdFeatures.Checked = true;
            _chkEnableStdValidation.Checked = true;
            _chkKeepRichNames.Checked = false;

            controller.AcceptChanges();

            Assert.IsTrue(GlobalOptions.Instance.DisableNonStdFeatures);
            Assert.IsTrue(GlobalOptions.Instance.EnableStdValidation);
            Assert.IsFalse(GlobalOptions.Instance.KeepRichNames);

            controller.ResetDefaults();
            Assert.IsTrue(GlobalOptions.Instance.KeepRichNames);
            Assert.IsFalse(GlobalOptions.Instance.UseExtendedNotes);
            Assert.IsTrue(GlobalOptions.Instance.FilesOverwriteWarn);
            Assert.IsFalse(GlobalOptions.Instance.KeepInfoPansOverallSize);
        }
    }
}
