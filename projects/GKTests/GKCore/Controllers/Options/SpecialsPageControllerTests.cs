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
    public class SpecialsPageControllerTests : ControllerTest
    {
        private ICheckBox _chkShortKinshipForm;
        private ICheckBox _chkExtendedKinships;

        private IOptionsDlg CreateMockView()
        {
            var view = Substitute.For<IOptionsDlg>();

            _chkShortKinshipForm = SubstCtl<ICheckBox>(view, "chkShortKinshipForm");
            _chkExtendedKinships = SubstCtl<ICheckBox>(view, "chkExtendedKinships");

            return view;
        }

        [Test]
        public void Test_SpecialsPageOptions()
        {
            IOptionsDlg view = CreateMockView();
            var controller = new SpecialsPageController(view, GlobalOptions.Instance);

            controller.Init();
            controller.UpdateView();

            _chkShortKinshipForm.Checked = true;
            _chkExtendedKinships.Checked = true;

            controller.AcceptChanges();

            Assert.IsTrue(GlobalOptions.Instance.ShortKinshipForm);
            Assert.IsTrue(GlobalOptions.Instance.ExtendedKinships);

            controller.ResetDefaults();
            Assert.IsFalse(GlobalOptions.Instance.ShortKinshipForm);
            Assert.IsFalse(GlobalOptions.Instance.ExtendedKinships);
        }
    }
}
