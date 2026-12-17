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
    public class FamilyBookPageControllerTests : ControllerTest
    {
        private IOptionsDlg CreateMockView()
        {
            var view = Substitute.For<IOptionsDlg>();

            SubstituteControl<ITabPage>(view, "pageFamilyBook");
            SubstituteControl<ICheckBox>(view, "chkFBIncludeEvents");
            SubstituteControl<ICheckBox>(view, "chkFBIncludeFamilyEvents");
            SubstituteControl<ICheckBox>(view, "chkFBIncludeNotes");
            SubstituteControl<ICheckBox>(view, "chkFBMergeNotes");

            return view;
        }

        [Test]
        public void Test_FamilyBookOptions()
        {
            IOptionsDlg view = CreateMockView();
            var controller = new FamilyBookPageController(view, GlobalOptions.Instance);

            controller.Init();
            controller.UpdateView();
            controller.AcceptChanges();
            controller.ResetDefaults();

            Assert.IsTrue(controller.AllowReset);
        }
    }
}
