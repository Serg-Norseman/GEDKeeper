/*
 *  GEDKeeper, the personal genealogical database editor.
 *  Copyright (C) 2009-2026 by Sergey V. Zhdanovskih.
 *
 *  Licensed under the GNU General Public License (GPL) v3.
 *  See LICENSE file in the project root for full license information.
 */

using GKCore.Design;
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
            return view;
        }

        [Test]
        public void Test_FamilyBookOptions()
        {
            // in test environment, the DesktopV3 feature is off,
            // the page exists only in GKv3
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
