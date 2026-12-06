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
    public class EventTypesPageControllerTests : ControllerTest
    {
        private IOptionsDlg CreateMockView()
        {
            var view = Substitute.For<IOptionsDlg>();

            var sheetList = Substitute.For<GKCore.Lists.ISheetList>();
            view.GetControl("slEventTypes").Returns(sheetList);
            SubstituteControl<ITabPage>(view, "pageEventTypes");

            return view;
        }

        [Test]
        public void Test_EventTypes()
        {
            IOptionsDlg view = CreateMockView();
            var controller = new EventTypesPageController(view, GlobalOptions.Instance);

            controller.Init();
            controller.UpdateView();
            controller.AcceptChanges();

            Assert.IsFalse(controller.AllowReset);
        }
    }
}
