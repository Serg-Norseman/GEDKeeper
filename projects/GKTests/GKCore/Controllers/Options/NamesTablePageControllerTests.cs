/*
 *  GEDKeeper, the personal genealogical database editor.
 *  Copyright (C) 2009-2026 by Sergey V. Zhdanovskih.
 *
 *  Licensed under the GNU General Public License (GPL) v3.
 *  See LICENSE file in the project root for full license information.
 */

using GKCore.Design.Controls;
using GKCore.Design.Views;
using GKCore.Options;
using NSubstitute;
using NUnit.Framework;

namespace GKCore.Controllers
{
    [TestFixture]
    public class NamesTablePageControllerTests : ControllerTest
    {
        private IOptionsDlg CreateMockView()
        {
            var view = Substitute.For<IOptionsDlg>();

            var sheetList = Substitute.For<GKCore.Lists.ISheetList>();
            view.GetControl("slNames").Returns(sheetList);
            view.GetControl("txtSearch").Returns(Substitute.For<ITextBox>());
            view.GetControl("lblSearch").Returns(Substitute.For<ILabel>());
            SubstituteControl<ITabPage>(view, "pageNamesTable");

            return view;
        }

        [Test]
        public void Test_NamesTablePage()
        {
            IOptionsDlg view = CreateMockView();
            var controller = new NamesTablePageController(view, GlobalOptions.Instance);

            controller.Init();
            controller.UpdateView();
            controller.AcceptChanges();

            Assert.IsFalse(controller.AllowReset);
        }
    }
}
