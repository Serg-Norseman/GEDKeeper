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
    public class ColumnsPageControllerTests : ControllerTest
    {
        private IListView _lstPersonColumns;

        private IOptionsDlg CreateMockView()
        {
            var view = Substitute.For<IOptionsDlg>();

            _lstPersonColumns = SubstCtl<IListView>(view, "lstPersonColumns");
            SubstituteControl<IButton>(view, "btnColumnUp");
            SubstituteControl<IButton>(view, "btnColumnDown");
            SubstituteControl<ITabPage>(view, "pageViewPersons");

            return view;
        }

        [Test]
        public void Test_ColumnsList()
        {
            IOptionsDlg view = CreateMockView();
            var controller = new ColumnsPageController(view, GlobalOptions.Instance);

            controller.Init();
            controller.UpdateView();

            _lstPersonColumns.SelectedIndex = 1;
            controller.MoveColumnUp();
            _lstPersonColumns.SelectedIndex = 0;
            controller.MoveColumnDown();

            controller.ResetDefaults();
            controller.AcceptChanges();
        }
    }
}
