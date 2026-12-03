/*
 *  GEDKeeper, the personal genealogical database editor.
 *  Copyright (C) 2009-2026 by Sergey V. Zhdanovskih.
 *
 *  Licensed under the GNU General Public License (GPL) v3.
 *  See LICENSE file in the project root for full license information.
 */

using GDModel;
using GKCore.Design.Controls;
using GKCore.Design.Views;
using GKCore.Tools;
using NSubstitute;
using NUnit.Framework;

namespace GKCore.Controllers
{
    [TestFixture]
    public class TreeSplitControllerTests : ControllerTest
    {
        private ITabPage _pageTreeSplit;
        private ITabPage _pageOptions;
        private IButton _btnClose;
        private IListView _ListSelected;
        private IListView _ListSkipped;
        private IButton _btnSelectAll;
        private IButton _btnSelectFamily;
        private IButton _btnSelectAncestors;
        private IButton _btnSelectDescendants;
        private IButton _btnSelectList;
        private IButton _btnDelete;
        private IButton _btnSave;
        private ICheckBox _chkIncludeGroups;
        private ICheckBox _chkIncludeResearches;
        private ICheckBox _chkIncludeLocations;

        [Test]
        public void Test_TreeSplitController()
        {
            ITreeSplitDlg view = CreateMockView();
            var controller = new TreeSplitController(view);
            controller.InitView(fBaseWin);

            GDMIndividualRecord iRec = fBaseWin.Context.Tree.FindXRef<GDMIndividualRecord>("I1");
            Assert.IsNotNull(iRec);

            controller.UpdateView();

            controller.Select(iRec, TreeWalkMode.twmAll);

            // FIXME
            //ClickButton("btnSelectFamily", form);
            //ClickButton("btnSelectAncestors", form);
            //ClickButton("btnSelectDescendants", form);
            //ClickButton("btnSelectAll", form);

            /*SetModalFormHandler(fFormTest, SaveFile_Cancel_Handler);
            ClickButton("btnSave", form);

            try {
                SetModalFormHandler(fFormTest, SaveFileGED_Handler);
                ClickButton("btnSave", form);
            } finally {
                TestUtils.RemoveTestFile(TestUtils.GetTempFilePath("test.ged"));
            }*/

            // FIXME
            //ModalFormHandler = MessageBox_OkHandler;
            controller.Delete(); // <<- ui.ShowMessage()
        }

        private ITreeSplitDlg CreateMockView()
        {
            var view = Substitute.For<ITreeSplitDlg>();
            _pageTreeSplit = SubstCtl<ITabPage>(view, "pageTreeSplit");
            _pageOptions = SubstCtl<ITabPage>(view, "pageOptions");
            _btnClose = SubstCtl<IButton>(view, "btnClose");
            _ListSelected = SubstCtl<IListView>(view, "ListSelected");
            _ListSkipped = SubstCtl<IListView>(view, "ListSkipped");
            _btnSelectAll = SubstCtl<IButton>(view, "btnSelectAll");
            _btnSelectFamily = SubstCtl<IButton>(view, "btnSelectFamily");
            _btnSelectAncestors = SubstCtl<IButton>(view, "btnSelectAncestors");
            _btnSelectDescendants = SubstCtl<IButton>(view, "btnSelectDescendants");
            _btnSelectList = SubstCtl<IButton>(view, "btnSelectList");
            _btnDelete = SubstCtl<IButton>(view, "btnDelete");
            _btnSave = SubstCtl<IButton>(view, "btnSave");
            _chkIncludeGroups = SubstCtl<ICheckBox>(view, "chkIncludeGroups");
            _chkIncludeResearches = SubstCtl<ICheckBox>(view, "chkIncludeResearches");
            _chkIncludeLocations = SubstCtl<ICheckBox>(view, "chkIncludeLocations");
            return view;
        }
    }
}
