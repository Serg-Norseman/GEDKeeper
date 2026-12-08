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
    public class TreesAlbumPageControllerTests : ControllerTest
    {
        private ICheckBox _chkPackFragments;
        private INumericBox _numGensMin;

        private IOptionsDlg CreateMockView()
        {
            var view = Substitute.For<IOptionsDlg>();

            SubstituteControl<ITabPage>(view, "pageTreesAlbum");
            _chkPackFragments = SubstCtl<ICheckBox>(view, "chkPackFragments");
            SubstituteControl<ILabel>(view, "lblGensMin");
            _numGensMin = SubstCtl<INumericBox>(view, "numGensMin");

            return view;
        }

        [Test]
        public void Test_TreesAlbumOptions()
        {
            // the page exists in all the variants (GKv3/GKv2/GKvX)
            IOptionsDlg view = CreateMockView();
            var controller = new TreesAlbumPageController(view, GlobalOptions.Instance);

            controller.Init();
            controller.UpdateView();

            _chkPackFragments.Checked = false;
            _numGensMin.Value = 5;
            controller.AcceptChanges();

            Assert.IsFalse(GlobalOptions.Instance.TreesAlbumOptions.PackFragments);
            Assert.AreEqual(5, GlobalOptions.Instance.TreesAlbumOptions.GensMin);

            controller.ResetDefaults();

            Assert.IsTrue(GlobalOptions.Instance.TreesAlbumOptions.PackFragments);
            Assert.AreEqual(2, GlobalOptions.Instance.TreesAlbumOptions.GensMin);
            Assert.IsTrue(controller.AllowReset);
        }
    }
}
