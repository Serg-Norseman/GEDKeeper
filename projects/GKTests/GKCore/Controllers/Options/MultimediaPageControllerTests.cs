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
using GKCore.Media;
using GKCore.Options;
using GKTests;
using NSubstitute;
using NUnit.Framework;

namespace GKCore.Controllers
{
    [TestFixture]
    public class MultimediaPageControllerTests : ControllerTest
    {
        private ILabel _lblMediaStoreDefault;
        private IComboBox _cmbMediaStoreDefault;
        private ICheckBox _chkRemovableMediaWarning;
        private ICheckBox _chkEmbeddedMediaPlayer;
        private ICheckBox _chkAllowMediaDirectRefs;
        private ICheckBox _chkAllowMediaStoreRelativeReferences;
        private ICheckBox _chkAllowDeleteMediaFileFromStgArc;
        private ICheckBox _chkAllowDeleteMediaFileFromRefs;
        private ICheckBox _chkDeleteMediaFileWithoutConfirm;
        private ICheckBox _chkHighlightInaccessibleFiles;

        private IOptionsDlg CreateMockView()
        {
            var view = Substitute.For<IOptionsDlg>();

            _lblMediaStoreDefault = SubstCtl<ILabel>(view, "lblMediaStoreDefault");
            _cmbMediaStoreDefault = SubstCtl<IComboBox>(view, "cmbMediaStoreDefault");
            _chkRemovableMediaWarning = SubstCtl<ICheckBox>(view, "chkRemovableMediaWarning");
            _chkEmbeddedMediaPlayer = SubstCtl<ICheckBox>(view, "chkEmbeddedMediaPlayer");
            _chkAllowMediaDirectRefs = SubstCtl<ICheckBox>(view, "chkAllowMediaDirectRefs");
            _chkAllowMediaStoreRelativeReferences = SubstCtl<ICheckBox>(view, "chkAllowMediaStoreRelativeReferences");
            _chkAllowDeleteMediaFileFromStgArc = SubstCtl<ICheckBox>(view, "chkAllowDeleteMediaFileFromStgArc");
            _chkAllowDeleteMediaFileFromRefs = SubstCtl<ICheckBox>(view, "chkAllowDeleteMediaFileFromRefs");
            _chkDeleteMediaFileWithoutConfirm = SubstCtl<ICheckBox>(view, "chkDeleteMediaFileWithoutConfirm");
            _chkHighlightInaccessibleFiles = SubstCtl<ICheckBox>(view, "chkHighlightInaccessibleFiles");

            return view;
        }

        [Test]
        public void Test_MediaOptions()
        {
            IOptionsDlg view = CreateMockView();
            var controller = new MultimediaPageController(view, GlobalOptions.Instance);

            controller.Init();
            controller.UpdateView();

            _chkRemovableMediaWarning.Checked = true;

            controller.AcceptChanges();

            Assert.IsTrue(GlobalOptions.Instance.RemovableMediaWarning);
            Assert.AreEqual(MediaStoreType.mstReference, GlobalOptions.Instance.MediaStoreDefault);

            controller.ResetDefaults();
            Assert.IsTrue(GlobalOptions.Instance.RemovableMediaWarning);
        }
    }
}
