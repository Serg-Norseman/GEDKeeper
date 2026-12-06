/*
 *  GEDKeeper, the personal genealogical database editor.
 *  Copyright (C) 2009-2026 by Sergey V. Zhdanovskih.
 *
 *  Licensed under the GNU General Public License (GPL) v3.
 *  See LICENSE file in the project root for full license information.
 */

using GKCore.Backups;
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
    public class BackupPageControllerTests : ControllerTest
    {
        private IGroupBox _grpFileBackup;
        private IRadioButton _radFBNone;
        private IRadioButton _radFBOnlyPrev;
        private IRadioButton _radFBEachRevision;
        private ICheckBox _chkAutosave;
        private INumericBox _numASMin;
        private INumericBox _numBackupRevisionsMaxCount;
        private ICheckBox _chkExtBackupEnabled;
        private ITextBox _txtExtBackupFolder;

        private IOptionsDlg CreateMockView()
        {
            var view = Substitute.For<IOptionsDlg>();

            _grpFileBackup = SubstCtl<IGroupBox>(view, "grpFileBackup");
            _radFBNone = SubstCtl<IRadioButton>(view, "radFBNone");
            _radFBOnlyPrev = SubstCtl<IRadioButton>(view, "radFBOnlyPrev");
            _radFBEachRevision = SubstCtl<IRadioButton>(view, "radFBEachRevision");
            _chkAutosave = SubstCtl<ICheckBox>(view, "chkAutosave");
            SubstituteControl<ILabel>(view, "lblMinutes");
            SubstituteControl<ILabel>(view, "lblBackupRevisionsMaxCount");
            _numASMin = SubstCtl<INumericBox>(view, "numASMin");
            _numBackupRevisionsMaxCount = SubstCtl<INumericBox>(view, "numBackupRevisionsMaxCount");
            _chkExtBackupEnabled = SubstCtl<ICheckBox>(view, "chkExtBackupEnabled");
            SubstituteControl<ILabel>(view, "lblExtBackupFolder");
            _txtExtBackupFolder = SubstCtl<ITextBox>(view, "txtExtBackupFolder");
            SubstituteControl<IButton>(view, "btnExtBackupFolderChoose");
            SubstituteControl<ITabPage>(view, "pageComBackup");

            return view;
        }

        [Test]
        public void Test_BackupOptions()
        {
            IOptionsDlg view = CreateMockView();
            var controller = new BackupPageController(view, GlobalOptions.Instance);

            controller.Init();
            controller.UpdateView();
            controller.CheckExtBackup();

            _radFBNone.Checked = false;
            _radFBOnlyPrev.Checked = true;
            _chkAutosave.Checked = true;
            _numASMin.Value = 15;
            _chkExtBackupEnabled.Checked = true;
            _txtExtBackupFolder.Text = "backup";

            controller.AcceptChanges();

            Assert.AreEqual(FileBackup.fbOnlyPrev, GlobalOptions.Instance.Backups.FileBackup);
            Assert.IsTrue(GlobalOptions.Instance.Backups.Autosave);
            Assert.AreEqual(15, GlobalOptions.Instance.Backups.AutosaveInterval);
            Assert.IsTrue(GlobalOptions.Instance.Backups.ExtendedBackup);
            Assert.AreEqual("backup", GlobalOptions.Instance.Backups.ExtendedFolder);

            controller.ResetDefaults();
            Assert.IsFalse(GlobalOptions.Instance.Backups.Autosave);
            Assert.AreEqual(10, GlobalOptions.Instance.Backups.AutosaveInterval);
            Assert.IsFalse(GlobalOptions.Instance.Backups.ExtendedBackup);
            Assert.AreEqual(string.Empty, GlobalOptions.Instance.Backups.ExtendedFolder);

            controller.SelectExtBackupFolder();
        }
    }
}
