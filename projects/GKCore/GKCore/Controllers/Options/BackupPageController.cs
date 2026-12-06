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
using GKCore.Locales;
using GKCore.Options;

namespace GKCore.Controllers
{
    /// <summary>
    /// Page controller of the options dialog (pageComBackup).
    /// The controls `chkExtBackupEnabled`, `lblExtBackupFolder`, `txtExtBackupFolder`
    /// and `btnExtBackupFolderChoose` are absent in GKvX — they are string-kept.
    /// </summary>
    public sealed class BackupPageController : OptionsPageController
    {
        #region Design components
#pragma warning disable CS0649, IDE0044

        private IGroupBox _grpFileBackup;
        private IRadioButton _radFBNone;
        private IRadioButton _radFBOnlyPrev;
        private IRadioButton _radFBEachRevision;
        private ICheckBox _chkAutosave;
        private ILabel _lblMinutes;
        private ILabel _lblBackupRevisionsMaxCount;
        private INumericBox _numASMin;
        private INumericBox _numBackupRevisionsMaxCount;

#pragma warning restore CS0649, IDE0044
        #endregion

        public BackupPageController(IControlHost view, GlobalOptions options) : base(view, options)
        {
        }

        public override void SetLocale()
        {
            if (!AppHost.Instance.HasFeatureSupport(Feature.Mobile)) {
                GetControl<ITabPage>("pageComBackup").Text = LangMan.LS(LSID.FileBackup);
            }

            _grpFileBackup.Text = LangMan.LS(LSID.BackupOnSave);
            _radFBNone.Text = LangMan.LS(LSID.Not);
            _radFBOnlyPrev.Text = LangMan.LS(LSID.BackupOnlyPrev);
            _radFBEachRevision.Text = LangMan.LS(LSID.BackupEachRevision);

            _chkAutosave.Text = LangMan.LS(LSID.Autosave);
            _lblMinutes.Text = LangMan.LS(LSID.Minutes);
            _lblBackupRevisionsMaxCount.Text = LangMan.LS(LSID.BackupRevisionsMaxCount);

            if (!AppHost.Instance.HasFeatureSupport(Feature.Mobile)) {
                GetControl<ICheckBox>("chkExtBackupEnabled").Text = LangMan.LS(LSID.ExtendedBackup);
                GetControl<ILabel>("lblExtBackupFolder").Text = LangMan.LS(LSID.Folder);
                GetControl<IButton>("btnExtBackupFolderChoose").Text = LangMan.LS(LSID.DlgSelect);
            }
        }

        public override void UpdateView()
        {
            var backupOpts = fOptions.Backups;

            switch (backupOpts.FileBackup) {
                case FileBackup.fbNone:
                    _radFBNone.Checked = true;
                    break;
                case FileBackup.fbOnlyPrev:
                    _radFBOnlyPrev.Checked = true;
                    break;
                case FileBackup.fbEachRevision:
                    _radFBEachRevision.Checked = true;
                    break;
            }

            _chkAutosave.Checked = backupOpts.Autosave;
            _numASMin.Value = backupOpts.AutosaveInterval;
            _numBackupRevisionsMaxCount.Value = backupOpts.FileBackupEachRevisionMaxCount;

            if (!AppHost.Instance.HasFeatureSupport(Feature.Mobile)) {
                GetControl<ICheckBox>("chkExtBackupEnabled").Checked = backupOpts.ExtendedBackup;
                GetControl<ITextBox>("txtExtBackupFolder").Text = backupOpts.ExtendedFolder;
                CheckExtBackup();
            }
        }

        public override void AcceptChanges()
        {
            var backupOpts = fOptions.Backups;

            if (_radFBNone.Checked) {
                backupOpts.FileBackup = FileBackup.fbNone;
            } else if (_radFBOnlyPrev.Checked) {
                backupOpts.FileBackup = FileBackup.fbOnlyPrev;
            } else if (_radFBEachRevision.Checked) {
                backupOpts.FileBackup = FileBackup.fbEachRevision;
            }

            backupOpts.Autosave = _chkAutosave.Checked;
            backupOpts.AutosaveInterval = (int)_numASMin.Value;
            backupOpts.FileBackupEachRevisionMaxCount = (int)_numBackupRevisionsMaxCount.Value;

            if (!AppHost.Instance.HasFeatureSupport(Feature.Mobile)) {
                backupOpts.ExtendedBackup = GetControl<ICheckBox>("chkExtBackupEnabled").Checked;
                backupOpts.ExtendedFolder = GetControl<ITextBox>("txtExtBackupFolder").Text;
            }
        }

        public override void ResetDefaults()
        {
            fOptions.Backups.ResetDefaults();
            UpdateView();
        }

        public void CheckExtBackup()
        {
            var enable = GetControl<ICheckBox>("chkExtBackupEnabled").Checked;
            GetControl<ITextBox>("txtExtBackupFolder").Enabled = enable;
            GetControl<IButton>("btnExtBackupFolderChoose").Enabled = enable;
        }

        public async void SelectExtBackupFolder()
        {
            var selectedFolder = await AppHost.StdDialogs.SelectFolder(fOptions.Backups.ExtendedFolder);
            if (!string.IsNullOrEmpty(selectedFolder)) {
                GetControl<ITextBox>("txtExtBackupFolder").Text = selectedFolder;
            }
        }
    }
}
