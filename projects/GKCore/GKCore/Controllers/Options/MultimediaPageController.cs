/*
 *  GEDKeeper, the personal genealogical database editor.
 *  Copyright (C) 2009-2026 by Sergey V. Zhdanovskih.
 *
 *  Licensed under the GNU General Public License (GPL) v3.
 *  See LICENSE file in the project root for full license information.
 */

using GKCore.Design;
using GKCore.Design.Controls;
using GKCore.Locales;
using GKCore.Media;
using GKCore.Options;

namespace GKCore.Controllers
{
    /// <summary>
    /// Pilot page controller of the options dialog (pageMultimedia).
    /// </summary>
    public sealed class MultimediaPageController : OptionsPageController
    {
        #region Design components
#pragma warning disable CS0649, IDE0044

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

#pragma warning restore CS0649, IDE0044
        #endregion

        public MultimediaPageController(IControlHost view, GlobalOptions options) : base(view, options)
        {
        }

        protected override void OnInitialize()
        {
            _cmbMediaStoreDefault.ReadOnly = true;
        }

        public override void SetLocale()
        {
            _chkRemovableMediaWarning.Text = LangMan.LS(LSID.RemovableMediaWarningOption);
            _chkEmbeddedMediaPlayer.Text = LangMan.LS(LSID.EmbeddedMediaPlayer);

            _chkAllowMediaDirectRefs.Text = LangMan.LS(LSID.AllowMediaDirectReferences);
            _chkAllowMediaStoreRelativeReferences.Text = LangMan.LS(LSID.AllowMediaRelativeReferences);

            _lblMediaStoreDefault.Text = LangMan.LS(LSID.MediaStoreDefault);

            var combo = _cmbMediaStoreDefault;
            combo.Clear();
            for (MediaStoreType mst = MediaStoreType.mstReference; mst <= MediaStoreType.mstURL; mst++) {
                var storeType = GKData.GKStoreTypes[(int)mst];
                combo.AddItem(LangMan.LS(storeType.Name), mst);
            }

            _chkAllowDeleteMediaFileFromStgArc.Text = LangMan.LS(LSID.AllowDeleteMediaFileFromStgArc);
            _chkAllowDeleteMediaFileFromRefs.Text = LangMan.LS(LSID.AllowDeleteMediaFileFromRefs);
            _chkDeleteMediaFileWithoutConfirm.Text = LangMan.LS(LSID.DeleteMediaFileWithoutConfirm);
            _chkHighlightInaccessibleFiles.Text = LangMan.LS(LSID.HighlightInaccessibleFiles);
        }

        public override void UpdateView()
        {
            _chkRemovableMediaWarning.Checked = fOptions.RemovableMediaWarning;

            var hasMediaPlayer = AppHost.Instance.HasFeatureSupport(Feature.MediaPlayer);
            _chkEmbeddedMediaPlayer.Checked = fOptions.EmbeddedMediaPlayer && hasMediaPlayer;
            _chkEmbeddedMediaPlayer.Enabled = hasMediaPlayer;

            _chkAllowMediaDirectRefs.Checked = fOptions.AllowMediaStoreReferences;
            _chkAllowMediaStoreRelativeReferences.Checked = fOptions.AllowMediaStoreRelativeReferences;
            _cmbMediaStoreDefault.SetSelectedTag<MediaStoreType>(fOptions.MediaStoreDefault);
            _chkAllowDeleteMediaFileFromStgArc.Checked = fOptions.AllowDeleteMediaFileFromStgArc;
            _chkAllowDeleteMediaFileFromRefs.Checked = fOptions.AllowDeleteMediaFileFromRefs;
            _chkDeleteMediaFileWithoutConfirm.Checked = fOptions.DeleteMediaFileWithoutConfirm;

            var hasGridCellFormat = AppHost.Instance.HasFeatureSupport(Feature.GridCellFormat);
            _chkHighlightInaccessibleFiles.Checked = fOptions.HighlightInaccessibleFiles && hasGridCellFormat;
            _chkHighlightInaccessibleFiles.Enabled = hasGridCellFormat;
        }

        public override void AcceptChanges()
        {
            fOptions.RemovableMediaWarning = _chkRemovableMediaWarning.Checked;
            fOptions.EmbeddedMediaPlayer = _chkEmbeddedMediaPlayer.Checked;
            fOptions.AllowMediaStoreReferences = _chkAllowMediaDirectRefs.Checked;
            fOptions.AllowMediaStoreRelativeReferences = _chkAllowMediaStoreRelativeReferences.Checked;
            fOptions.MediaStoreDefault = _cmbMediaStoreDefault.GetSelectedTag<MediaStoreType>();
            fOptions.AllowDeleteMediaFileFromStgArc = _chkAllowDeleteMediaFileFromStgArc.Checked;
            fOptions.AllowDeleteMediaFileFromRefs = _chkAllowDeleteMediaFileFromRefs.Checked;
            fOptions.DeleteMediaFileWithoutConfirm = _chkDeleteMediaFileWithoutConfirm.Checked;
            fOptions.HighlightInaccessibleFiles = _chkHighlightInaccessibleFiles.Checked;
        }

        public override void ResetDefaults()
        {
            fOptions.ResetDefaults_Media();
            UpdateView();
        }
    }
}
