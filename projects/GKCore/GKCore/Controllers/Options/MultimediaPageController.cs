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
        private ILabel _lblSlideshowInterval;
        private INumericBox _numSlideshowInterval;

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
            var mediaStoreDefault = combo.GetSelectedTag<MediaStoreType>();
            combo.Clear();
            for (MediaStoreType mst = MediaStoreType.mstReference; mst <= MediaStoreType.mstURL; mst++) {
                var storeType = GKData.GKStoreTypes[(int)mst];
                combo.AddItem(LangMan.LS(storeType.Name), mst);
            }
            combo.SetSelectedTag(mediaStoreDefault);

            _chkAllowDeleteMediaFileFromStgArc.Text = LangMan.LS(LSID.AllowDeleteMediaFileFromStgArc);
            _chkAllowDeleteMediaFileFromRefs.Text = LangMan.LS(LSID.AllowDeleteMediaFileFromRefs);
            _chkDeleteMediaFileWithoutConfirm.Text = LangMan.LS(LSID.DeleteMediaFileWithoutConfirm);
            _chkHighlightInaccessibleFiles.Text = LangMan.LS(LSID.HighlightInaccessibleFiles);

            _lblSlideshowInterval.Text = LangMan.LS(LSID.SlideshowInterval);
        }

        public override void UpdateView()
        {
            var mediaOptions = fOptions.Multimedia;

            _chkRemovableMediaWarning.Checked = mediaOptions.RemovableMediaWarning;

            var hasMediaPlayer = AppHost.Instance.HasFeatureSupport(Feature.MediaPlayer);
            _chkEmbeddedMediaPlayer.Checked = mediaOptions.EmbeddedMediaPlayer && hasMediaPlayer;
            _chkEmbeddedMediaPlayer.Enabled = hasMediaPlayer;

            _chkAllowMediaDirectRefs.Checked = mediaOptions.AllowMediaStoreReferences;
            _chkAllowMediaStoreRelativeReferences.Checked = mediaOptions.AllowMediaStoreRelativeReferences;
            _cmbMediaStoreDefault.SetSelectedTag<MediaStoreType>(mediaOptions.MediaStoreDefault);
            _chkAllowDeleteMediaFileFromStgArc.Checked = mediaOptions.AllowDeleteMediaFileFromStgArc;
            _chkAllowDeleteMediaFileFromRefs.Checked = mediaOptions.AllowDeleteMediaFileFromRefs;
            _chkDeleteMediaFileWithoutConfirm.Checked = mediaOptions.DeleteMediaFileWithoutConfirm;

            var hasGridCellFormat = AppHost.Instance.HasFeatureSupport(Feature.GridCellFormat);
            _chkHighlightInaccessibleFiles.Checked = mediaOptions.HighlightInaccessibleFiles && hasGridCellFormat;
            _chkHighlightInaccessibleFiles.Enabled = hasGridCellFormat;

            _numSlideshowInterval.Value = mediaOptions.SlideshowInterval;
        }

        public override void AcceptChanges()
        {
            var mediaOptions = fOptions.Multimedia;

            mediaOptions.RemovableMediaWarning = _chkRemovableMediaWarning.Checked;
            mediaOptions.EmbeddedMediaPlayer = _chkEmbeddedMediaPlayer.Checked;
            mediaOptions.AllowMediaStoreReferences = _chkAllowMediaDirectRefs.Checked;
            mediaOptions.AllowMediaStoreRelativeReferences = _chkAllowMediaStoreRelativeReferences.Checked;
            mediaOptions.MediaStoreDefault = _cmbMediaStoreDefault.GetSelectedTag<MediaStoreType>();
            mediaOptions.AllowDeleteMediaFileFromStgArc = _chkAllowDeleteMediaFileFromStgArc.Checked;
            mediaOptions.AllowDeleteMediaFileFromRefs = _chkAllowDeleteMediaFileFromRefs.Checked;
            mediaOptions.DeleteMediaFileWithoutConfirm = _chkDeleteMediaFileWithoutConfirm.Checked;
            mediaOptions.HighlightInaccessibleFiles = _chkHighlightInaccessibleFiles.Checked;
            mediaOptions.SlideshowInterval = (int)_numSlideshowInterval.Value;
        }

        public override void ResetDefaults()
        {
            fOptions.Multimedia.ResetDefaults();
            UpdateView();
        }
    }
}
