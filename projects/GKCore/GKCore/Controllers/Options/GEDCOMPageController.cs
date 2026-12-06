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
using GKCore.Options;

namespace GKCore.Controllers
{
    /// <summary>
    /// Page controller of the options dialog (pageGEDCOM).
    /// Absorbed the GEDCOM part of the former specials cluster and the charset
    /// detection option (moved here from the common page).
    /// </summary>
    public sealed class GEDCOMPageController : OptionsPageController
    {
        #region Design components
#pragma warning disable CS0649, IDE0044

        private ICheckBox _chkCharsetDetection;
        private ICheckBox _chkDisableNonStdFeatures;
        private ICheckBox _chkEnableStdValidation;
        private ICheckBox _chkUseExtendedNotes;
        private ICheckBox _chkKeepRichNames;
        private ICheckBox _chkFilesOverwriteWarn;

#pragma warning restore CS0649, IDE0044
        #endregion

        public GEDCOMPageController(IControlHost view, GlobalOptions options) : base(view, options)
        {
        }

        public override void SetLocale()
        {
            _chkCharsetDetection.Text = LangMan.LS(LSID.CharsetDetection);
            _chkDisableNonStdFeatures.Text = LangMan.LS(LSID.DisableNonStdFeatures);
            _chkEnableStdValidation.Text = LangMan.LS(LSID.GEDCOMValidation);
            _chkUseExtendedNotes.Text = LangMan.LS(LSID.UseExtendedNotes);
            _chkKeepRichNames.Text = LangMan.LS(LSID.KeepRichNames);
            _chkFilesOverwriteWarn.Text = LangMan.LS(LSID.FilesOverwriteWarn);
        }

        public override void UpdateView()
        {
            _chkCharsetDetection.Checked = fOptions.CharsetDetection;
            _chkDisableNonStdFeatures.Checked = fOptions.DisableNonStdFeatures;
            _chkEnableStdValidation.Checked = fOptions.EnableStdValidation;

            var isMobile = AppHost.Instance.HasFeatureSupport(Feature.Mobile);
            _chkUseExtendedNotes.Checked = fOptions.UseExtendedNotes && !isMobile;
            _chkUseExtendedNotes.Visible = !isMobile;
            _chkKeepRichNames.Checked = fOptions.KeepRichNames && !isMobile;
            _chkKeepRichNames.Visible = !isMobile;

            var hasOverwritePrompt = AppHost.Instance.HasFeatureSupport(Feature.OverwritePrompt);
            _chkFilesOverwriteWarn.Checked = fOptions.FilesOverwriteWarn && hasOverwritePrompt;
            _chkFilesOverwriteWarn.Enabled = hasOverwritePrompt;
        }

        public override void AcceptChanges()
        {
            fOptions.CharsetDetection = _chkCharsetDetection.Checked;
            fOptions.DisableNonStdFeatures = _chkDisableNonStdFeatures.Checked;
            fOptions.EnableStdValidation = _chkEnableStdValidation.Checked;

            fOptions.UseExtendedNotes = _chkUseExtendedNotes.Checked;
            fOptions.KeepRichNames = _chkKeepRichNames.Checked;

            fOptions.FilesOverwriteWarn = _chkFilesOverwriteWarn.Checked;
        }

        public override void ResetDefaults()
        {
            fOptions.CharsetDetection = false;
            fOptions.UseExtendedNotes = false;
            fOptions.KeepRichNames = true;
            fOptions.FilesOverwriteWarn = true;
            UpdateView();
        }
    }
}
