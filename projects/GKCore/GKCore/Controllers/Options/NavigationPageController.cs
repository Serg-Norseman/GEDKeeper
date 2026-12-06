/*
 *  GEDKeeper, the personal genealogical database editor.
 *  Copyright (C) 2009-2026 by Sergey V. Zhdanovskih.
 *
 *  Licensed under the GNU General Public License (GPL) v3.
 *  See LICENSE file in the project root for full license information.
 */

using GKCore.Design;
using GKCore.Design.Controls;
using GKCore.Filters;
using GKCore.Locales;
using GKCore.Options;

namespace GKCore.Controllers
{
    /// <summary>
    /// Page controller of the options dialog (pageNavigation).
    /// The controls `chkSourceFilterChecksEvents` and `chkConvenientSourcesFormat`
    /// exist only in GKv3 — they are string-kept.
    /// </summary>
    public sealed class NavigationPageController : OptionsPageController
    {
        #region Design components
#pragma warning disable CS0649, IDE0044

        private ICheckBox _chkUseSurnamesInPSF;
        private ICheckBox _chkUseBirthDatesInPSF;
        private ILabel _lblMatchPatternMethod;
        private IComboBox _cmbMatchPatternMethod;
        private ICheckBox _chkSAFByAllNames;

#pragma warning restore CS0649, IDE0044
        #endregion

        public NavigationPageController(IControlHost view, GlobalOptions options) : base(view, options)
        {
        }

        protected override void OnInitialize()
        {
            _cmbMatchPatternMethod.ReadOnly = true;
        }

        public override void SetLocale()
        {
            _chkUseSurnamesInPSF.Text = LangMan.LS(LSID.UseSurnamesInPersonSelectionFilter);
            _chkUseBirthDatesInPSF.Text = LangMan.LS(LSID.UseBirthDatesInPersonSelectionFilter);
            _lblMatchPatternMethod.Text = LangMan.LS(LSID.MatchPatternMethod);
            _chkSAFByAllNames.Text = LangMan.LS(LSID.SearchAndFilterByAllNames);

            if (AppHost.Instance.HasFeatureSupport(Feature.DesktopV3)) {
                GetControl<ICheckBox>("chkSourceFilterChecksEvents").Text = LangMan.LS(LSID.SourceFilteringAlsoChecksEvents);
                GetControl<ICheckBox>("chkConvenientSourcesFormat").Text = LangMan.LS(LSID.ConvenientSourcesFormat);
            }
        }

        public override void UpdateView()
        {
            _chkUseSurnamesInPSF.Checked = fOptions.UseSurnamesInPersonSelectionFilter;
            _chkUseBirthDatesInPSF.Checked = fOptions.UseBirthDatesInPersonSelectionFilter;

            var combo = _cmbMatchPatternMethod;
            combo.Clear();
            for (MatchPatternMethod itm = MatchPatternMethod.RegEx; itm <= MatchPatternMethod.Fast; itm++) {
                combo.AddItem(LangMan.LS(GKData.MatchPatterns[(int)itm].Name), itm);
            }
            combo.SetSelectedTag(fOptions.MatchPatternMethod);

            _chkSAFByAllNames.Checked = fOptions.SearchAndFilterByAllNames;

            if (AppHost.Instance.HasFeatureSupport(Feature.DesktopV3)) {
                GetControl<ICheckBox>("chkSourceFilterChecksEvents").Checked = fOptions.SourceFilterChecksEvents;
                GetControl<ICheckBox>("chkConvenientSourcesFormat").Checked = fOptions.ConvenientSourcesFormat;
            }
        }

        public override void AcceptChanges()
        {
            fOptions.UseSurnamesInPersonSelectionFilter = _chkUseSurnamesInPSF.Checked;
            fOptions.UseBirthDatesInPersonSelectionFilter = _chkUseBirthDatesInPSF.Checked;
            fOptions.MatchPatternMethod = _cmbMatchPatternMethod.GetSelectedTag<MatchPatternMethod>();
            fOptions.SearchAndFilterByAllNames = _chkSAFByAllNames.Checked;

            if (AppHost.Instance.HasFeatureSupport(Feature.DesktopV3)) {
                fOptions.SourceFilterChecksEvents = GetControl<ICheckBox>("chkSourceFilterChecksEvents").Checked;
                fOptions.ConvenientSourcesFormat = GetControl<ICheckBox>("chkConvenientSourcesFormat").Checked;
            }
        }

        public override void ResetDefaults()
        {
            fOptions.UseSurnamesInPersonSelectionFilter = false;
            fOptions.UseBirthDatesInPersonSelectionFilter = false;
            fOptions.MatchPatternMethod = MatchPatternMethod.RegEx;
            fOptions.SearchAndFilterByAllNames = false;
            fOptions.SourceFilterChecksEvents = false;
            fOptions.ConvenientSourcesFormat = false;
            UpdateView();
        }
    }
}
