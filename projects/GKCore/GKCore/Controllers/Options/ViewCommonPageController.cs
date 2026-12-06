/*
 *  GEDKeeper, the personal genealogical database editor.
 *  Copyright (C) 2009-2026 by Sergey V. Zhdanovskih.
 *
 *  Licensed under the GNU General Public License (GPL) v3.
 *  See LICENSE file in the project root for full license information.
 */

using GDModel;
using GKCore.Design;
using GKCore.Design.Controls;
using GKCore.Locales;
using GKCore.Options;

namespace GKCore.Controllers
{
    /// <summary>
    /// Page controller of the options dialog (pageViewCommon).
    /// The controls `chkAutoSortEvents` (GKv3 only) and `chkOverrideThemesFont`,
    /// `lblUIFontTitle`, `lblUIFont` (absent in GKvX) are string-kept.
    /// The control `chkShortenDateRanges` (a tree chart option, moved here on
    /// user request) is handled by this controller since 2026-12-06.
    /// </summary>
    public sealed class ViewCommonPageController : OptionsPageController
    {
        #region Design components
#pragma warning disable CS0649, IDE0044

        private IGroupBox _grpDateFormat;
        private IRadioButton _radDMY;
        private IRadioButton _radYMD;
        private ICheckBox _chkShowDatesSigns;
        private ICheckBox _chkShowDatesCalendar;
        private ICheckBox _chkLocalizedCalendarSignatures;
        private ICheckBox _chkShortenDateRanges;
        private ICheckBox _chkPlacesWithAddress;
        private ICheckBox _chkHighlightUnparented;
        private ICheckBox _chkHighlightUnmarried;
        private ICheckBox _chkAutoSortChildren;
        private ICheckBox _chkAutoSortSpouses;
        private ICheckBox _chkShowNumberOfSubstructures;

#pragma warning restore CS0649, IDE0044
        #endregion

        public ViewCommonPageController(IControlHost view, GlobalOptions options) : base(view, options)
        {
        }

        public override void SetLocale()
        {
            _grpDateFormat.Text = LangMan.LS(LSID.DateFormat);
            _radDMY.Text = LangMan.LS(LSID.DF_DD_MM_YYYY);
            _radYMD.Text = LangMan.LS(LSID.DF_YYYY_MM_DD);
            _chkShowDatesSigns.Text = LangMan.LS(LSID.ShowDatesSigns);
            _chkShowDatesCalendar.Text = LangMan.LS(LSID.ShowDatesCalendar);
            _chkLocalizedCalendarSignatures.Text = LangMan.LS(LSID.LocalizedCalendarSignaturesOptLabel);
            _chkShortenDateRanges.Text = LangMan.LS(LSID.ShortenDates);

            _chkPlacesWithAddress.Text = LangMan.LS(LSID.PlacesWithAddress);
            _chkHighlightUnparented.Text = LangMan.LS(LSID.HighlightUnparented);
            _chkHighlightUnmarried.Text = LangMan.LS(LSID.HighlightUnmarried);

            _chkAutoSortChildren.Text = LangMan.LS(LSID.AutoSortChildren);
            _chkAutoSortSpouses.Text = LangMan.LS(LSID.AutoSortSpouses);
            if (AppHost.Instance.HasFeatureSupport(Feature.DesktopV3)) {
                GetControl<ICheckBox>("chkAutoSortEvents").Text = LangMan.LS(LSID.AutoSortEvents);
            }

            _chkShowNumberOfSubstructures.Text = LangMan.LS(LSID.ShowNumberOfSubstructures);

            if (!IsTerm && !AppHost.Instance.HasFeatureSupport(Feature.Mobile)) {
                GetControl<ILabel>("lblUIFontTitle").Text = LangMan.LS(LSID.Font);
                GetControl<ICheckBox>("chkOverrideThemesFont").Text = LangMan.LS(LSID.OverrideThemesFont);
            }
        }

        public void UpdateUIFont()
        {
            var opts = fOptions;
            GetControl<ILabel>("lblUIFont").Text = $"{opts.DefFontName}, {opts.DefFontSize}";
        }

        public override void UpdateView()
        {
            switch (fOptions.DefDateFormat) {
                case DateFormat.dfDD_MM_YYYY:
                    _radDMY.Checked = true;
                    break;
                case DateFormat.dfYYYY_MM_DD:
                    _radYMD.Checked = true;
                    break;
            }

            _chkShowDatesCalendar.Checked = fOptions.ShowDatesCalendar;
            _chkShowDatesSigns.Checked = fOptions.ShowDatesSign;
            _chkLocalizedCalendarSignatures.Checked = fOptions.LocalizedCalendarSignatures;
            _chkShortenDateRanges.Checked = fOptions.TreeChartOptions.ShortenDates;

            _chkPlacesWithAddress.Checked = fOptions.PlacesWithAddress;

            var hasGridCellFormat = AppHost.Instance.HasFeatureSupport(Feature.GridCellFormat);
            _chkHighlightUnparented.Checked = fOptions.ListHighlightUnparentedPersons && hasGridCellFormat;
            _chkHighlightUnparented.Enabled = hasGridCellFormat;
            _chkHighlightUnmarried.Checked = fOptions.ListHighlightUnmarriedPersons && hasGridCellFormat;
            _chkHighlightUnmarried.Enabled = hasGridCellFormat;

            _chkAutoSortChildren.Checked = fOptions.AutoSortChildren;
            _chkAutoSortSpouses.Checked = fOptions.AutoSortSpouses;
            if (AppHost.Instance.HasFeatureSupport(Feature.DesktopV3)) {
                GetControl<ICheckBox>("chkAutoSortEvents").Checked = fOptions.AutoSortEvents;
            }

            _chkShowNumberOfSubstructures.Checked = fOptions.ShowNumberOfSubstructures;

            if (!IsTerm && !AppHost.Instance.HasFeatureSupport(Feature.Mobile)) {
                UpdateUIFont();
                GetControl<ICheckBox>("chkOverrideThemesFont").Checked = fOptions.OverrideThemesFont;
            }
        }

        public override void AcceptChanges()
        {
            if (_radDMY.Checked) {
                fOptions.DefDateFormat = DateFormat.dfDD_MM_YYYY;
            } else if (_radYMD.Checked) {
                fOptions.DefDateFormat = DateFormat.dfYYYY_MM_DD;
            }
            fOptions.ShowDatesCalendar = _chkShowDatesCalendar.Checked;
            fOptions.ShowDatesSign = _chkShowDatesSigns.Checked;
            fOptions.LocalizedCalendarSignatures = _chkLocalizedCalendarSignatures.Checked;
            fOptions.TreeChartOptions.ShortenDates = _chkShortenDateRanges.Checked;

            fOptions.PlacesWithAddress = _chkPlacesWithAddress.Checked;
            fOptions.ListHighlightUnparentedPersons = _chkHighlightUnparented.Checked;
            fOptions.ListHighlightUnmarriedPersons = _chkHighlightUnmarried.Checked;

            fOptions.AutoSortChildren = _chkAutoSortChildren.Checked;
            fOptions.AutoSortSpouses = _chkAutoSortSpouses.Checked;
            if (AppHost.Instance.HasFeatureSupport(Feature.DesktopV3)) {
                fOptions.AutoSortEvents = GetControl<ICheckBox>("chkAutoSortEvents").Checked;
            }

            fOptions.ShowNumberOfSubstructures = _chkShowNumberOfSubstructures.Checked;

            if (!IsTerm && !AppHost.Instance.HasFeatureSupport(Feature.Mobile)) {
                fOptions.OverrideThemesFont = GetControl<ICheckBox>("chkOverrideThemesFont").Checked;
            }
        }

        public override void ResetDefaults()
        {
            fOptions.DefDateFormat = DateFormat.dfDD_MM_YYYY;
            fOptions.ShowDatesCalendar = false;
            fOptions.ShowDatesSign = false;
            fOptions.LocalizedCalendarSignatures = false;
            fOptions.TreeChartOptions.ShortenDates = false;
            fOptions.PlacesWithAddress = false;
            fOptions.ListHighlightUnparentedPersons = false;
            fOptions.ListHighlightUnmarriedPersons = false;
            fOptions.AutoSortChildren = true;
            fOptions.AutoSortSpouses = false;
            fOptions.AutoSortEvents = false;
            fOptions.ShowNumberOfSubstructures = false;
            UpdateView();
        }
    }
}
