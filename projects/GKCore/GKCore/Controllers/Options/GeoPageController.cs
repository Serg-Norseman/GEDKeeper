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
    /// Page controller of the options dialog (pageGeo).
    /// The geocoder and search country combos previously belonged to the common
    /// options; the location checkboxes previously belonged to the specials.
    /// Note: `ReversePlaceEntitiesOrder` was not reset by defaults before either.
    /// </summary>
    public sealed class GeoPageController : OptionsPageController
    {
        #region Design components
#pragma warning disable CS0649, IDE0044

        private ILabel _lblGeocoder;
        private IComboBox _cmbGeocoder;
        private ILabel _lblGeoSearchCountry;
        private IComboBox _cmbGeoSearchCountry;
        private ICheckBox _chkExtendedLocations;
        private ICheckBox _chkELAbbreviatedNames;
        private ICheckBox _chkReversePlacesOrder;
        private ICheckBox _chkSearchPlacesWithoutCoords;

#pragma warning restore CS0649, IDE0044
        #endregion

        public GeoPageController(IControlHost view, GlobalOptions options) : base(view, options)
        {
        }

        protected override void OnInitialize()
        {
            _cmbGeocoder.ReadOnly = true;
            _cmbGeoSearchCountry.ReadOnly = true;

            var combo = _cmbGeoSearchCountry;
            combo.Clear();
            foreach (var ci in GKUtils.GetCountries()) {
                combo.Add(ci);
            }
        }

        public override void SetLocale()
        {
            _lblGeocoder.Text = LangMan.LS(LSID.Geocoder);
            _lblGeoSearchCountry.Text = LangMan.LS(LSID.GeoSearchCountryRestriction);
            _chkExtendedLocations.Text = LangMan.LS(LSID.ExtendedLocations);
            _chkELAbbreviatedNames.Text = LangMan.LS(LSID.EL_AbbreviatedNames);
            _chkReversePlacesOrder.Text = LangMan.LS(LSID.ReversePlacesOrder);
            _chkSearchPlacesWithoutCoords.Text = LangMan.LS(LSID.SearchPlacesWithoutCoords);
        }

        public override void UpdateView()
        {
            _cmbGeocoder.Text = fOptions.Geocoder;
            _cmbGeoSearchCountry.Text = fOptions.GeoSearchCountry;

            _chkExtendedLocations.Checked = fOptions.ExtendedLocations;
            _chkELAbbreviatedNames.Checked = fOptions.EL_AbbreviatedNames;
            _chkReversePlacesOrder.Checked = fOptions.ReversePlaceEntitiesOrder;
            _chkSearchPlacesWithoutCoords.Checked = fOptions.SearchPlacesWithoutCoords;
        }

        public override void AcceptChanges()
        {
            fOptions.Geocoder = _cmbGeocoder.Text;
            fOptions.GeoSearchCountry = _cmbGeoSearchCountry.Text;

            fOptions.ExtendedLocations = _chkExtendedLocations.Checked;
            fOptions.EL_AbbreviatedNames = _chkELAbbreviatedNames.Checked;
            fOptions.ReversePlaceEntitiesOrder = _chkReversePlacesOrder.Checked;
            fOptions.SearchPlacesWithoutCoords = _chkSearchPlacesWithoutCoords.Checked;
        }

        public override void ResetDefaults()
        {
            fOptions.Geocoder = "Google";
            fOptions.GeoSearchCountry = string.Empty;
            fOptions.ExtendedLocations = false;
            fOptions.EL_AbbreviatedNames = true;
            fOptions.SearchPlacesWithoutCoords = false;
            UpdateView();
        }
    }
}
