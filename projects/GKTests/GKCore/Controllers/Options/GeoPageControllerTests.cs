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
    public class GeoPageControllerTests : ControllerTest
    {
        private IComboBox _cmbGeocoder;
        private IComboBox _cmbGeoSearchCountry;
        private ICheckBox _chkExtendedLocations;
        private ICheckBox _chkReversePlacesOrder;

        private IOptionsDlg CreateMockView()
        {
            var view = Substitute.For<IOptionsDlg>();

            SubstituteControl<ILabel>(view, "lblGeocoder");
            _cmbGeocoder = SubstCtl<IComboBox>(view, "cmbGeocoder");
            SubstituteControl<ILabel>(view, "lblGeoSearchCountry");
            _cmbGeoSearchCountry = SubstCtl<IComboBox>(view, "cmbGeoSearchCountry");
            _chkExtendedLocations = SubstCtl<ICheckBox>(view, "chkExtendedLocations");
            SubstituteControl<ICheckBox>(view, "chkELAbbreviatedNames");
            _chkReversePlacesOrder = SubstCtl<ICheckBox>(view, "chkReversePlacesOrder");
            SubstituteControl<ICheckBox>(view, "chkSearchPlacesWithoutCoords");

            return view;
        }

        [Test]
        public void Test_LocationsOptions()
        {
            IOptionsDlg view = CreateMockView();
            var controller = new GeoPageController(view, GlobalOptions.Instance);

            controller.Init();
            controller.UpdateView();

            _chkExtendedLocations.Checked = true;
            _chkReversePlacesOrder.Checked = true;
            _cmbGeocoder.Text = "OSM";
            _cmbGeoSearchCountry.Text = "Russia";

            controller.AcceptChanges();

            Assert.IsTrue(GlobalOptions.Instance.ExtendedLocations);
            Assert.IsTrue(GlobalOptions.Instance.ReversePlaceEntitiesOrder);
            Assert.AreEqual("OSM", GlobalOptions.Instance.Geocoder);
            Assert.AreEqual("Russia", GlobalOptions.Instance.GeoSearchCountry);

            controller.ResetDefaults();
            Assert.IsFalse(GlobalOptions.Instance.ExtendedLocations);
            Assert.IsTrue(GlobalOptions.Instance.EL_AbbreviatedNames);
        }
    }
}
