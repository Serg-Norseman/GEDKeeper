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
    public class ViewCommonPageControllerTests : ControllerTest
    {
        private ICheckBox _chkPlacesWithAddress;

        private IOptionsDlg CreateMockView()
        {
            var view = Substitute.For<IOptionsDlg>();

            SubstituteControl<IGroupBox>(view, "grpDateFormat");
            SubstituteControl<IRadioButton>(view, "radDMY");
            SubstituteControl<IRadioButton>(view, "radYMD");
            SubstituteControl<ICheckBox>(view, "chkShowDatesSigns");
            SubstituteControl<ICheckBox>(view, "chkShowDatesCalendar");
            SubstituteControl<ICheckBox>(view, "chkLocalizedCalendarSignatures");
            SubstituteControl<ICheckBox>(view, "chkShortenDateRanges");
            _chkPlacesWithAddress = SubstCtl<ICheckBox>(view, "chkPlacesWithAddress");
            SubstituteControl<ICheckBox>(view, "chkHighlightUnparented");
            SubstituteControl<ICheckBox>(view, "chkHighlightUnmarried");
            SubstituteControl<ICheckBox>(view, "chkAutoSortChildren");
            SubstituteControl<ICheckBox>(view, "chkAutoSortSpouses");
            SubstituteControl<ICheckBox>(view, "chkAutoSortEvents");
            SubstituteControl<ICheckBox>(view, "chkShowNumberOfSubstructures");

            return view;
        }

        [Test]
        public void Test_PlacesWithAddress()
        {
            IOptionsDlg view = CreateMockView();
            var controller = new ViewCommonPageController(view, GlobalOptions.Instance);

            controller.Init();
            controller.UpdateView();

            _chkPlacesWithAddress.Checked = true;

            controller.AcceptChanges();

            Assert.IsTrue(GlobalOptions.Instance.PlacesWithAddress);

            controller.ResetDefaults();
            Assert.IsFalse(GlobalOptions.Instance.PlacesWithAddress);
        }
    }
}
