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
    public class TreePersonsPageControllerTests : ControllerTest
    {
        private ICheckBox _chkSurname;
        private ICheckBox _chkExtendedTree;

        private IOptionsDlg CreateMockView()
        {
            var view = Substitute.For<IOptionsDlg>();

            SubstituteControl<ITabPage>(view, "pageTreePersons");
            _chkSurname = SubstCtl<ICheckBox>(view, "chkSurname");
            SubstituteControl<ICheckBox>(view, "chkTreeSurnameFirst");
            SubstituteControl<ICheckBox>(view, "chkName");
            SubstituteControl<ICheckBox>(view, "chkPatronymic");
            SubstituteControl<ICheckBox>(view, "chkDiffLines");
            SubstituteControl<ICheckBox>(view, "chkBirthDate");
            SubstituteControl<ICheckBox>(view, "chkDeathDate");
            SubstituteControl<ICheckBox>(view, "chkOnlyYears");
            SubstituteControl<ICheckBox>(view, "chkShowAge");
            SubstituteControl<ICheckBox>(view, "chkDateDesignations");
            SubstituteControl<ICheckBox>(view, "chkUseAdditionalDates");
            SubstituteControl<ICheckBox>(view, "chkMarriagesDates");
            SubstituteControl<ICheckBox>(view, "chkKinship");
            SubstituteControl<ICheckBox>(view, "chkSignsVisible");
            SubstituteControl<ICheckBox>(view, "chkTreeDecorative");
            SubstituteControl<ICheckBox>(view, "chkPortraitsVisible");
            SubstituteControl<ICheckBox>(view, "chkDefaultPortraits");
            SubstituteControl<ICheckBox>(view, "chkInvertedTree");
            SubstituteControl<ICheckBox>(view, "chkChildlessExclude");
            SubstituteControl<ICheckBox>(view, "chkShowPlaces");
            SubstituteControl<ICheckBox>(view, "chkSeparateDAPLines");
            SubstituteControl<ICheckBox>(view, "chkOnlyLocality");
            SubstituteControl<ICheckBox>(view, "chkHideUnknownSpouses");
            SubstituteControl<ICheckBox>(view, "chkCheckTreeSize");
            SubstituteControl<ICheckBox>(view, "chkDottedLinesOfAdoptedChildren");
            SubstituteControl<ICheckBox>(view, "chkDottedLinesOfDivorcedSpouses");
            SubstituteControl<ICheckBox>(view, "chkBoldNames");
            SubstituteControl<ICheckBox>(view, "chkFullNameOnOneLine");
            SubstituteControl<ICheckBox>(view, "chkMinimizingWidth");
            SubstituteControl<ICheckBox>(view, "chkURNotesVisible");
            SubstituteControl<ICheckBox>(view, "chkShortenDateRanges");
            SubstituteControl<ICheckBox>(view, "chkSameCardsWidth");
            SubstituteControl<ICheckBox>(view, "chkMourningEdges");
            _chkExtendedTree = SubstCtl<ICheckBox>(view, "chkExtendedTree");
            SubstituteControl<ICheckBox>(view, "chkUseInlineImagesInSvg");
            SubstituteControl<ICheckBox>(view, "chkMultipleSpouseLines");

            return view;
        }

        [Test]
        public void Test_TreePersonsOptions()
        {
            IOptionsDlg view = CreateMockView();
            var controller = new TreePersonsPageController(view, GlobalOptions.Instance);

            controller.Init();
            controller.UpdateView();

            _chkSurname.Checked = true;
            _chkExtendedTree.Checked = true;
            controller.ChangeTreeChartOption();

            controller.AcceptChanges();

            Assert.IsTrue(GlobalOptions.Instance.TreeChartOptions.FamilyVisible);
            Assert.IsTrue(GlobalOptions.Instance.TreeChartOptions.ExtendedTree);

            controller.ResetDefaults();
            Assert.IsTrue(GlobalOptions.Instance.TreeChartOptions.FamilyVisible);
            Assert.IsFalse(GlobalOptions.Instance.TreeChartOptions.ExtendedTree);
        }
    }
}
