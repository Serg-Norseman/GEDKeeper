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
    /// Page controller of the options dialog (pageTreePersons).
    /// The control `chkMultipleSpouseLines` exists only in GKv3 — string-kept.
    /// </summary>
    public sealed class TreePersonsPageController : OptionsPageController
    {
        #region Design components
#pragma warning disable CS0649, IDE0044

        private ICheckBox _chkSurname;
        private ICheckBox _chkTreeSurnameFirst;
        private ICheckBox _chkName;
        private ICheckBox _chkPatronymic;
        private ICheckBox _chkDiffLines;
        private ICheckBox _chkBirthDate;
        private ICheckBox _chkDeathDate;
        private ICheckBox _chkOnlyYears;
        private ICheckBox _chkShowAge;
        private ICheckBox _chkDateDesignations;
        private ICheckBox _chkUseAdditionalDates;
        private ICheckBox _chkMarriagesDates;
        private ICheckBox _chkKinship;
        private ICheckBox _chkSignsVisible;
        private ICheckBox _chkTreeDecorative;
        private ICheckBox _chkPortraitsVisible;
        private ICheckBox _chkDefaultPortraits;
        private ICheckBox _chkInvertedTree;
        private ICheckBox _chkChildlessExclude;
        private ICheckBox _chkShowPlaces;
        private ICheckBox _chkSeparateDAPLines;
        private ICheckBox _chkOnlyLocality;
        private ICheckBox _chkHideUnknownSpouses;
        private ICheckBox _chkCheckTreeSize;
        private ICheckBox _chkDottedLinesOfAdoptedChildren;
        private ICheckBox _chkDottedLinesOfDivorcedSpouses;
        private ICheckBox _chkBoldNames;
        private ICheckBox _chkFullNameOnOneLine;
        private ICheckBox _chkMinimizingWidth;
        private ICheckBox _chkURNotesVisible;
        private ICheckBox _chkSameCardsWidth;
        private ICheckBox _chkMourningEdges;
        private ICheckBox _chkExtendedTree;
        private ICheckBox _chkUseInlineImagesInSvg;

#pragma warning restore CS0649, IDE0044
        #endregion

        public TreePersonsPageController(IControlHost view, GlobalOptions options) : base(view, options)
        {
        }

        public override void SetLocale()
        {
            GetControl<ITabPage>("pageTreePersons").Text = LangMan.LS(LSID.ViewTree);

            _chkSurname.Text = LangMan.LS(LSID.Surname);
            _chkTreeSurnameFirst.Text = LangMan.LS(LSID.SurnameFirstInOrder);
            _chkName.Text = LangMan.LS(LSID.GivenName);
            _chkPatronymic.Text = LangMan.LS(LSID.Patronymic);
            _chkDiffLines.Text = LangMan.LS(LSID.DiffLines);
            _chkBirthDate.Text = LangMan.LS(LSID.BirthDate);
            _chkDeathDate.Text = LangMan.LS(LSID.DeathDate);
            _chkOnlyYears.Text = LangMan.LS(LSID.OnlyYears);
            _chkShowAge.Text = LangMan.LS(LSID.ShowAge);
            _chkDateDesignations.Text = LangMan.LS(LSID.DateDesignations);
            _chkUseAdditionalDates.Text = LangMan.LS(LSID.UseAdditionalDates);
            _chkMarriagesDates.Text = LangMan.LS(LSID.MarriagesDates);
            _chkKinship.Text = LangMan.LS(LSID.Kinship);
            _chkSignsVisible.Text = LangMan.LS(LSID.SignsVisible);
            _chkTreeDecorative.Text = LangMan.LS(LSID.TreeDecorative);
            _chkPortraitsVisible.Text = LangMan.LS(LSID.PortraitsVisible);
            _chkDefaultPortraits.Text = LangMan.LS(LSID.DefaultPortraits);
            _chkInvertedTree.Text = LangMan.LS(LSID.InvertedTree);
            _chkChildlessExclude.Text = LangMan.LS(LSID.ChildlessExclude);
            _chkShowPlaces.Text = LangMan.LS(LSID.ShowPlaces);
            _chkSeparateDAPLines.Text = LangMan.LS(LSID.SeparateDatesAndPlacesLines);
            _chkOnlyLocality.Text = LangMan.LS(LSID.OnlyLocality);
            _chkHideUnknownSpouses.Text = LangMan.LS(LSID.HideUnknownSpouses);
            _chkCheckTreeSize.Text = LangMan.LS(LSID.CheckTreeSize);
            _chkDottedLinesOfAdoptedChildren.Text = LangMan.LS(LSID.DottedLinesOfAdoptedChildren);
            _chkDottedLinesOfDivorcedSpouses.Text = LangMan.LS(LSID.DottedLinesOfCommonLawSpouses);
            _chkBoldNames.Text = LangMan.LS(LSID.BoldNames);
            _chkFullNameOnOneLine.Text = LangMan.LS(LSID.FullNameOnOneLine);
            _chkMinimizingWidth.Text = LangMan.LS(LSID.MinimizingWidth);
            _chkURNotesVisible.Text = LangMan.LS(LSID.ShowTreeNotes);
            _chkSameCardsWidth.Text = LangMan.LS(LSID.SameCardsWidth);
            _chkMourningEdges.Text = LangMan.LS(LSID.MourningEdges);
            _chkExtendedTree.Text = LangMan.LS(LSID.ExtendedTree);
            _chkUseInlineImagesInSvg.Text = LangMan.LS(LSID.UseInlineImagesInSvg);

            if (AppHost.Instance.HasFeatureSupport(Feature.DesktopV3)) {
                GetControl<ICheckBox>("chkMultipleSpouseLines").Text = LangMan.LS(LSID.MultipleSpouseLines);
            }
        }

        public void ChangeTreeChartOption()
        {
            _chkSeparateDAPLines.Enabled = _chkShowPlaces.Checked;
            _chkOnlyLocality.Enabled = _chkShowPlaces.Checked;

            _chkDefaultPortraits.Enabled = _chkPortraitsVisible.Checked;

            _chkDiffLines.Enabled = _chkName.Checked && _chkPatronymic.Checked;

            _chkOnlyYears.Enabled = _chkBirthDate.Checked && _chkDeathDate.Checked;

            bool fullNameOnOneLine = _chkFullNameOnOneLine.Checked;
            _chkSurname.Enabled = !fullNameOnOneLine;
            _chkName.Enabled = !fullNameOnOneLine;
            _chkPatronymic.Enabled = !fullNameOnOneLine;
            _chkDiffLines.Enabled = !fullNameOnOneLine;
        }

        public override void UpdateView()
        {
            _chkSurname.Checked = fOptions.TreeChartOptions.FamilyVisible;
            _chkName.Checked = fOptions.TreeChartOptions.NameVisible;
            _chkPatronymic.Checked = fOptions.TreeChartOptions.PatronymicVisible;
            _chkDiffLines.Checked = fOptions.TreeChartOptions.DiffLines;
            _chkBirthDate.Checked = fOptions.TreeChartOptions.BirthDateVisible;
            _chkDeathDate.Checked = fOptions.TreeChartOptions.DeathDateVisible;
            _chkOnlyYears.Checked = fOptions.TreeChartOptions.OnlyYears;
            _chkMarriagesDates.Checked = fOptions.TreeChartOptions.MarriagesDates;
            _chkKinship.Checked = fOptions.TreeChartOptions.Kinship;
            _chkSignsVisible.Checked = fOptions.TreeChartOptions.SignsVisible;
            _chkTreeDecorative.Checked = fOptions.TreeChartOptions.Decorative;
            _chkPortraitsVisible.Checked = fOptions.TreeChartOptions.PortraitsVisible;
            _chkDefaultPortraits.Checked = fOptions.TreeChartOptions.DefaultPortraits;
            _chkInvertedTree.Checked = fOptions.TreeChartOptions.InvertedTree;
            _chkChildlessExclude.Checked = fOptions.TreeChartOptions.ChildlessExclude;
            _chkShowPlaces.Checked = fOptions.TreeChartOptions.ShowPlaces;
            _chkHideUnknownSpouses.Checked = fOptions.TreeChartOptions.HideUnknownSpouses;
            _chkCheckTreeSize.Checked = fOptions.CheckTreeSize;
            _chkDottedLinesOfAdoptedChildren.Checked = fOptions.TreeChartOptions.DottedLinesOfAdoptedChildren;
            _chkDottedLinesOfDivorcedSpouses.Checked = fOptions.TreeChartOptions.DottedLinesOfCommonLawSpouses;
            _chkSeparateDAPLines.Checked = fOptions.TreeChartOptions.SeparateDatesAndPlacesLines;
            _chkOnlyLocality.Checked = fOptions.TreeChartOptions.OnlyLocality;
            _chkBoldNames.Checked = fOptions.TreeChartOptions.BoldNames;
            _chkMinimizingWidth.Checked = fOptions.TreeChartOptions.MinimizingWidth;
            _chkShowAge.Checked = fOptions.TreeChartOptions.AgeVisible;
            _chkTreeSurnameFirst.Checked = fOptions.TreeChartOptions.SurnameFirstInOrder;
            _chkURNotesVisible.Checked = fOptions.TreeChartOptions.URNotesVisible;
            _chkSameCardsWidth.Checked = fOptions.TreeChartOptions.SameCardsWidth;
            _chkFullNameOnOneLine.Checked = fOptions.TreeChartOptions.FullNameOnOneLine;
            _chkDateDesignations.Checked = fOptions.TreeChartOptions.DateDesignations;
            _chkMourningEdges.Checked = fOptions.TreeChartOptions.MourningEdges;
            _chkUseAdditionalDates.Checked = fOptions.TreeChartOptions.UseAdditionalDates;

            if (AppHost.Instance.HasFeatureSupport(Feature.DesktopV3)) {
                GetControl<ICheckBox>("chkMultipleSpouseLines").Checked = fOptions.TreeChartOptions.MultipleSpouseLines;
            }

            _chkUseInlineImagesInSvg.Checked = fOptions.TreeChartOptions.UseInlineImagesInSvg;
            _chkExtendedTree.Checked = fOptions.TreeChartOptions.ExtendedTree;

            ChangeTreeChartOption();
        }

        public override void AcceptChanges()
        {
            fOptions.TreeChartOptions.FamilyVisible = _chkSurname.Checked;
            fOptions.TreeChartOptions.NameVisible = _chkName.Checked;
            fOptions.TreeChartOptions.PatronymicVisible = _chkPatronymic.Checked;
            fOptions.TreeChartOptions.DiffLines = _chkDiffLines.Checked;
            fOptions.TreeChartOptions.BirthDateVisible = _chkBirthDate.Checked;
            fOptions.TreeChartOptions.DeathDateVisible = _chkDeathDate.Checked;
            fOptions.TreeChartOptions.OnlyYears = _chkOnlyYears.Checked;
            fOptions.TreeChartOptions.MarriagesDates = _chkMarriagesDates.Checked;
            fOptions.TreeChartOptions.Kinship = _chkKinship.Checked;
            fOptions.TreeChartOptions.SignsVisible = _chkSignsVisible.Checked;
            fOptions.TreeChartOptions.Decorative = _chkTreeDecorative.Checked;
            fOptions.TreeChartOptions.PortraitsVisible = _chkPortraitsVisible.Checked;
            fOptions.TreeChartOptions.DefaultPortraits = _chkDefaultPortraits.Checked;
            fOptions.TreeChartOptions.InvertedTree = _chkInvertedTree.Checked;
            fOptions.TreeChartOptions.ChildlessExclude = _chkChildlessExclude.Checked;
            fOptions.TreeChartOptions.ShowPlaces = _chkShowPlaces.Checked;
            fOptions.TreeChartOptions.HideUnknownSpouses = _chkHideUnknownSpouses.Checked;
            fOptions.CheckTreeSize = _chkCheckTreeSize.Checked;
            fOptions.TreeChartOptions.DottedLinesOfAdoptedChildren = _chkDottedLinesOfAdoptedChildren.Checked;
            fOptions.TreeChartOptions.DottedLinesOfCommonLawSpouses = _chkDottedLinesOfDivorcedSpouses.Checked;
            fOptions.TreeChartOptions.SeparateDatesAndPlacesLines = _chkSeparateDAPLines.Checked;
            fOptions.TreeChartOptions.OnlyLocality = _chkOnlyLocality.Checked;
            fOptions.TreeChartOptions.BoldNames = _chkBoldNames.Checked;
            fOptions.TreeChartOptions.MinimizingWidth = _chkMinimizingWidth.Checked;
            fOptions.TreeChartOptions.AgeVisible = _chkShowAge.Checked;
            fOptions.TreeChartOptions.SurnameFirstInOrder = _chkTreeSurnameFirst.Checked;
            fOptions.TreeChartOptions.URNotesVisible = _chkURNotesVisible.Checked;
            fOptions.TreeChartOptions.SameCardsWidth = _chkSameCardsWidth.Checked;
            fOptions.TreeChartOptions.FullNameOnOneLine = _chkFullNameOnOneLine.Checked;
            fOptions.TreeChartOptions.DateDesignations = _chkDateDesignations.Checked;
            fOptions.TreeChartOptions.MourningEdges = _chkMourningEdges.Checked;
            fOptions.TreeChartOptions.UseAdditionalDates = _chkUseAdditionalDates.Checked;

            if (AppHost.Instance.HasFeatureSupport(Feature.DesktopV3)) {
                fOptions.TreeChartOptions.MultipleSpouseLines = GetControl<ICheckBox>("chkMultipleSpouseLines").Checked;
            }

            fOptions.TreeChartOptions.UseInlineImagesInSvg = _chkUseInlineImagesInSvg.Checked;
            fOptions.TreeChartOptions.ExtendedTree = _chkExtendedTree.Checked;
        }

        public override void ResetDefaults()
        {
            var opts = fOptions.TreeChartOptions;

            opts.FamilyVisible = true;
            opts.NameVisible = true;
            opts.PatronymicVisible = true;
            opts.DiffLines = true;

            opts.BirthDateVisible = true;
            opts.DeathDateVisible = true;
            opts.OnlyYears = true;

            opts.Kinship = false;
            opts.PortraitsVisible = true;
            opts.DefaultPortraits = false;
            opts.SignsVisible = false;
            opts.ChildlessExclude = false;
            opts.Decorative = true;
            opts.InvertedTree = false;
            opts.MarriagesDates = false;
            opts.ShowPlaces = false;
            opts.HideUnknownSpouses = false;
            opts.DottedLinesOfAdoptedChildren = false;
            opts.DottedLinesOfCommonLawSpouses = false;
            opts.SeparateDatesAndPlacesLines = false;
            opts.BoldNames = false;
            opts.OnlyLocality = false;
            opts.MinimizingWidth = true;
            opts.AgeVisible = false;
            opts.SurnameFirstInOrder = true;
            opts.URNotesVisible = false;
            opts.SameCardsWidth = false;
            opts.FullNameOnOneLine = false;

            opts.UseInlineImagesInSvg = true;
            opts.ExtendedTree = false;
            opts.DateDesignations = true;
            opts.MourningEdges = true;
            opts.UseAdditionalDates = false;
            opts.MultipleSpouseLines = true;

            fOptions.CheckTreeSize = true;

            UpdateView();
        }
    }
}
