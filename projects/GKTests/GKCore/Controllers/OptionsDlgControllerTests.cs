/*
 *  GEDKeeper, the personal genealogical database editor.
 *  Copyright (C) 2009-2026 by Sergey V. Zhdanovskih.
 *
 *  Licensed under the GNU General Public License (GPL) v3.
 *  See LICENSE file in the project root for full license information.
 */

using GKCore;
using GKCore.Backups;
using GKCore.Design.Controls;
using GKCore.Design.Views;
using GKCore.Export;
using GKCore.Filters;
using GKCore.Lists;
using GKCore.Media;
using GKCore.Names;
using GKCore.Options;
using NSubstitute;
using NUnit.Framework;

namespace GKCore.Controllers
{
    [TestFixture]
    public class OptionsDlgControllerTests : ControllerTest
    {
        private ISheetList _fEventTypesList;

        // typed handles for string-kept controls, used in tests

        private ITabPage _pageEventTypes;
        private ITabPage _pagePedigree;
        private ITabPage _pageSpecials;
        private ITabPage _pageGeo;
        private ITabPage _pageNavigation;
        private ITabPage _pageTreeDesign;
        private ITabPage _pageTreePersons;
        private ITabPage _pageAncCircle;
        private ITabPage _pageViewCommon;
        private ITabPage _pageViewPersons;
        private IButton _btnAccept;
        private IButton _btnCancel;
        private IButton _btnColumnUp;
        private IButton _btnColumnDown;
        private IButton _btnResetDefaults;
        private IGroupBox _grpInternet;
        private IGroupBox _grpOther;
        private IGroupBox _rgFNPFormat;
        private IGroupBox _grpDateFormat;
        private IGroupBox _grpAdvancedNames;
        private IGroupBox _grpSpacings;
        private ILabel _lblBranchDist;
        private ILabel _lblCertaintyAlgorithm;
        private ILabel _lblChartFont;
        private ILabel _lblChartWindowsShowMode;
        private ILabel _lblDefaultDepth;
        private ILabel _lblDefaultDepthAncestors;
        private ILabel _lblDefaultDepthDescendants;
        private ILabel _lblFemaleColor;
        private ILabel _lblGenDist;
        private ILabel _lblGeocoder;
        private ILabel _lblGeoSearchCountry;
        private ILabel _lblLanguage;
        private ILabel _lblMaleColor;
        private ILabel _lblMargins;
        private ILabel _lblMatchPatternMethod;
        private ILabel _lblPadding;
        private ILabel _lblProxyLogin;
        private ILabel _lblProxyPassword;
        private ILabel _lblProxyPort;
        private ILabel _lblProxyServer;
        private ILabel _lblSpouseDist;
        private ILabel _lblTextEffect;
        private ILabel _lblUnHusbandColor;
        private ILabel _lblUnkSexColor;
        private ILabel _lblUnWifeColor;
        private ITextBox _txtProxyLogin;
        private ITextBox _txtProxyPass;
        private ITextBox _txtProxyPort;
        private ITextBox _txtProxyServer;
        private IComboBox _cmbCertaintyAlgorithm;
        private IComboBox _cmbChartWindowsShowMode;
        private IComboBox _cmbGeocoder;
        private IComboBox _cmbGeoSearchCountry;
        private IComboBox _cmbLanguages;
        private IComboBox _cmbMatchPatternMethod;
        private IComboBox _cmbTextEffect;
        private ICheckBox _chkAutoCheckUpdates;
        private ICheckBox _chkAutoSortChildren;
        private ICheckBox _chkAutoSortSpouses;
        private ICheckBox _chkBirthDate;
        private ICheckBox _chkBoldNames;
        private ICheckBox _chkCharsetDetection;
        private ICheckBox _chkCheckTreeSize;
        private ICheckBox _chkChildlessExclude;
        private ICheckBox _chkDateDesignations;
        private ICheckBox _chkDeathDate;
        private ICheckBox _chkDefaultPortraits;
        private ICheckBox _chkDialogClosingWarn;
        private ICheckBox _chkDiffLines;
        private ICheckBox _chkDisableNonStdFeatures;
        private ICheckBox _chkDottedLinesOfAdoptedChildren;
        private ICheckBox _chkDottedLinesOfDivorcedSpouses;
        private ICheckBox _chkELAbbreviatedNames;
        private ICheckBox _chkEnableStdValidation;
        private ICheckBox _chkExtendedKinships;
        private ICheckBox _chkExtendedLocations;
        private ICheckBox _chkExtendedTree;
        private ICheckBox _chkExtendWomanSurnames;
        private ICheckBox _chkFilesOverwriteWarn;
        private ICheckBox _chkFirstCapitalLetterInNames;
        private ICheckBox _chkFullNameOnOneLine;
        private ICheckBox _chkHideUnknownSpouses;
        private ICheckBox _chkHighlightUnmarried;
        private ICheckBox _chkHighlightUnparented;
        private ICheckBox _chkInvertedTree;
        private ICheckBox _chkKeepInfoPansOverallSize;
        private ICheckBox _chkKeepRichNames;
        private ICheckBox _chkKinship;
        private ICheckBox _chkLoadRecentFiles;
        private ICheckBox _chkLocalizedCalendarSignatures;
        private ICheckBox _chkMarriagesDates;
        private ICheckBox _chkMinimizingWidth;
        private ICheckBox _chkMourningEdges;
        private ICheckBox _chkName;
        private ICheckBox _chkOnlyLocality;
        private ICheckBox _chkOnlyYears;
        private ICheckBox _chkPatronymic;
        private ICheckBox _chkPlacesWithAddress;
        private ICheckBox _chkPortraitsVisible;
        private ICheckBox _chkReversePlacesOrder;
        private ICheckBox _chkSAFByAllNames;
        private ICheckBox _chkSameCardsWidth;
        private ICheckBox _chkSearchPlacesWithoutCoords;
        private ICheckBox _chkSeparateDAPLines;
        private ICheckBox _chkSeparateDepth;
        private ICheckBox _chkSaveScale;
        private ICheckBox _chkShortenDateRanges;
        private ICheckBox _chkShortKinshipForm;
        private ICheckBox _chkShowAge;
        private ICheckBox _chkShowDatesCalendar;
        private ICheckBox _chkShowDatesSigns;
        private ICheckBox _chkShowNumberOfSubstructures;
        private ICheckBox _chkShowOnStart;
        private ICheckBox _chkShowPlaces;
        private ICheckBox _chkSignsVisible;
        private ICheckBox _chkSimpleSingleSurnames;
        private ICheckBox _chkSurname;
        private ICheckBox _chkSurnameFirstInOrder;
        private ICheckBox _chkSurnameInCapitals;
        private ICheckBox _chkTreeDecorative;
        private ICheckBox _chkTreeSurnameFirst;
        private ICheckBox _chkURNotesVisible;
        private ICheckBox _chkUseAdditionalDates;
        private ICheckBox _chkUseBirthDatesInPSF;
        private ICheckBox _chkUseExtendedNotes;
        private ICheckBox _chkUseExtraControls;
        private ICheckBox _chkUseInlineImagesInSvg;
        private ICheckBox _chkUseProxy;
        private ICheckBox _chkUseSurnamesInPSF;
        private INumericBox _numBranchDist;
        private INumericBox _numDefaultDepth;
        private INumericBox _numDefaultDepthAncestors;
        private INumericBox _numDefaultDepthDescendants;
        private INumericBox _numGenDist;
        private INumericBox _numMargins;
        private INumericBox _numPadding;
        private INumericBox _numSpouseDist;
        private IRadioButton _radDMY;
        private IRadioButton _radMaiden;
        private IRadioButton _radMaiden_Married;
        private IRadioButton _radMarried;
        private IRadioButton _radMarried_Maiden;
        private IRadioButton _radS_N_P;
        private IRadioButton _radS_NP;
        private IRadioButton _radSNP;
        private IRadioButton _radYMD;
        private IListView _lstPersonColumns;

        [Test]
        public void Test_OptionsDlgController()
        {
            IOptionsDlg view = CreateMockView();
            var controller = new OptionsDlgController(view);
            controller.InitView(fBaseWin);
            controller.UpdateView();
            controller.SetLocale();
            controller.ApplyTheme();
            controller.ChangeTab();

            Assert.IsTrue(controller.Accept());
        }

        [Test]
        public void Test_SpecialsOptions()
        {
            IOptionsDlg view = CreateMockView();
            var controller = new TreePersonsPageController(view, GlobalOptions.Instance);

            controller.Init();
            controller.UpdateView();

            _chkExtendedTree.Checked = true;

            controller.AcceptChanges();

            Assert.IsTrue(GlobalOptions.Instance.TreeChartOptions.ExtendedTree);
        }

        private IOptionsDlg CreateMockView()
        {
            var view = Substitute.For<IOptionsDlg>();

            _fEventTypesList = Substitute.For<ISheetList>();
            view.EventTypesList.Returns(_fEventTypesList);
            view.GetControl("slEventTypes").Returns(_fEventTypesList);
            SubstituteControl<ISheetList>(view, "slNames");

            // the media names are required for the page controller, driven through the bridge
            SubstituteControl<ITabPage>(view, "pageMultimedia");
            // the plugins names are required for the page controller, driven through the bridge
            SubstituteControl<IListView>(view, "lvPlugins");
            SubstituteControl<ITabPage>(view, "pagePlugins");
            _pageEventTypes = SubstCtl<ITabPage>(view, "pageEventTypes");
            SubstituteControl<ITabPage>(view, "pageNamesTable");
            _pagePedigree = SubstCtl<ITabPage>(view, "pagePedigree");
            _pageSpecials = SubstCtl<ITabPage>(view, "pageSpecials");
            _pageGeo = SubstCtl<ITabPage>(view, "pageGeo");
            _pageNavigation = SubstCtl<ITabPage>(view, "pageNavigation");
            _pageTreeDesign = SubstCtl<ITabPage>(view, "pageTreeDesign");
            _pageTreePersons = SubstCtl<ITabPage>(view, "pageTreePersons");
            _pageAncCircle = SubstCtl<ITabPage>(view, "pageAncCircle");
            _pageViewCommon = SubstCtl<ITabPage>(view, "pageViewCommon");
            _pageViewPersons = SubstCtl<ITabPage>(view, "pageViewPersons");
            _btnAccept = SubstCtl<IButton>(view, "btnAccept");
            _btnCancel = SubstCtl<IButton>(view, "btnCancel");
            _btnColumnUp = SubstCtl<IButton>(view, "btnColumnUp");
            _btnColumnDown = SubstCtl<IButton>(view, "btnColumnDown");
            _btnResetDefaults = SubstCtl<IButton>(view, "btnResetDefaults");
            _grpInternet = SubstCtl<IGroupBox>(view, "grpInternet");
            SubstituteControl<IGroupBox>(view, "grpFileBackup");
            _grpOther = SubstCtl<IGroupBox>(view, "grpOther");
            _rgFNPFormat = SubstCtl<IGroupBox>(view, "rgFNPFormat");
            _grpDateFormat = SubstCtl<IGroupBox>(view, "grpDateFormat");
            _grpAdvancedNames = SubstCtl<IGroupBox>(view, "grpAdvancedNames");
            SubstituteControl<IGroupBox>(view, "grpPedigree");
            SubstituteControl<IGroupBox>(view, "grpPedigreeFormat");
            _grpSpacings = SubstCtl<IGroupBox>(view, "grpSpacings");
            SubstituteControl<ILabel>(view, "lblAscendNumbering");
            SubstituteControl<ILabel>(view, "lblBackupRevisionsMaxCount");
            _lblBranchDist = SubstCtl<ILabel>(view, "lblBranchDist");
            _lblCertaintyAlgorithm = SubstCtl<ILabel>(view, "lblCertaintyAlgorithm");
            _lblChartFont = SubstCtl<ILabel>(view, "lblChartFont");
            _lblChartWindowsShowMode = SubstCtl<ILabel>(view, "lblChartWindowsShowMode");
            _lblDefaultDepth = SubstCtl<ILabel>(view, "lblDefaultDepth");
            _lblDefaultDepthAncestors = SubstCtl<ILabel>(view, "lblDefaultDepthAncestors");
            _lblDefaultDepthDescendants = SubstCtl<ILabel>(view, "lblDefaultDepthDescendants");
            SubstituteControl<ILabel>(view, "lblDescendNumbering");
            _lblFemaleColor = SubstCtl<ILabel>(view, "lblFemaleColor");
            _lblGenDist = SubstCtl<ILabel>(view, "lblGenDist");
            SubstituteControl<ILabel>(view, "lblBorders");
            SubstituteControl<ILabel>(view, "lblGensMin");
            _lblGeocoder = SubstCtl<ILabel>(view, "lblGeocoder");
            _lblGeoSearchCountry = SubstCtl<ILabel>(view, "lblGeoSearchCountry");
            _lblLanguage = SubstCtl<ILabel>(view, "lblLanguage");
            _lblMaleColor = SubstCtl<ILabel>(view, "lblMaleColor");
            _lblMargins = SubstCtl<ILabel>(view, "lblMargins");
            _lblMatchPatternMethod = SubstCtl<ILabel>(view, "lblMatchPatternMethod");
            SubstituteControl<ILabel>(view, "lblMediaStoreDefault");
            SubstituteControl<ILabel>(view, "lblMinutes");
            SubstituteControl<ILabel>(view, "lblSlideshowInterval");
            _lblPadding = SubstCtl<ILabel>(view, "lblPadding");
            _lblProxyLogin = SubstCtl<ILabel>(view, "lblProxyLogin");
            _lblProxyPassword = SubstCtl<ILabel>(view, "lblProxyPassword");
            _lblProxyPort = SubstCtl<ILabel>(view, "lblProxyPort");
            _lblProxyServer = SubstCtl<ILabel>(view, "lblProxyServer");
            SubstituteControl<ILabel>(view, "lblSearch");
            _lblSpouseDist = SubstCtl<ILabel>(view, "lblSpouseDist");
            _lblTextEffect = SubstCtl<ILabel>(view, "lblTextEffect");
            _lblUnHusbandColor = SubstCtl<ILabel>(view, "lblUnHusbandColor");
            _lblUnkSexColor = SubstCtl<ILabel>(view, "lblUnkSexColor");
            _lblUnWifeColor = SubstCtl<ILabel>(view, "lblUnWifeColor");
            _txtProxyLogin = SubstCtl<ITextBox>(view, "txtProxyLogin");
            _txtProxyPass = SubstCtl<ITextBox>(view, "txtProxyPass");
            _txtProxyPort = SubstCtl<ITextBox>(view, "txtProxyPort");
            _txtProxyServer = SubstCtl<ITextBox>(view, "txtProxyServer");
            SubstituteControl<ITextBox>(view, "txtSearch");
            SubstituteControl<IComboBox>(view, "cmbAscendNumbering");
            SubstituteControl<IComboBox>(view, "cmbBorders");
            _cmbCertaintyAlgorithm = SubstCtl<IComboBox>(view, "cmbCertaintyAlgorithm");
            _cmbChartWindowsShowMode = SubstCtl<IComboBox>(view, "cmbChartWindowsShowMode");
            SubstituteControl<IComboBox>(view, "cmbDescendNumbering");
            _cmbGeocoder = SubstCtl<IComboBox>(view, "cmbGeocoder");
            _cmbGeoSearchCountry = SubstCtl<IComboBox>(view, "cmbGeoSearchCountry");
            _cmbLanguages = SubstCtl<IComboBox>(view, "cmbLanguages");
            _cmbMatchPatternMethod = SubstCtl<IComboBox>(view, "cmbMatchPatternMethod");
            SubstituteControl<IComboBox>(view, "cmbMediaStoreDefault");
            _cmbTextEffect = SubstCtl<IComboBox>(view, "cmbTextEffect");
            SubstituteControl<ICheckBox>(view, "chkAllowDeleteMediaFileFromRefs");
            SubstituteControl<ICheckBox>(view, "chkAllowDeleteMediaFileFromStgArc");
            SubstituteControl<ICheckBox>(view, "chkAllowMediaDirectRefs");
            SubstituteControl<ICheckBox>(view, "chkAllowMediaStoreRelativeReferences");
            SubstituteControl<ICheckBox>(view, "chkAssociations");
            SubstituteControl<ICheckBox>(view, "chkAttributes");
            _chkAutoCheckUpdates = SubstCtl<ICheckBox>(view, "chkAutoCheckUpdates");
            SubstituteControl<ICheckBox>(view, "chkAutosave");
            _chkAutoSortChildren = SubstCtl<ICheckBox>(view, "chkAutoSortChildren");
            _chkAutoSortSpouses = SubstCtl<ICheckBox>(view, "chkAutoSortSpouses");
            _chkBirthDate = SubstCtl<ICheckBox>(view, "chkBirthDate");
            _chkBoldNames = SubstCtl<ICheckBox>(view, "chkBoldNames");
            _chkCharsetDetection = SubstCtl<ICheckBox>(view, "chkCharsetDetection");
            _chkCheckTreeSize = SubstCtl<ICheckBox>(view, "chkCheckTreeSize");
            _chkChildlessExclude = SubstCtl<ICheckBox>(view, "chkChildlessExclude");
            _chkDateDesignations = SubstCtl<ICheckBox>(view, "chkDateDesignations");
            _chkDeathDate = SubstCtl<ICheckBox>(view, "chkDeathDate");
            _chkDefaultPortraits = SubstCtl<ICheckBox>(view, "chkDefaultPortraits");
            SubstituteControl<ICheckBox>(view, "chkDeleteMediaFileWithoutConfirm");
            _chkDialogClosingWarn = SubstCtl<ICheckBox>(view, "chkDialogClosingWarn");
            _chkDiffLines = SubstCtl<ICheckBox>(view, "chkDiffLines");
            _chkDisableNonStdFeatures = SubstCtl<ICheckBox>(view, "chkDisableNonStdFeatures");
            _chkDottedLinesOfAdoptedChildren = SubstCtl<ICheckBox>(view, "chkDottedLinesOfAdoptedChildren");
            _chkDottedLinesOfDivorcedSpouses = SubstCtl<ICheckBox>(view, "chkDottedLinesOfDivorcedSpouses");
            _chkELAbbreviatedNames = SubstCtl<ICheckBox>(view, "chkELAbbreviatedNames");
            SubstituteControl<ICheckBox>(view, "chkEmbeddedMediaPlayer");
            _chkEnableStdValidation = SubstCtl<ICheckBox>(view, "chkEnableStdValidation");
            _chkExtendedKinships = SubstCtl<ICheckBox>(view, "chkExtendedKinships");
            _chkExtendedLocations = SubstCtl<ICheckBox>(view, "chkExtendedLocations");
            _chkExtendedTree = SubstCtl<ICheckBox>(view, "chkExtendedTree");
            _chkExtendWomanSurnames = SubstCtl<ICheckBox>(view, "chkExtendWomanSurnames");
            _chkFilesOverwriteWarn = SubstCtl<ICheckBox>(view, "chkFilesOverwriteWarn");
            _chkFirstCapitalLetterInNames = SubstCtl<ICheckBox>(view, "chkFirstCapitalLetterInNames");
            _chkFullNameOnOneLine = SubstCtl<ICheckBox>(view, "chkFullNameOnOneLine");
            SubstituteControl<ICheckBox>(view, "chkPackFragments");
            SubstituteControl<ICheckBox>(view, "chkGenerations");
            _chkHideUnknownSpouses = SubstCtl<ICheckBox>(view, "chkHideUnknownSpouses");
            SubstituteControl<ICheckBox>(view, "chkHighlightInaccessibleFiles");
            _chkHighlightUnmarried = SubstCtl<ICheckBox>(view, "chkHighlightUnmarried");
            _chkHighlightUnparented = SubstCtl<ICheckBox>(view, "chkHighlightUnparented");
            _chkInvertedTree = SubstCtl<ICheckBox>(view, "chkInvertedTree");
            _chkKeepInfoPansOverallSize = SubstCtl<ICheckBox>(view, "chkKeepInfoPansOverallSize");
            _chkKeepRichNames = SubstCtl<ICheckBox>(view, "chkKeepRichNames");
            _chkKinship = SubstCtl<ICheckBox>(view, "chkKinship");
            _chkLoadRecentFiles = SubstCtl<ICheckBox>(view, "chkLoadRecentFiles");
            _chkLocalizedCalendarSignatures = SubstCtl<ICheckBox>(view, "chkLocalizedCalendarSignatures");
            _chkMarriagesDates = SubstCtl<ICheckBox>(view, "chkMarriagesDates");
            _chkMinimizingWidth = SubstCtl<ICheckBox>(view, "chkMinimizingWidth");
            SubstituteControl<ICheckBox>(view, "chkMiniMap");
            SubstituteControl<IGroupBox>(view, "grpAtlas");
            SubstituteControl<ILabel>(view, "lblPlacementGap");
            SubstituteControl<INumericBox>(view, "numPlacementGap");
            SubstituteControl<ILabel>(view, "lblFragmentLineColor");
            _chkMourningEdges = SubstCtl<ICheckBox>(view, "chkMourningEdges");
            _chkName = SubstCtl<ICheckBox>(view, "chkName");
            SubstituteControl<ICheckBox>(view, "chkNotes");
            _chkOnlyLocality = SubstCtl<ICheckBox>(view, "chkOnlyLocality");
            _chkOnlyYears = SubstCtl<ICheckBox>(view, "chkOnlyYears");
            _chkPatronymic = SubstCtl<ICheckBox>(view, "chkPatronymic");
            _chkPlacesWithAddress = SubstCtl<ICheckBox>(view, "chkPlacesWithAddress");
            SubstituteControl<ICheckBox>(view, "chkPortraits");
            _chkPortraitsVisible = SubstCtl<ICheckBox>(view, "chkPortraitsVisible");
            SubstituteControl<ICheckBox>(view, "chkRemovableMediaWarning");
            _chkReversePlacesOrder = SubstCtl<ICheckBox>(view, "chkReversePlacesOrder");
            _chkSAFByAllNames = SubstCtl<ICheckBox>(view, "chkSAFByAllNames");
            _chkSameCardsWidth = SubstCtl<ICheckBox>(view, "chkSameCardsWidth");
            _chkSearchPlacesWithoutCoords = SubstCtl<ICheckBox>(view, "chkSearchPlacesWithoutCoords");
            _chkSeparateDAPLines = SubstCtl<ICheckBox>(view, "chkSeparateDAPLines");
            _chkSeparateDepth = SubstCtl<ICheckBox>(view, "chkSeparateDepth");
            _chkSaveScale = SubstCtl<ICheckBox>(view, "chkSaveScale");
            _chkShortenDateRanges = SubstCtl<ICheckBox>(view, "chkShortenDateRanges");
            _chkShortKinshipForm = SubstCtl<ICheckBox>(view, "chkShortKinshipForm");
            _chkShowAge = SubstCtl<ICheckBox>(view, "chkShowAge");
            _chkShowDatesCalendar = SubstCtl<ICheckBox>(view, "chkShowDatesCalendar");
            _chkShowDatesSigns = SubstCtl<ICheckBox>(view, "chkShowDatesSigns");
            _chkShowNumberOfSubstructures = SubstCtl<ICheckBox>(view, "chkShowNumberOfSubstructures");
            _chkShowOnStart = SubstCtl<ICheckBox>(view, "chkShowOnStart");
            _chkShowPlaces = SubstCtl<ICheckBox>(view, "chkShowPlaces");
            _chkSignsVisible = SubstCtl<ICheckBox>(view, "chkSignsVisible");
            _chkSimpleSingleSurnames = SubstCtl<ICheckBox>(view, "chkSimpleSingleSurnames");
            SubstituteControl<ICheckBox>(view, "chkSourceCitations");
            SubstituteControl<ICheckBox>(view, "chkSourcePages");
            SubstituteControl<ICheckBox>(view, "chkSources");
            _chkSurname = SubstCtl<ICheckBox>(view, "chkSurname");
            _chkSurnameFirstInOrder = SubstCtl<ICheckBox>(view, "chkSurnameFirstInOrder");
            _chkSurnameInCapitals = SubstCtl<ICheckBox>(view, "chkSurnameInCapitals");
            _chkTreeDecorative = SubstCtl<ICheckBox>(view, "chkTreeDecorative");
            _chkTreeSurnameFirst = SubstCtl<ICheckBox>(view, "chkTreeSurnameFirst");
            _chkURNotesVisible = SubstCtl<ICheckBox>(view, "chkURNotesVisible");
            _chkUseAdditionalDates = SubstCtl<ICheckBox>(view, "chkUseAdditionalDates");
            _chkUseBirthDatesInPSF = SubstCtl<ICheckBox>(view, "chkUseBirthDatesInPSF");
            _chkUseExtendedNotes = SubstCtl<ICheckBox>(view, "chkUseExtendedNotes");
            _chkUseExtraControls = SubstCtl<ICheckBox>(view, "chkUseExtraControls");
            _chkUseInlineImagesInSvg = SubstCtl<ICheckBox>(view, "chkUseInlineImagesInSvg");
            _chkUseProxy = SubstCtl<ICheckBox>(view, "chkUseProxy");
            _chkUseSurnamesInPSF = SubstCtl<ICheckBox>(view, "chkUseSurnamesInPSF");
            SubstituteControl<INumericBox>(view, "numASMin");
            SubstituteControl<INumericBox>(view, "numBackupRevisionsMaxCount");
            _numBranchDist = SubstCtl<INumericBox>(view, "numBranchDist");
            _numDefaultDepth = SubstCtl<INumericBox>(view, "numDefaultDepth");
            _numDefaultDepthAncestors = SubstCtl<INumericBox>(view, "numDefaultDepthAncestors");
            _numDefaultDepthDescendants = SubstCtl<INumericBox>(view, "numDefaultDepthDescendants");
            _numGenDist = SubstCtl<INumericBox>(view, "numGenDist");
            SubstituteControl<INumericBox>(view, "numGensMin");
            _numMargins = SubstCtl<INumericBox>(view, "numMargins");
            _numPadding = SubstCtl<INumericBox>(view, "numPadding");
            SubstituteControl<INumericBox>(view, "numSlideshowInterval");
            _numSpouseDist = SubstCtl<INumericBox>(view, "numSpouseDist");
            SubstituteControl<IRadioButton>(view, "radCompact");
            _radDMY = SubstCtl<IRadioButton>(view, "radDMY");
            SubstituteControl<IRadioButton>(view, "radExcess");
            SubstituteControl<IRadioButton>(view, "radFBEachRevision");
            SubstituteControl<IRadioButton>(view, "radFBNone");
            SubstituteControl<IRadioButton>(view, "radFBOnlyPrev");
            _radMaiden = SubstCtl<IRadioButton>(view, "radMaiden");
            _radMaiden_Married = SubstCtl<IRadioButton>(view, "radMaiden_Married");
            _radMarried = SubstCtl<IRadioButton>(view, "radMarried");
            _radMarried_Maiden = SubstCtl<IRadioButton>(view, "radMarried_Maiden");
            _radS_N_P = SubstCtl<IRadioButton>(view, "radS_N_P");
            _radS_NP = SubstCtl<IRadioButton>(view, "radS_NP");
            _radSNP = SubstCtl<IRadioButton>(view, "radSNP");
            _radYMD = SubstCtl<IRadioButton>(view, "radYMD");
            _lstPersonColumns = SubstCtl<IListView>(view, "lstPersonColumns");

            // controls absent in some form variants, accessed by string name
            SubstituteControl<IButton>(view, "btnExtBackupFolderChoose");
            SubstituteControl<ICheckBox>(view, "chkAutoSortEvents");
            SubstituteControl<ICheckBox>(view, "chkConvenientSourcesFormat");
            SubstituteControl<ICheckBox>(view, "chkDisplayFullFileName");
            SubstituteControl<ICheckBox>(view, "chkExtBackupEnabled");
            SubstituteControl<ICheckBox>(view, "chkFBIncludeEvents");
            SubstituteControl<ICheckBox>(view, "chkFBIncludeFamilyEvents");
            SubstituteControl<ICheckBox>(view, "chkFBIncludeNotes");
            SubstituteControl<ICheckBox>(view, "chkFBMergeNotes");
            SubstituteControl<ICheckBox>(view, "chkMultipleSpouseLines");
            SubstituteControl<ICheckBox>(view, "chkOverrideThemesFont");
            SubstituteControl<ICheckBox>(view, "chkShowEventsOnlyAlive");
            SubstituteControl<ICheckBox>(view, "chkSortEvents");
            SubstituteControl<ICheckBox>(view, "chkSourceFilterChecksEvents");
            SubstituteControl<ILabel>(view, "lblChartFontTitle");
            SubstituteControl<ILabel>(view, "lblExtBackupFolder");
            SubstituteControl<ILabel>(view, "lblUIFont");
            SubstituteControl<ILabel>(view, "lblUIFontTitle");
            SubstituteControl<IListView>(view, "lvPlugins");
            SubstituteControl<ITabPage>(view, "pageComBackup");
            SubstituteControl<ITabPage>(view, "pageComOther");
            SubstituteControl<ITabPage>(view, "pageFamilyBook");
            SubstituteControl<ITabPage>(view, "pageNames");
            SubstituteControl<ITabPage>(view, "pagePlugins");
            SubstituteControl<ITabPage>(view, "pageTreesAlbum");
            SubstituteControl<ITextBox>(view, "txtExtBackupFolder");

            return view;
        }
    }
}
