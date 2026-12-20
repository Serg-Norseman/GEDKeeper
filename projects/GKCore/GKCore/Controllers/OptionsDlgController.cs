/*
 *  GEDKeeper, the personal genealogical database editor.
 *  Copyright (C) 2009-2026 by Sergey V. Zhdanovskih.
 *
 *  Licensed under the GNU General Public License (GPL) v3.
 *  See LICENSE file in the project root for full license information.
 */

using System.Collections.Generic;
using GKCore.Design;
using GKCore.Design.Controls;
using GKCore.Design.Views;
using GKCore.Locales;
using GKCore.Options;
using GKUI.Themes;

namespace GKCore.Controllers
{
    public class OptionsDlgController : DialogController<IOptionsDlg>
    {
        // Note: fields are not created for controls absent in the GKv2 or GKvX forms,
        // they are accessed by string name:
        //   absent in GKv3 (groups are dissolved into the left category list): pageCommon, pageUIView,
        //   pageCharts, pageTreeChart
        //   absent in GKvX: btnExtBackupFolderChoose, chkDisplayFullFileName, chkExtBackupEnabled,
        //   chkOverrideThemesFont, lblChartFontTitle, lblExtBackupFolder, lblUIFont, lblUIFontTitle,
        //   lvPlugins, pagePlugins, txtExtBackupFolder
        #region Design components
#pragma warning disable CS0649, IDE0044

        private ITabPage _pageMultimedia;
        private ITabPage _pagePedigree;
        private ITabPage _pageSpecials;
        private ITabPage _pageGeo;
        private ITabPage _pageNavigation;
        private ITabPage _pageAncCircle;
        private IButton _btnAccept;
        private IButton _btnCancel;
        private IButton _btnResetDefaults;

#pragma warning restore CS0649, IDE0044
        #endregion

        private readonly GlobalOptions fOptions;
        private bool fIsTerm;
        private readonly List<OptionsPageController> fPageControllers;
        private readonly MultimediaPageController fMediaPage;
        private readonly BackupPageController fBackupPage;
        private readonly PedigreePageController fPedigreePage;
        private readonly ViewCommonPageController fViewCommonPage;
        private readonly NamesPageController fNamesPage;
        private readonly NavigationPageController fNavigationPage;
        private readonly GeoPageController fGeoPage;
        private readonly SpecialsPageController fSpecialsPage;
        private readonly ColumnsPageController fColumnsPage;
        private readonly PluginsPageController fPluginsPage;
        private readonly FamilyBookPageController fFamilyBookPage;
        private readonly TreesAlbumPageController fTreesAlbumPage;
        private readonly GEDCOMPageController fGEDCOMPage;
        private readonly TreePersonsPageController fTreePersonsPage;
        private readonly TreeDesignPageController fTreeDesignPage;
        private readonly CommonPageController fCommonPage;
        private readonly EventTypesPageController fEventTypesPage;
        private readonly NamesTablePageController fNamesTablePage;


        public GlobalOptions Options
        {
            get { return fOptions; }
        }

        public MultimediaPageController MediaPage
        {
            get { return fMediaPage; }
        }

        public BackupPageController BackupPage
        {
            get { return fBackupPage; }
        }

        public PedigreePageController PedigreePage
        {
            get { return fPedigreePage; }
        }

        public ViewCommonPageController ViewCommonPage
        {
            get { return fViewCommonPage; }
        }

        public NamesPageController NamesPage
        {
            get { return fNamesPage; }
        }

        public NavigationPageController NavigationPage
        {
            get { return fNavigationPage; }
        }

        public GeoPageController GeoPage
        {
            get { return fGeoPage; }
        }

        public SpecialsPageController SpecialsPage
        {
            get { return fSpecialsPage; }
        }

        public ColumnsPageController ColumnsPage
        {
            get { return fColumnsPage; }
        }

        public PluginsPageController PluginsPage
        {
            get { return fPluginsPage; }
        }

        public FamilyBookPageController FamilyBookPage
        {
            get { return fFamilyBookPage; }
        }

        public TreesAlbumPageController TreesAlbumPage
        {
            get { return fTreesAlbumPage; }
        }

        public GEDCOMPageController GEDCOMPage
        {
            get { return fGEDCOMPage; }
        }

        public TreePersonsPageController TreePersonsPage
        {
            get { return fTreePersonsPage; }
        }

        public TreeDesignPageController TreeDesignPage
        {
            get { return fTreeDesignPage; }
        }

        public CommonPageController CommonPage
        {
            get { return fCommonPage; }
        }

        public EventTypesPageController EventTypesPage
        {
            get { return fEventTypesPage; }
        }

        public NamesTablePageController NamesTablePage
        {
            get { return fNamesTablePage; }
        }


        public OptionsDlgController(IOptionsDlg view) : base(view)
        {
            fIsTerm = !AppHost.Instance.HasFeatureSupport(Feature.Graphics);
            fOptions = GlobalOptions.Instance;

            fMediaPage = new MultimediaPageController(GetPageView("pageMultimedia"), fOptions);
            fBackupPage = new BackupPageController(GetPageView("pageComBackup"), fOptions);
            fPedigreePage = new PedigreePageController(GetPageView("pagePedigree"), fOptions);
            fViewCommonPage = new ViewCommonPageController(GetPageView("pageViewCommon"), fOptions);
            fNamesPage = new NamesPageController(GetPageView("pageNames"), fOptions);
            fNavigationPage = new NavigationPageController(GetPageView("pageNavigation"), fOptions);
            fGeoPage = new GeoPageController(GetPageView("pageGeo"), fOptions);
            fSpecialsPage = new SpecialsPageController(GetPageView("pageSpecials"), fOptions);
            fColumnsPage = new ColumnsPageController(GetPageView("pageViewPersons"), fOptions);
            fPluginsPage = new PluginsPageController(GetPageView("pagePlugins"), fOptions);
            fFamilyBookPage = new FamilyBookPageController(GetPageView("pageFamilyBook"), fOptions);
            fTreesAlbumPage = new TreesAlbumPageController(GetPageView("pageTreesAlbum"), fOptions);
            fGEDCOMPage = new GEDCOMPageController(GetPageView("pageGEDCOM"), fOptions);
            fTreePersonsPage = new TreePersonsPageController(GetPageView("pageTreePersons"), fOptions);
            fTreeDesignPage = new TreeDesignPageController(GetPageView("pageTreeDesign"), fOptions);
            fCommonPage = new CommonPageController(GetPageView("pageComOther"), fOptions);
            fEventTypesPage = new EventTypesPageController(GetPageView("pageEventTypes"), fOptions);
            fNamesTablePage = new NamesTablePageController(GetPageView("pageNamesTable"), fOptions);
            fPageControllers = new List<OptionsPageController> {
                fMediaPage, fBackupPage, fPedigreePage,
                fViewCommonPage, fNamesPage, fNavigationPage, fGeoPage, fSpecialsPage,
                fColumnsPage, fPluginsPage, fFamilyBookPage, fTreesAlbumPage, fGEDCOMPage,
                fTreePersonsPage, fTreeDesignPage, fCommonPage, fEventTypesPage, fNamesTablePage
            };
        }

        private IControlHost GetPageView(string pageName)
        {
            // the bridge: while the variant's page is not an IOptionsPage component, its controller is bound to the form
            return fView.GetControl(pageName) as IOptionsPage ?? (IControlHost)fView;
        }

        public override void InitView(IBaseWindow baseWin)
        {
            base.InitView(baseWin);

            foreach (var page in fPageControllers) {
                page.Init();
            }
        }

        public async void ChangeTab()
        {
            await fCommonPage.AcceptLanguage();
            SetLocale();

            // re-localize the contents of the allocated pages: their captions are
            // localized by the page controllers, but only once at Init
            foreach (var page in fPageControllers) {
                page.SetLocale();
            }

            // the navigation captions (accordion) mirror the page captions captured at build time
            fView.UpdateAccordionCaptions();

            fEventTypesPage.UpdateView();
        }

        public void ResetCircleChartsOptions()
        {
            fOptions.CircleChartOptions.ResetDefaults();
            fView.UpdateCircleChartsOptions();
        }

        public override void UpdateView()
        {
            foreach (var page in fPageControllers) {
                page.UpdateView();
            }

            // charts
            fView.UpdateCircleChartsOptions();
        }

        public override bool Accept()
        {
            foreach (var page in fPageControllers) {
                page.AcceptChanges();
            }

            // charts
            fView.AcceptCircleChartsOptions();

            return true;
        }

        private T TryGetControl<T>(string controlName) where T : class, IControl
        {
            var ctlObj = fView.GetControl(controlName);
            return (ctlObj == null) ? null : GetControlHandler<T>(ctlObj);
        }

        public override void SetLocale()
        {
            // in order of execution - called before a similar assignment in the constructor
            fIsTerm = !AppHost.Instance.HasFeatureSupport(Feature.Graphics);

            fView.SetTitle(LangMan.LS(LSID.MIOptions));

            _btnAccept.Text = LangMan.LS(LSID.DlgAccept);
            _btnCancel.Text = LangMan.LS(LSID.DlgCancel);

            // Common
            var pageCommon = TryGetControl<ITabPage>("pageCommon");
            if (pageCommon != null) {
                pageCommon.Text = LangMan.LS(LSID.Common);
            }

            // the headers of the pages are localized here; the content of the allocated pages is localized by their controllers
            _pageMultimedia.Text = LangMan.LS(LSID.RPMultimedia);

            // Charts
            var pageCharts = TryGetControl<ITabPage>("pageCharts");
            if (pageCharts != null) {
                pageCharts.Text = LangMan.LS(LSID.Charts);
            }

            var pageTreeChart = TryGetControl<ITabPage>("pageTreeChart");
            if (pageTreeChart != null) {
                pageTreeChart.Text = LangMan.LS(LSID.Trees);
            }

            if (!fIsTerm) {
                _pageAncCircle.Text = LangMan.LS(LSID.AncestorsCircle);
            }

            // UIView
            var pageUIView = TryGetControl<ITabPage>("pageUIView");
            if (pageUIView != null) {
                pageUIView.Text = LangMan.LS(LSID.Interface);
            }

            var pageViewCommon = TryGetControl<ITabPage>("pageViewCommon");
            if (pageViewCommon != null) {
                pageViewCommon.Text = LangMan.LS(LSID.ListsAll);
            }

            if (!AppHost.Instance.HasFeatureSupport(Feature.Mobile)) {
                GetControl<ITabPage>("pageNames").Text = LangMan.LS(LSID.Names);
            }

            _btnResetDefaults.Text = LangMan.LS(LSID.DefList);

            _pageNavigation.Text = LangMan.LS(LSID.Navigation);

            _pageGeo.Text = LangMan.LS(LSID.LocationsAndMaps);

            // Pedigree
            _pagePedigree.Text = LangMan.LS(LSID.Pedigrees);

            // Specials
            _pageSpecials.Text = LangMan.LS(LSID.Specials);

            // Plugins
            if (!AppHost.Instance.HasFeatureSupport(Feature.Mobile)) {
                GetControl<ITabPage>("pagePlugins").Text = LangMan.LS(LSID.Plugins);
            }
        }

        public override void ApplyTheme()
        {
            if (!AppHost.Instance.HasFeatureSupport(Feature.Themes)) return;

            _btnAccept.Glyph = AppHost.ThemeManager.GetThemeImage(ThemeElement.Glyph_Accept);
            _btnCancel.Glyph = AppHost.ThemeManager.GetThemeImage(ThemeElement.Glyph_Cancel);

            foreach (var page in fPageControllers) {
                page.ApplyTheme();
            }
        }
    }
}
