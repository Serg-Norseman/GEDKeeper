/*
 *  GEDKeeper, the personal genealogical database editor.
 *  Copyright (C) 2009-2026 by Sergey V. Zhdanovskih.
 *
 *  Licensed under the GNU General Public License (GPL) v3.
 *  See LICENSE file in the project root for full license information.
 */

using System;
using System.Collections.Generic;
using Eto.Forms;
using Eto.Serialization.Xaml;
using GKCore;
using GKCore.Controllers;
using GKCore.Design.Views;
using GKCore.Lists;
using GKCore.Locales;
using GKCore.Options;
using GKUI.Components;
using GKUI.Forms.Options;

namespace GKUI.Forms
{
    public sealed partial class OptionsDlg : CommonDialog<IOptionsDlg, OptionsDlgController>, ILocalizable, IOptionsDlg
    {
        #region Design components
#pragma warning disable CS0169, CS0649, IDE0044, IDE0051

        private GKAccordion accCategories;
        private WizardPages wizPages;
        private OptionsCommonPage pageComOther;
        private OptionsBackupPage pageComBackup;
        private OptionsGEDCOMPage pageGEDCOM;
        private OptionsMediaPage pageMultimedia;
        private OptionsTreePersonsPage pageTreePersons;
        private OptionsTreeDesignPage pageTreeDesign;
        private OptionsAncCirclePage pageAncCircle;
        private OptionsViewCommonPage pageViewCommon;
        private OptionsNamesPage pageNames;
        private OptionsColumnsPage pageViewPersons;
        private OptionsNavigationPage pageNavigation;
        private OptionsGeoPage pageGeo;
        private OptionsPedigreePage pagePedigree;
        private OptionsFamilyBookPage pageFamilyBook;
        private OptionsTreesAlbumPage pageTreesAlbum;
        private OptionsSpecialsPage pageSpecials;
        private OptionsEventTypesPage pageEventTypes;
        private OptionsNamesTablePage pageNamesTable;
        private OptionsPluginsPage pagePlugins;
        private Button btnResetDefaults;
        private GKSheetList slEventTypes;

#pragma warning restore CS0169, CS0649, IDE0044, IDE0051
        #endregion

        private readonly List<(AccordionItem Item, LSID Lsid)> fAccGroupItems = new List<(AccordionItem, LSID)>();
        private readonly List<AccordionItem> fAccPageItems = new List<AccordionItem>();


        #region View Interface

        ISheetList IOptionsDlg.EventTypesList
        {
            get { return slEventTypes; }
        }

        #endregion


        public OptionsDlg(IHost host)
        {
            XamlReader.Load(this);

            wizPages.SelectedIndexChanged += PageControl_SelectedIndexChanged;
            accCategories.SelectedItemChanged += AccCategories_SelectedItemChanged;

            fController = new OptionsDlgController(this);
            fController.InitView(null);
            fController.UpdateView();

            BuildAccordion();

            fController.TreeDesignPage.ChangeSeparateDepth();
        }

        private void AddCategoryGroup(LSID lsid)
        {
            fAccGroupItems.Add((accCategories.AddGroup(LangMan.LS(lsid)), lsid));
        }

        private void AddCategoryItem(WizardPage page)
        {
            fAccPageItems.Add(accCategories.AddItem(page.Text, page));
        }

        private void BuildAccordion()
        {
            // the header texts of the pages are localized by the controller in SetLocale() before this

            AddCategoryGroup(LSID.Common);
            AddCategoryItem(pageComOther);
            AddCategoryItem(pageComBackup);
            AddCategoryItem(pageGEDCOM);
            AddCategoryItem(pageMultimedia);

            AddCategoryGroup(LSID.Charts);
            AddCategoryItem(pageTreePersons);
            AddCategoryItem(pageTreeDesign);
            AddCategoryItem(pageAncCircle);

            AddCategoryGroup(LSID.Interface);
            AddCategoryItem(pageViewCommon);
            AddCategoryItem(pageNames);
            AddCategoryItem(pageViewPersons);
            AddCategoryItem(pageNavigation);
            AddCategoryItem(pageGeo);

            AddCategoryGroup(LSID.Reports);
            AddCategoryItem(pagePedigree);
            AddCategoryItem(pageFamilyBook);
            AddCategoryItem(pageTreesAlbum);

            AddCategoryGroup(LSID.Other);
            AddCategoryItem(pageSpecials);
            AddCategoryItem(pageEventTypes);
            AddCategoryItem(pageNamesTable);
            AddCategoryItem(pagePlugins);

            accCategories.SelectItem(pageComOther);
            wizPages.SelectedPage = pageComOther;
        }

        private void AccCategories_SelectedItemChanged(object sender, EventArgs e)
        {
            var page = accCategories.SelectedItem?.Data as WizardPage;
            if (page != null && wizPages.SelectedPage != page) {
                wizPages.SelectedPage = page;
            }
        }

        private void PageControl_SelectedIndexChanged(object sender, EventArgs e)
        {
            var page = wizPages.SelectedPage;

            if (page == pageEventTypes) {
                fController.ChangeTab();
            }

            btnResetDefaults.Enabled = page != pageEventTypes && page != pageNamesTable && page != pagePlugins;
        }

        void IOptionsDlg.UpdateAccordionCaptions()
        {
            foreach (var (item, lsid) in fAccGroupItems) {
                item.Text = LangMan.LS(lsid);
            }

            foreach (AccordionItem item in fAccPageItems) {
                item.Text = ((WizardPage)item.Data).Text;
            }

            accCategories.RefreshCaptions();
        }

        void IOptionsDlg.UpdateCircleChartsOptions()
        {
            pageAncCircle.Options = fController.Options.CircleChartOptions;
            pageAncCircle.UpdateControls();
        }

        void IOptionsDlg.AcceptCircleChartsOptions()
        {
            pageAncCircle.AcceptChanges();
        }

        private void btnResetDefaults_Click(object sender, EventArgs e)
        {
            var page = wizPages.SelectedPage;

            if (page == pageComOther) {
                // common
                fController.CommonPage.ResetDefaults();
            } else if (page == pageComBackup) {
                // backup
                fController.BackupPage.ResetDefaults();
            } else if (page == pageGEDCOM) {
                // gedcom
                fController.GEDCOMPage.ResetDefaults();
            } else if (page == pageMultimedia) {
                // multimedia
                fController.MediaPage.ResetDefaults();
            } else if (page == pageTreePersons) {
                // tree persons
                fController.TreePersonsPage.ResetDefaults();
            } else if (page == pageTreeDesign) {
                // tree design
                fController.TreeDesignPage.ResetDefaults();
            } else if (page == pageAncCircle) {
                // circle
                fController.ResetCircleChartsOptions();
            } else if (page == pageViewCommon) {
                // common view
                fController.ViewCommonPage.ResetDefaults();
            } else if (page == pageNames) {
                // names
                fController.NamesPage.ResetDefaults();
            } else if (page == pageNavigation) {
                // navigation
                fController.NavigationPage.ResetDefaults();
            } else if (page == pageGeo) {
                // geo
                fController.GeoPage.ResetDefaults();
            } else if (page == pageViewPersons) {
                // individuals
                fController.ColumnsPage.ResetDefaults();
            } else if (page == pagePedigree) {
                // pedigrees
                fController.PedigreePage.ResetDefaults();
            } else if (page == pageFamilyBook) {
                // family book
                fController.FamilyBookPage.ResetDefaults();
            } else if (page == pageTreesAlbum) {
                // trees album
                fController.TreesAlbumPage.ResetDefaults();
            } else if (page == pageSpecials) {
                // specials
                fController.SpecialsPage.ResetDefaults();
            }
        }

        public void SetPage(OptionsPage page)
        {
            WizardPage target;

            switch (page) {
                case OptionsPage.opCommon:
                    target = pageComOther;
                    break;

                case OptionsPage.opTreeChart:
                    target = pageTreePersons;
                    break;

                case OptionsPage.opCircleChart:
                    target = pageAncCircle;
                    break;

                case OptionsPage.opInterface:
                    target = pageViewCommon;
                    break;

                case OptionsPage.opPedigree:
                    target = pagePedigree;
                    break;

                case OptionsPage.opMultimedia:
                    target = pageMultimedia;
                    break;

                default:
                    target = null;
                    break;
            }

            if (target != null) {
                wizPages.SelectedPage = target;
                accCategories.SelectItem(target);
            }
        }

        public void SetLocale()
        {
            fController.SetLocale();
        }

        public override bool SkipTheme(IDisposable component)
        {
            if (component == accCategories) {
                return true;
            }

            // swatches carry runtime-assigned colors (tree design, ancestors circle, font pages);
            // the early return also protects their inner caption labels from ThemeLabelHandler
            if (component is GKSwatchPanel) {
                return true;
            }

            return false;
        }
    }
}
