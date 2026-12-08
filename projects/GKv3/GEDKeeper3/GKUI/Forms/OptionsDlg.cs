/*
 *  GEDKeeper, the personal genealogical database editor.
 *  Copyright (C) 2009-2026 by Sergey V. Zhdanovskih.
 *
 *  Licensed under the GNU General Public License (GPL) v3.
 *  See LICENSE file in the project root for full license information.
 */

using System;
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
        private OptionsPluginsPage pagePlugins;
        private Button btnResetDefaults;
        private GKSheetList slEventTypes;

#pragma warning restore CS0169, CS0649, IDE0044, IDE0051
        #endregion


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

        private void BuildAccordion()
        {
            // the header texts of the pages are localized by the controller in SetLocale() before this

            accCategories.AddGroup(LangMan.LS(LSID.Common));
            accCategories.AddItem(pageComOther.Text, pageComOther);
            accCategories.AddItem(pageComBackup.Text, pageComBackup);
            accCategories.AddItem(pageGEDCOM.Text, pageGEDCOM);
            accCategories.AddItem(pageMultimedia.Text, pageMultimedia);

            accCategories.AddGroup(LangMan.LS(LSID.Charts));
            accCategories.AddItem(pageTreePersons.Text, pageTreePersons);
            accCategories.AddItem(pageTreeDesign.Text, pageTreeDesign);
            accCategories.AddItem(pageAncCircle.Text, pageAncCircle);

            accCategories.AddGroup(LangMan.LS(LSID.Interface));
            accCategories.AddItem(pageViewCommon.Text, pageViewCommon);
            accCategories.AddItem(pageNames.Text, pageNames);
            accCategories.AddItem(pageViewPersons.Text, pageViewPersons);
            accCategories.AddItem(pageNavigation.Text, pageNavigation);
            accCategories.AddItem(pageGeo.Text, pageGeo);

            accCategories.AddGroup(LangMan.LS(LSID.Reports));
            accCategories.AddItem(pagePedigree.Text, pagePedigree);
            accCategories.AddItem(pageFamilyBook.Text, pageFamilyBook);
            accCategories.AddItem(pageTreesAlbum.Text, pageTreesAlbum);

            accCategories.AddGroup(LangMan.LS(LSID.Other));
            accCategories.AddItem(pageSpecials.Text, pageSpecials);
            accCategories.AddItem(pageEventTypes.Text, pageEventTypes);
            accCategories.AddItem(pagePlugins.Text, pagePlugins);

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

            btnResetDefaults.Enabled = page != pageEventTypes && page != pagePlugins;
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
