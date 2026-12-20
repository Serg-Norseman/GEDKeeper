/*
 *  GEDKeeper, the personal genealogical database editor.
 *  Copyright (C) 2009-2026 by Sergey V. Zhdanovskih.
 *
 *  Licensed under the GNU General Public License (GPL) v3.
 *  See LICENSE file in the project root for full license information.
 */

using System;
using System.Collections.Generic;
using System.Windows.Forms;
using GKCore;
using GKCore.Controllers;
using GKCore.Design.Controls;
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
        private readonly List<(AccordionItem Item, LSID Lsid)> fAccGroupItems = new List<(AccordionItem, LSID)>();
        private readonly List<AccordionItem> fAccPageItems = new List<AccordionItem>();

        #region View Interface

        ISheetList IOptionsDlg.EventTypesList
        {
            get { return (ISheetList)GetControl("slEventTypes"); }
        }

        #endregion


        public OptionsDlg(IHost host)
        {
            InitializeComponent();

            PageControl1.SelectedIndexChanged += PageControl_SelectedIndexChanged;
            accCategories.SelectedIndexChanged += AccCategories_SelectedIndexChanged;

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

        private void AddCategoryItem(TabPage page)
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

            accCategories.SetItemSelected(0);
            PageControl1.SelectedTab = pageComOther;
        }

        private void AccCategories_SelectedIndexChanged(object sender, EventArgs e)
        {
            var item = accCategories.SelectedItem as AccordionItem;
            if (item != null && !item.IsGroup && PageControl1.SelectedTab != (TabPage)item.Data) {
                PageControl1.SelectedTab = (TabPage)item.Data;
            }
        }

        private void PageControl_SelectedIndexChanged(object sender, EventArgs e)
        {
            if (PageControl1.SelectedTab == pageEventTypes) {
                fController.ChangeTab();
            }

            btnResetDefaults.Enabled = PageControl1.SelectedTab != pageEventTypes && PageControl1.SelectedTab != pageNamesTable && PageControl1.SelectedTab != pagePlugins;
        }

        void IOptionsDlg.UpdateAccordionCaptions()
        {
            foreach (var (item, lsid) in fAccGroupItems) {
                item.Text = LangMan.LS(lsid);
            }

            foreach (AccordionItem item in fAccPageItems) {
                item.Text = ((TabPage)item.Data).Text;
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
            var page = PageControl1.SelectedTab;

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
            TabPage target;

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
                PageControl1.SelectedTab = target;
                accCategories.SelectItem(target);
            }
        }

        public void SetLocale()
        {
            fController.SetLocale();
        }

        public override bool SkipTheme(IDisposable component)
        {
            // color swatches carry runtime-assigned colors (tree design, ancestors circle pages)
            if (component is Control control) {
                switch (control.Name) {
                    case "panMaleColor":
                    case "panFemaleColor":
                    case "panUnkSexColor":
                    case "panUnHusbandColor":
                    case "panUnWifeColor":
                    case "acb0":
                    case "acb1":
                    case "acb2":
                    case "acb3":
                    case "acb4":
                    case "acb5":
                    case "acb6":
                    case "acb7":
                    case "acbText":
                    case "acbBack":
                    case "acbLine":
                        return true;
                }
            }

            return false;
        }
    }
}
