/*
 *  GEDKeeper, the personal genealogical database editor.
 *  Copyright (C) 2009-2026 by Sergey V. Zhdanovskih.
 *
 *  Licensed under the GNU General Public License (GPL) v3.
 *  See LICENSE file in the project root for full license information.
 */

using System;
using GKCore;
using GKCore.Controllers;
using GKCore.Design.Views;
using GKCore.Lists;
using GKCore.Locales;
using GKCore.Options;

namespace GKUI.Forms
{
    public sealed partial class OptionsDlg : CommonDialog<IOptionsDlg, OptionsDlgController>, ILocalizable, IOptionsDlg
    {
        #region View Interface

        ISheetList IOptionsDlg.EventTypesList
        {
            get { return (ISheetList)pageEventTypes.GetControl("slEventTypes"); }
        }

        #endregion


        public OptionsDlg(IHost host)
        {
            InitializeComponent();

            PageControl1.PositionChanged += PageControl1_PositionChanged;

            fController = new OptionsDlgController(this);
            fController.InitView(null);
            fController.UpdateView();

            fController.TreeDesignPage.ChangeSeparateDepth();
        }

        void IOptionsDlg.UpdateAccordionCaptions()
        {
            // the dialog has no navigation accordion; the tab headers are bound
            // to the page headers and update themselves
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

        private void PageControl1_PositionChanged(object sender, EventArgs e)
        {
            // FIXME: When switching between tabs multiple times, nested tabs disappear.

            switch (PageControl1.SelectedTabIndex) {
                case 0: // common
                case 1: // backup
                case 2: // multimedia
                case 3: // charts
                    //UIHelper.ResetTabViewLayout(tabsCharts); // did not help
                    break;

                case 4: // interface
                    //UIHelper.ResetTabViewLayout(PageControl2); // did not help
                    break;

                case 5: // pedigrees
                case 6: // family book
                case 7: // specials
                case 8: // gedcom
                case 9: // event types
                case 10: // names table
                case 11: // trees album
                    break;
            }
        }

        private void btnResetDefaults_Click(object sender, EventArgs e)
        {
            switch (PageControl1.SelectedTabIndex) {
                case 0:
                    // common
                    fController.CommonPage.ResetDefaults();
                    break;

                case 1:
                    // backup
                    fController.BackupPage.ResetDefaults();
                    break;

                case 2:
                    // multimedia
                    fController.MediaPage.ResetDefaults();
                    break;

                case 3:
                    // charts
                    switch (tabsCharts.SelectedTabIndex) {
                        case 0:
                            // tree
                            fController.TreePersonsPage.ResetDefaults();
                            break;
                        case 1:
                            // circle
                            fController.ResetCircleChartsOptions();
                            break;
                    }
                    break;

                case 4:
                    // interface
                    switch (PageControl2.SelectedTabIndex) {
                        case 0:
                            // common view
                            fController.ViewCommonPage.ResetDefaults();
                            break;
                        case 1:
                            // names
                            fController.NamesPage.ResetDefaults();
                            break;
                        case 2:
                            // individuals
                            fController.ColumnsPage.ResetDefaults();
                            break;
                        case 3:
                            // navigation
                            fController.NavigationPage.ResetDefaults();
                            break;
                        case 4:
                            // geo
                            fController.GeoPage.ResetDefaults();
                            break;
                    }
                    break;

                case 5:
                    // pedigrees
                    fController.PedigreePage.ResetDefaults();
                    break;

                case 6:
                    // family book
                    fController.FamilyBookPage.ResetDefaults();
                    break;

                case 7:
                    // specials
                    fController.SpecialsPage.ResetDefaults();
                    break;

                case 8:
                    // gedcom
                    fController.GEDCOMPage.ResetDefaults();
                    break;

                case 9:
                    // event types
                    break;

                case 10:
                    // names table
                    break;

                case 11:
                    // trees album
                    fController.TreesAlbumPage.ResetDefaults();
                    break;
            }
        }

        public void SetPage(OptionsPage page)
        {
            switch (page) {
                case OptionsPage.opCommon:
                    PageControl1.SelectedTabIndex = 0;
                    break;

                case OptionsPage.opTreeChart:
                    PageControl1.SelectedTabIndex = 3;
                    tabsCharts.SelectedTabIndex = 0;
                    break;

                case OptionsPage.opCircleChart:
                    PageControl1.SelectedTabIndex = 3;
                    tabsCharts.SelectedTabIndex = 1;
                    break;

                case OptionsPage.opInterface:
                    PageControl1.SelectedTabIndex = 4;
                    break;

                case OptionsPage.opPedigree:
                    PageControl1.SelectedTabIndex = 5;
                    break;

                case OptionsPage.opMultimedia:
                    PageControl1.SelectedTabIndex = 2;
                    break;
            }
        }

        public void SetLocale()
        {
            fController.SetLocale();
        }
    }
}
