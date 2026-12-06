/*
 *  GEDKeeper, the personal genealogical database editor.
 *  Copyright (C) 2009-2026 by Sergey V. Zhdanovskih.
 *
 *  Licensed under the GNU General Public License (GPL) v3.
 *  See LICENSE file in the project root for full license information.
 */

using System.Threading.Tasks;
using GKCore.Design;
using GKCore.Design.Controls;
using GKCore.Locales;
using GKCore.Options;

namespace GKCore.Controllers
{
    /// <summary>
    /// Page controller of the options dialog (pageComOther).
    /// The controls `chkShowEventsOnlyAlive` (GKv3 only) and `chkDisplayFullFileName`
    /// (absent in GKvX) are string-kept.
    /// </summary>
    public sealed class CommonPageController : OptionsPageController
    {
        #region Design components
#pragma warning disable CS0649, IDE0044

        private IGroupBox _grpInternet;
        private ICheckBox _chkUseProxy;
        private ILabel _lblProxyServer;
        private ITextBox _txtProxyServer;
        private ILabel _lblProxyPort;
        private ITextBox _txtProxyPort;
        private ILabel _lblProxyLogin;
        private ITextBox _txtProxyLogin;
        private ILabel _lblProxyPassword;
        private ITextBox _txtProxyPass;
        private IGroupBox _grpOther;
        private ICheckBox _chkShowOnStart;
        private ICheckBox _chkLoadRecentFiles;
        private ICheckBox _chkAutoCheckUpdates;
        private ICheckBox _chkDialogClosingWarn;
        private ILabel _lblChartWindowsShowMode;
        private IComboBox _cmbChartWindowsShowMode;
        private ICheckBox _chkKeepInfoPansOverallSize;
        private ILabel _lblLanguage;
        private IComboBox _cmbLanguages;
        private ILabel _lblCertaintyAlgorithm;
        private IComboBox _cmbCertaintyAlgorithm;

#pragma warning restore CS0649, IDE0044
        #endregion

        public CommonPageController(IControlHost view, GlobalOptions options) : base(view, options)
        {
        }

        protected override void OnInitialize()
        {
            _cmbLanguages.ReadOnly = true;
            _cmbCertaintyAlgorithm.ReadOnly = true;

            if (!IsTerm) {
                _cmbChartWindowsShowMode.ReadOnly = true;
            }
        }

        public override void SetLocale()
        {
            if (!AppHost.Instance.HasFeatureSupport(Feature.Mobile)) {
                GetControl<ITabPage>("pageComOther").Text = LangMan.LS(LSID.Common);
            }

            if (!IsTerm) {
                _grpInternet.Text = LangMan.LS(LSID.Internet);
                _chkUseProxy.Text = LangMan.LS(LSID.ProxyUse);
                _lblProxyServer.Text = LangMan.LS(LSID.ProxyServer);
                _lblProxyPort.Text = LangMan.LS(LSID.ProxyPort);
                _lblProxyLogin.Text = LangMan.LS(LSID.ProxyLogin);
                _lblProxyPassword.Text = LangMan.LS(LSID.Password);
            }

            _grpOther.Text = LangMan.LS(LSID.Other);
            _chkShowOnStart.Text = LangMan.LS(LSID.StartupTips);
            if (AppHost.Instance.HasFeatureSupport(Feature.DesktopV3)) {
                GetControl<ICheckBox>("chkShowEventsOnlyAlive").Text = LangMan.LS(LSID.ShowEventsOnlyAlive);
            }

            _chkLoadRecentFiles.Text = LangMan.LS(LSID.LoadRecentFiles);
            _chkAutoCheckUpdates.Text = LangMan.LS(LSID.AutoCheckUpdates);
            _chkDialogClosingWarn.Text = LangMan.LS(LSID.WarnForClosingDialog);

            if (!AppHost.Instance.HasFeatureSupport(Feature.Mobile)) {
                GetControl<ICheckBox>("chkDisplayFullFileName").Text = LangMan.LS(LSID.DisplayFullFileName);
            }

            if (!IsTerm) {
                _lblChartWindowsShowMode.Text = LangMan.LS(LSID.ChartWindowsShowMode);
                _cmbChartWindowsShowMode.Clear();
                for (ChartWindowsShowMode cwsm = ChartWindowsShowMode.Default; cwsm <= ChartWindowsShowMode.RightHalf; cwsm++) {
                    _cmbChartWindowsShowMode.AddItem(LangMan.LS(GKData.ChartWindowsShowModes[(int)cwsm]), cwsm);
                }
            }

            _chkKeepInfoPansOverallSize.Text = LangMan.LS(LSID.KeepInfoPansOverallSize);

            _lblLanguage.Text = LangMan.LS(LSID.Language);
            _lblCertaintyAlgorithm.Text = LangMan.LS(LSID.CertaintyAlgorithm);
            _cmbCertaintyAlgorithm.Clear();
            for (var ca = CertaintyAlgorithm.WeightedAverage; ca <= CertaintyAlgorithm.Maximum; ca++) {
                _cmbCertaintyAlgorithm.AddItem(LangMan.LS(GKData.CertaintyAlgorithms[(int)ca].Name), ca);
            }
        }

        public void UpdateProxyOptions()
        {
            if (IsTerm) return;

            var isMobile = AppHost.Instance.HasFeatureSupport(Feature.Mobile);
            _grpInternet.Visible = !isMobile;

            var hasInternetProxy = AppHost.Instance.HasFeatureSupport(Feature.InternetProxy);
            _grpInternet.Enabled = hasInternetProxy;

            _chkUseProxy.Checked = fOptions.Proxy.UseProxy && hasInternetProxy;
            _txtProxyServer.Text = fOptions.Proxy.Server;
            _txtProxyPort.Text = fOptions.Proxy.Port;
            _txtProxyLogin.Text = fOptions.Proxy.Login;
            _txtProxyPass.Text = fOptions.Proxy.Password;
        }

        public void UpdateOtherOptions()
        {
            var isMobile = AppHost.Instance.HasFeatureSupport(Feature.Mobile);

            _chkShowOnStart.Checked = fOptions.ShowTips;
            if (AppHost.Instance.HasFeatureSupport(Feature.DesktopV3)) {
                GetControl<ICheckBox>("chkShowEventsOnlyAlive").Checked = fOptions.ShowTipsOnlyAlive;
            }

            var hasRecentFilesLoad = AppHost.Instance.HasFeatureSupport(Feature.RecentFilesLoad);
            _chkLoadRecentFiles.Checked = fOptions.LoadRecentFiles && hasRecentFilesLoad;
            _chkLoadRecentFiles.Enabled = hasRecentFilesLoad;

            _chkAutoCheckUpdates.Checked = fOptions.AutoCheckUpdates;
            _chkDialogClosingWarn.Checked = fOptions.DialogClosingWarn;

            if (!AppHost.Instance.HasFeatureSupport(Feature.Mobile)) {
                GetControl<ICheckBox>("chkDisplayFullFileName").Checked = fOptions.DisplayFullFileName;
            }

            if (!IsTerm) {
                var chartWinMode = !isMobile ? fOptions.ChartWindowsShowMode : ChartWindowsShowMode.Default;
                _cmbChartWindowsShowMode.SetSelectedTag(chartWinMode);
                _cmbChartWindowsShowMode.Visible = !isMobile;
                _lblChartWindowsShowMode.Visible = !isMobile;
            }

            _chkKeepInfoPansOverallSize.Checked = fOptions.KeepInfoPansOverallSize && !isMobile;
            _chkKeepInfoPansOverallSize.Visible = !isMobile;

            var combo = _cmbLanguages;
            combo.Clear();
            combo.AddItem(LangMan.LS_DEF_NAME, LangMan.LS_DEF_CODE);
            foreach (LangRecord lngRec in GlobalOptions.Instance.Languages) {
                if (lngRec.Code != LangMan.LS_DEF_CODE) {
                    combo.AddItem(lngRec.Name, lngRec.Code);
                }
            }
            combo.SetSelectedTag(fOptions.InterfaceLang, true);

            _cmbCertaintyAlgorithm.SetSelectedTag(fOptions.CertaintyAlgorithm);
        }

        public void ChangeOtherOption()
        {
            bool tips = _chkShowOnStart.Checked;
            if (AppHost.Instance.HasFeatureSupport(Feature.DesktopV3)) {
                GetControl<ICheckBox>("chkShowEventsOnlyAlive").Enabled = tips;
            }
        }

        public async Task AcceptLanguage()
        {
            var item = _cmbLanguages.SelectedItem as ComboItem<int>;
            if (item != null && item.Tag != GlobalOptions.Instance.InterfaceLang) {
                // the reload saves and re-reads the event definitions,
                // so it must run only on an actual language change
                await AppHost.Instance.LoadLanguage(item.Tag, false);
            }
        }

        public override void UpdateView()
        {
            UpdateProxyOptions();
            UpdateOtherOptions();
        }

        public override async void AcceptChanges()
        {
            if (!IsTerm) {
                fOptions.Proxy.UseProxy = _chkUseProxy.Checked;
                fOptions.Proxy.Server = _txtProxyServer.Text;
                fOptions.Proxy.Port = _txtProxyPort.Text;
                fOptions.Proxy.Login = _txtProxyLogin.Text;
                fOptions.Proxy.Password = _txtProxyPass.Text;

                fOptions.ChartWindowsShowMode = _cmbChartWindowsShowMode.GetSelectedTag<ChartWindowsShowMode>();
            }

            fOptions.ShowTips = _chkShowOnStart.Checked;
            if (AppHost.Instance.HasFeatureSupport(Feature.DesktopV3)) {
                fOptions.ShowTipsOnlyAlive = GetControl<ICheckBox>("chkShowEventsOnlyAlive").Checked;
            }

            fOptions.LoadRecentFiles = _chkLoadRecentFiles.Checked;
            fOptions.AutoCheckUpdates = _chkAutoCheckUpdates.Checked;
            fOptions.DialogClosingWarn = _chkDialogClosingWarn.Checked;
            fOptions.KeepInfoPansOverallSize = _chkKeepInfoPansOverallSize.Checked;

            if (!AppHost.Instance.HasFeatureSupport(Feature.Mobile)) {
                fOptions.DisplayFullFileName = GetControl<ICheckBox>("chkDisplayFullFileName").Checked;
            }

            await AcceptLanguage();

            fOptions.CertaintyAlgorithm = _cmbCertaintyAlgorithm.GetSelectedTag<CertaintyAlgorithm>();
        }

        public override void ResetDefaults()
        {
            fOptions.Proxy.ResetDefaults();

            fOptions.ShowTips = true;
            fOptions.ShowTipsOnlyAlive = true;
            fOptions.LoadRecentFiles = false;
            fOptions.AutoCheckUpdates = true;
            fOptions.DialogClosingWarn = false;
            fOptions.ChartWindowsShowMode = ChartWindowsShowMode.Default;
            fOptions.KeepInfoPansOverallSize = false;
            fOptions.CertaintyAlgorithm = CertaintyAlgorithm.WeightedAverage;
            fOptions.DisplayFullFileName = false;

            UpdateView();
        }
    }
}
