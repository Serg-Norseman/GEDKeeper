namespace GKUI.Forms.Options
{
    partial class OptionsCommonPage
    {
        private System.Windows.Forms.CheckBox chkAutoCheckUpdates;
        private System.Windows.Forms.CheckBox chkDialogClosingWarn;
        private System.Windows.Forms.CheckBox chkDisplayFullFileName;
        private System.Windows.Forms.CheckBox chkKeepInfoPansOverallSize;
        private System.Windows.Forms.CheckBox chkLoadRecentFiles;
        private System.Windows.Forms.CheckBox chkShowEventsOnlyAlive;
        private System.Windows.Forms.CheckBox chkShowOnStart;
        private System.Windows.Forms.CheckBox chkUseProxy;
        private System.Windows.Forms.ComboBox cmbCertaintyAlgorithm;
        private System.Windows.Forms.ComboBox cmbChartWindowsShowMode;
        private System.Windows.Forms.ComboBox cmbLanguages;
        private System.Windows.Forms.GroupBox grpInternet;
        private System.Windows.Forms.GroupBox grpOther;
        private System.Windows.Forms.Label lblCertaintyAlgorithm;
        private System.Windows.Forms.Label lblChartWindowsShowMode;
        private System.Windows.Forms.Label lblLanguage;
        private System.Windows.Forms.Label lblProxyLogin;
        private System.Windows.Forms.Label lblProxyPassword;
        private System.Windows.Forms.Label lblProxyPort;
        private System.Windows.Forms.Label lblProxyServer;
        private System.Windows.Forms.TextBox txtProxyLogin;
        private System.Windows.Forms.TextBox txtProxyPass;
        private System.Windows.Forms.TextBox txtProxyPort;
        private System.Windows.Forms.TextBox txtProxyServer;

        private void InitializeComponent()
        {
            this.lblCertaintyAlgorithm = new System.Windows.Forms.Label();
            this.cmbCertaintyAlgorithm = new System.Windows.Forms.ComboBox();
            this.lblLanguage = new System.Windows.Forms.Label();
            this.grpInternet = new System.Windows.Forms.GroupBox();
            this.lblProxyServer = new System.Windows.Forms.Label();
            this.lblProxyPort = new System.Windows.Forms.Label();
            this.lblProxyLogin = new System.Windows.Forms.Label();
            this.lblProxyPassword = new System.Windows.Forms.Label();
            this.chkUseProxy = new System.Windows.Forms.CheckBox();
            this.txtProxyServer = new System.Windows.Forms.TextBox();
            this.txtProxyPort = new System.Windows.Forms.TextBox();
            this.txtProxyLogin = new System.Windows.Forms.TextBox();
            this.txtProxyPass = new System.Windows.Forms.TextBox();
            this.grpOther = new System.Windows.Forms.GroupBox();
            this.chkDialogClosingWarn = new System.Windows.Forms.CheckBox();
            this.chkAutoCheckUpdates = new System.Windows.Forms.CheckBox();
            this.chkLoadRecentFiles = new System.Windows.Forms.CheckBox();
            this.chkShowEventsOnlyAlive = new System.Windows.Forms.CheckBox();
            this.chkShowOnStart = new System.Windows.Forms.CheckBox();
            this.cmbLanguages = new System.Windows.Forms.ComboBox();
            this.lblChartWindowsShowMode = new System.Windows.Forms.Label();
            this.cmbChartWindowsShowMode = new System.Windows.Forms.ComboBox();
            this.chkKeepInfoPansOverallSize = new System.Windows.Forms.CheckBox();
            this.chkDisplayFullFileName = new System.Windows.Forms.CheckBox();
            this.grpInternet.SuspendLayout();
            this.grpOther.SuspendLayout();
            this.SuspendLayout();
            // pageComOther
            //
            this.Controls.Add(this.lblCertaintyAlgorithm);
            this.Controls.Add(this.cmbCertaintyAlgorithm);
            this.Controls.Add(this.lblLanguage);
            this.Controls.Add(this.cmbLanguages);
            this.Controls.Add(this.grpOther);
            this.Controls.Add(this.grpInternet);
            this.Location = new System.Drawing.Point(4, 26);
            this.Margin = new System.Windows.Forms.Padding(2);
            this.Name = "pageComOther";
            this.Padding = new System.Windows.Forms.Padding(10);
            this.Size = new System.Drawing.Size(741, 762);
            this.TabIndex = 0;
            this.Text = "pageComOther";
            //
            // lblLanguage
            //
            this.lblLanguage.AutoSize = true;
            this.lblLanguage.Location = new System.Drawing.Point(11, 538);
            this.lblLanguage.Margin = new System.Windows.Forms.Padding(2, 0, 2, 0);
            this.lblLanguage.Name = "lblLanguage";
            this.lblLanguage.Size = new System.Drawing.Size(80, 17);
            this.lblLanguage.TabIndex = 0;
            this.lblLanguage.Text = "lblLanguage";
            //
            // cmbLanguages
            //
            this.cmbLanguages.DropDownStyle = System.Windows.Forms.ComboBoxStyle.DropDownList;
            this.cmbLanguages.Location = new System.Drawing.Point(104, 534);
            this.cmbLanguages.Margin = new System.Windows.Forms.Padding(2);
            this.cmbLanguages.Name = "cmbLanguages";
            this.cmbLanguages.Size = new System.Drawing.Size(230, 25);
            this.cmbLanguages.TabIndex = 4;
            //
            // lblCertaintyAlgorithm
            //
            this.lblCertaintyAlgorithm.AutoSize = true;
            this.lblCertaintyAlgorithm.Location = new System.Drawing.Point(11, 577);
            this.lblCertaintyAlgorithm.Margin = new System.Windows.Forms.Padding(2, 0, 2, 0);
            this.lblCertaintyAlgorithm.Name = "lblCertaintyAlgorithm";
            this.lblCertaintyAlgorithm.Size = new System.Drawing.Size(125, 17);
            this.lblCertaintyAlgorithm.TabIndex = 7;
            this.lblCertaintyAlgorithm.Text = "Certainty algorithm";
            //
            // cmbCertaintyAlgorithm
            //
            this.cmbCertaintyAlgorithm.DropDownStyle = System.Windows.Forms.ComboBoxStyle.DropDownList;
            this.cmbCertaintyAlgorithm.Location = new System.Drawing.Point(300, 573);
            this.cmbCertaintyAlgorithm.Margin = new System.Windows.Forms.Padding(2);
            this.cmbCertaintyAlgorithm.Name = "cmbCertaintyAlgorithm";
            this.cmbCertaintyAlgorithm.Size = new System.Drawing.Size(220, 25);
            this.cmbCertaintyAlgorithm.TabIndex = 8;
            //
            // grpInternet
            //
            this.grpInternet.Controls.Add(this.lblProxyServer);
            this.grpInternet.Controls.Add(this.lblProxyPort);
            this.grpInternet.Controls.Add(this.lblProxyLogin);
            this.grpInternet.Controls.Add(this.lblProxyPassword);
            this.grpInternet.Controls.Add(this.chkUseProxy);
            this.grpInternet.Controls.Add(this.txtProxyServer);
            this.grpInternet.Controls.Add(this.txtProxyPort);
            this.grpInternet.Controls.Add(this.txtProxyLogin);
            this.grpInternet.Controls.Add(this.txtProxyPass);
            this.grpInternet.Location = new System.Drawing.Point(11, 10);
            this.grpInternet.Margin = new System.Windows.Forms.Padding(2);
            this.grpInternet.Name = "grpInternet";
            this.grpInternet.Padding = new System.Windows.Forms.Padding(2);
            this.grpInternet.Size = new System.Drawing.Size(324, 195);
            this.grpInternet.TabIndex = 1;
            this.grpInternet.TabStop = false;
            this.grpInternet.Text = "grpInternet";
            //
            // lblProxyServer
            //
            this.lblProxyServer.AutoSize = true;
            this.lblProxyServer.Location = new System.Drawing.Point(12, 61);
            this.lblProxyServer.Margin = new System.Windows.Forms.Padding(2, 0, 2, 0);
            this.lblProxyServer.Name = "lblProxyServer";
            this.lblProxyServer.Size = new System.Drawing.Size(97, 17);
            this.lblProxyServer.TabIndex = 0;
            this.lblProxyServer.Text = "lblProxyServer";
            //
            // lblProxyPort
            //
            this.lblProxyPort.AutoSize = true;
            this.lblProxyPort.Location = new System.Drawing.Point(12, 90);
            this.lblProxyPort.Margin = new System.Windows.Forms.Padding(2, 0, 2, 0);
            this.lblProxyPort.Name = "lblProxyPort";
            this.lblProxyPort.Size = new System.Drawing.Size(83, 17);
            this.lblProxyPort.TabIndex = 1;
            this.lblProxyPort.Text = "lblProxyPort";
            //
            // lblProxyLogin
            //
            this.lblProxyLogin.AutoSize = true;
            this.lblProxyLogin.Location = new System.Drawing.Point(12, 120);
            this.lblProxyLogin.Margin = new System.Windows.Forms.Padding(2, 0, 2, 0);
            this.lblProxyLogin.Name = "lblProxyLogin";
            this.lblProxyLogin.Size = new System.Drawing.Size(90, 17);
            this.lblProxyLogin.TabIndex = 2;
            this.lblProxyLogin.Text = "lblProxyLogin";
            //
            // lblProxyPassword
            //
            this.lblProxyPassword.AutoSize = true;
            this.lblProxyPassword.Location = new System.Drawing.Point(12, 149);
            this.lblProxyPassword.Margin = new System.Windows.Forms.Padding(2, 0, 2, 0);
            this.lblProxyPassword.Name = "lblProxyPassword";
            this.lblProxyPassword.Size = new System.Drawing.Size(115, 17);
            this.lblProxyPassword.TabIndex = 3;
            this.lblProxyPassword.Text = "lblProxyPassword";
            //
            // chkUseProxy
            //
            this.chkUseProxy.AutoSize = true;
            this.chkUseProxy.Location = new System.Drawing.Point(22, 29);
            this.chkUseProxy.Margin = new System.Windows.Forms.Padding(2);
            this.chkUseProxy.Name = "chkUseProxy";
            this.chkUseProxy.Size = new System.Drawing.Size(111, 21);
            this.chkUseProxy.TabIndex = 0;
            this.chkUseProxy.Text = "chkUseProxy";
            //
            // txtProxyServer
            //
            this.txtProxyServer.Location = new System.Drawing.Point(112, 58);
            this.txtProxyServer.Margin = new System.Windows.Forms.Padding(2);
            this.txtProxyServer.Name = "txtProxyServer";
            this.txtProxyServer.Size = new System.Drawing.Size(192, 24);
            this.txtProxyServer.TabIndex = 1;
            //
            // txtProxyPort
            //
            this.txtProxyPort.Location = new System.Drawing.Point(112, 88);
            this.txtProxyPort.Margin = new System.Windows.Forms.Padding(2);
            this.txtProxyPort.Name = "txtProxyPort";
            this.txtProxyPort.Size = new System.Drawing.Size(192, 24);
            this.txtProxyPort.TabIndex = 2;
            //
            // txtProxyLogin
            //
            this.txtProxyLogin.Location = new System.Drawing.Point(112, 118);
            this.txtProxyLogin.Margin = new System.Windows.Forms.Padding(2);
            this.txtProxyLogin.Name = "txtProxyLogin";
            this.txtProxyLogin.Size = new System.Drawing.Size(192, 24);
            this.txtProxyLogin.TabIndex = 3;
            //
            // txtProxyPass
            //
            this.txtProxyPass.Location = new System.Drawing.Point(112, 146);
            this.txtProxyPass.Margin = new System.Windows.Forms.Padding(2);
            this.txtProxyPass.Name = "txtProxyPass";
            this.txtProxyPass.PasswordChar = '*';
            this.txtProxyPass.Size = new System.Drawing.Size(192, 24);
            this.txtProxyPass.TabIndex = 4;
            this.txtProxyPass.Text = "txtProxyPass";
            //
            // grpOther
            //
            this.grpOther.Controls.Add(this.chkKeepInfoPansOverallSize);
            this.grpOther.Controls.Add(this.lblChartWindowsShowMode);
            this.grpOther.Controls.Add(this.cmbChartWindowsShowMode);
            this.grpOther.Controls.Add(this.chkDisplayFullFileName);
            this.grpOther.Controls.Add(this.chkDialogClosingWarn);
            this.grpOther.Controls.Add(this.chkAutoCheckUpdates);
            this.grpOther.Controls.Add(this.chkLoadRecentFiles);
            this.grpOther.Controls.Add(this.chkShowOnStart);
            this.grpOther.Controls.Add(this.chkShowEventsOnlyAlive);
            this.grpOther.Location = new System.Drawing.Point(11, 222);
            this.grpOther.Margin = new System.Windows.Forms.Padding(2);
            this.grpOther.Name = "grpOther";
            this.grpOther.Padding = new System.Windows.Forms.Padding(10);
            this.grpOther.Size = new System.Drawing.Size(685, 294);
            this.grpOther.TabIndex = 2;
            this.grpOther.TabStop = false;
            this.grpOther.Text = "grpOther";
            //
            // chkKeepInfoPansOverallSize
            //
            this.chkKeepInfoPansOverallSize.AutoSize = true;
            this.chkKeepInfoPansOverallSize.Location = new System.Drawing.Point(20, 254);
            this.chkKeepInfoPansOverallSize.Margin = new System.Windows.Forms.Padding(10, 0, 0, 5);
            this.chkKeepInfoPansOverallSize.Name = "chkKeepInfoPansOverallSize";
            this.chkKeepInfoPansOverallSize.Size = new System.Drawing.Size(600, 22);
            this.chkKeepInfoPansOverallSize.TabIndex = 15;
            this.chkKeepInfoPansOverallSize.Text = "chkKeepInfoPansOverallSize";
            //
            // lblChartWindowsShowMode
            //
            this.lblChartWindowsShowMode.AutoSize = true;
            this.lblChartWindowsShowMode.Location = new System.Drawing.Point(20, 223);
            this.lblChartWindowsShowMode.Margin = new System.Windows.Forms.Padding(10, 0, 0, 5);
            this.lblChartWindowsShowMode.Name = "lblChartWindowsShowMode";
            this.lblChartWindowsShowMode.Size = new System.Drawing.Size(300, 22);
            this.lblChartWindowsShowMode.TabIndex = 12;
            this.lblChartWindowsShowMode.Text = "lblChartWindowsShowMode";
            //
            // cmbChartWindowsShowMode
            //
            this.cmbChartWindowsShowMode.DropDownStyle = System.Windows.Forms.ComboBoxStyle.DropDownList;
            this.cmbChartWindowsShowMode.Location = new System.Drawing.Point(300, 220);
            this.cmbChartWindowsShowMode.Margin = new System.Windows.Forms.Padding(10, 0, 0, 5);
            this.cmbChartWindowsShowMode.Name = "cmbChartWindowsShowMode";
            this.cmbChartWindowsShowMode.Size = new System.Drawing.Size(220, 22);
            this.cmbChartWindowsShowMode.TabIndex = 12;
            this.cmbChartWindowsShowMode.Text = "cmbChartWindowsShowMode";
            //
            // chkDisplayFullFileName
            //
            this.chkDisplayFullFileName.AutoSize = true;
            this.chkDisplayFullFileName.Location = new System.Drawing.Point(20, 192);
            this.chkDisplayFullFileName.Margin = new System.Windows.Forms.Padding(10, 10, 10, 0);
            this.chkDisplayFullFileName.Name = "chkDisplayFullFileName";
            this.chkDisplayFullFileName.Size = new System.Drawing.Size(166, 21);
            this.chkDisplayFullFileName.TabIndex = 9;
            this.chkDisplayFullFileName.Text = "chkDisplayFullFileName";
            //
            // chkDialogClosingWarn
            //
            this.chkDialogClosingWarn.AutoSize = true;
            this.chkDialogClosingWarn.Location = new System.Drawing.Point(20, 161);
            this.chkDialogClosingWarn.Margin = new System.Windows.Forms.Padding(10, 10, 10, 0);
            this.chkDialogClosingWarn.Name = "chkDialogClosingWarn";
            this.chkDialogClosingWarn.Size = new System.Drawing.Size(166, 21);
            this.chkDialogClosingWarn.TabIndex = 9;
            this.chkDialogClosingWarn.Text = "chkDialogClosingWarn";
            //
            // chkShowEventsOnlyAlive
            //
            this.chkShowEventsOnlyAlive.AutoSize = true;
            this.chkShowEventsOnlyAlive.Location = new System.Drawing.Point(40, 99);
            this.chkShowEventsOnlyAlive.Margin = new System.Windows.Forms.Padding(10, 0, 0, 5);
            this.chkShowEventsOnlyAlive.Name = "chkShowEventsOnlyAlive";
            this.chkShowEventsOnlyAlive.Size = new System.Drawing.Size(349, 21);
            this.chkShowEventsOnlyAlive.TabIndex = 10;
            this.chkShowEventsOnlyAlive.Text = "chkShowEventsOnlyAlive";
            //
            // chkAutoCheckUpdates
            //
            this.chkAutoCheckUpdates.AutoSize = true;
            this.chkAutoCheckUpdates.Location = new System.Drawing.Point(20, 130);
            this.chkAutoCheckUpdates.Margin = new System.Windows.Forms.Padding(10, 10, 10, 0);
            this.chkAutoCheckUpdates.Name = "chkAutoCheckUpdates";
            this.chkAutoCheckUpdates.Size = new System.Drawing.Size(169, 21);
            this.chkAutoCheckUpdates.TabIndex = 9;
            this.chkAutoCheckUpdates.Text = "chkAutoCheckUpdates";
            //
            // chkLoadRecentFiles
            //
            this.chkLoadRecentFiles.AutoSize = true;
            this.chkLoadRecentFiles.Location = new System.Drawing.Point(20, 38);
            this.chkLoadRecentFiles.Margin = new System.Windows.Forms.Padding(10, 10, 10, 0);
            this.chkLoadRecentFiles.Name = "chkLoadRecentFiles";
            this.chkLoadRecentFiles.Size = new System.Drawing.Size(149, 21);
            this.chkLoadRecentFiles.TabIndex = 9;
            this.chkLoadRecentFiles.Text = "chkLoadRecentFiles";
            //
            // chkShowOnStart
            //
            this.chkShowOnStart.AutoSize = true;
            this.chkShowOnStart.Location = new System.Drawing.Point(20, 68);
            this.chkShowOnStart.Margin = new System.Windows.Forms.Padding(10, 10, 10, 0);
            this.chkShowOnStart.Name = "chkShowOnStart";
            this.chkShowOnStart.Size = new System.Drawing.Size(134, 21);
            this.chkShowOnStart.TabIndex = 0;
            this.chkShowOnStart.Text = "chkShowOnStart";
            this.chkShowOnStart.CheckedChanged += new System.EventHandler(this.chkOtherOption_CheckedChanged);
            //
            this.ResumeLayout(false);
            this.PerformLayout();
            this.grpInternet.ResumeLayout(false);
            this.grpInternet.PerformLayout();
            this.grpOther.ResumeLayout(false);
            this.grpOther.PerformLayout();
        }
    }
}
