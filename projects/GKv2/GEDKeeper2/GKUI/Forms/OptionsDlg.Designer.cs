namespace GKUI.Forms
{
    partial class OptionsDlg
    {
        private System.Windows.Forms.SplitContainer splNav;
        private GKUI.Components.GKAccordion accCategories;
        private GKUI.Components.WizardPages PageControl1;
        private GKUI.Forms.Options.OptionsCommonPage pageComOther;
        private GKUI.Forms.Options.OptionsBackupPage pageComBackup;
        private GKUI.Forms.Options.OptionsGEDCOMPage pageGEDCOM;
        private GKUI.Forms.Options.OptionsMediaPage pageMultimedia;
        private GKUI.Forms.Options.OptionsTreePersonsPage pageTreePersons;
        private GKUI.Forms.Options.OptionsTreeDesignPage pageTreeDesign;
        private GKUI.Forms.Options.OptionsAncCirclePage pageAncCircle;
        private GKUI.Forms.Options.OptionsViewCommonPage pageViewCommon;
        private GKUI.Forms.Options.OptionsNamesPage pageNames;
        private GKUI.Forms.Options.OptionsColumnsPage pageViewPersons;
        private GKUI.Forms.Options.OptionsNavigationPage pageNavigation;
        private GKUI.Forms.Options.OptionsGeoPage pageGeo;
        private GKUI.Forms.Options.OptionsPedigreePage pagePedigree;
        private GKUI.Forms.Options.OptionsFamilyBookPage pageFamilyBook;
        private GKUI.Forms.Options.OptionsTreesAlbumPage pageTreesAlbum;
        private GKUI.Forms.Options.OptionsSpecialsPage pageSpecials;
        private GKUI.Forms.Options.OptionsEventTypesPage pageEventTypes;
        private GKUI.Forms.Options.OptionsNamesTablePage pageNamesTable;
        private GKUI.Forms.Options.OptionsPluginsPage pagePlugins;
        private System.Windows.Forms.Button btnAccept;
        private System.Windows.Forms.Button btnCancel;
        private System.Windows.Forms.Button btnResetDefaults;

        private void InitializeComponent()
        {
            this.splNav = new System.Windows.Forms.SplitContainer();
            this.accCategories = new GKUI.Components.GKAccordion();
            this.PageControl1 = new GKUI.Components.WizardPages();
            this.pageComOther = new GKUI.Forms.Options.OptionsCommonPage();
            this.pageComBackup = new GKUI.Forms.Options.OptionsBackupPage();
            this.pageGEDCOM = new GKUI.Forms.Options.OptionsGEDCOMPage();
            this.pageMultimedia = new GKUI.Forms.Options.OptionsMediaPage();
            this.pageTreePersons = new GKUI.Forms.Options.OptionsTreePersonsPage();
            this.pageTreeDesign = new GKUI.Forms.Options.OptionsTreeDesignPage();
            this.pageAncCircle = new GKUI.Forms.Options.OptionsAncCirclePage();
            this.pageViewCommon = new GKUI.Forms.Options.OptionsViewCommonPage();
            this.pageNames = new GKUI.Forms.Options.OptionsNamesPage();
            this.pageViewPersons = new GKUI.Forms.Options.OptionsColumnsPage();
            this.pageNavigation = new GKUI.Forms.Options.OptionsNavigationPage();
            this.pageGeo = new GKUI.Forms.Options.OptionsGeoPage();
            this.pagePedigree = new GKUI.Forms.Options.OptionsPedigreePage();
            this.pageFamilyBook = new GKUI.Forms.Options.OptionsFamilyBookPage();
            this.pageTreesAlbum = new GKUI.Forms.Options.OptionsTreesAlbumPage();
            this.pageSpecials = new GKUI.Forms.Options.OptionsSpecialsPage();
            this.pageEventTypes = new GKUI.Forms.Options.OptionsEventTypesPage();
            this.pageNamesTable = new GKUI.Forms.Options.OptionsNamesTablePage();
            this.pagePlugins = new GKUI.Forms.Options.OptionsPluginsPage();
            this.btnAccept = new System.Windows.Forms.Button();
            this.btnCancel = new System.Windows.Forms.Button();
            this.btnResetDefaults = new System.Windows.Forms.Button();
            this.splNav.SuspendLayout();
            this.PageControl1.SuspendLayout();
            this.SuspendLayout();
            //
            // PageControl1
            //
            this.PageControl1.Controls.Add(this.pageComOther);
            this.PageControl1.Controls.Add(this.pageComBackup);
            this.PageControl1.Controls.Add(this.pageGEDCOM);
            this.PageControl1.Controls.Add(this.pageMultimedia);
            this.PageControl1.Controls.Add(this.pageTreePersons);
            this.PageControl1.Controls.Add(this.pageTreeDesign);
            this.PageControl1.Controls.Add(this.pageAncCircle);
            this.PageControl1.Controls.Add(this.pageViewCommon);
            this.PageControl1.Controls.Add(this.pageNames);
            this.PageControl1.Controls.Add(this.pageViewPersons);
            this.PageControl1.Controls.Add(this.pageNavigation);
            this.PageControl1.Controls.Add(this.pageGeo);
            this.PageControl1.Controls.Add(this.pagePedigree);
            this.PageControl1.Controls.Add(this.pageFamilyBook);
            this.PageControl1.Controls.Add(this.pageTreesAlbum);
            this.PageControl1.Controls.Add(this.pageSpecials);
            this.PageControl1.Controls.Add(this.pageEventTypes);
            this.PageControl1.Controls.Add(this.pageNamesTable);
            this.PageControl1.Controls.Add(this.pagePlugins);
            this.PageControl1.Dock = System.Windows.Forms.DockStyle.Fill;
            this.PageControl1.Location = new System.Drawing.Point(0, 0);
            this.PageControl1.Margin = new System.Windows.Forms.Padding(2);
            this.PageControl1.Name = "PageControl1";
            this.PageControl1.SelectedIndex = 0;
            this.PageControl1.Size = new System.Drawing.Size(700, 692);
            this.PageControl1.TabIndex = 0;
            //
            // splNav
            //
            this.splNav.Dock = System.Windows.Forms.DockStyle.Top;
            this.splNav.Location = new System.Drawing.Point(0, 0);
            this.splNav.Name = "splNav";
            this.splNav.Panel1.Controls.Add(this.accCategories);
            this.splNav.Panel2.Controls.Add(this.PageControl1);
            this.splNav.Size = new System.Drawing.Size(920, 688);
            this.splNav.SplitterDistance = 220;
            this.splNav.SplitterWidth = 6;
            this.splNav.TabIndex = 0;
            //
            // accCategories
            //
            this.accCategories.Dock = System.Windows.Forms.DockStyle.Fill;
            this.accCategories.FormattingEnabled = true;
            this.accCategories.ItemHeight = 30;
            this.accCategories.Location = new System.Drawing.Point(0, 0);
            this.accCategories.Margin = new System.Windows.Forms.Padding(2);
            this.accCategories.Name = "accCategories";
            this.accCategories.Size = new System.Drawing.Size(220, 692);
            this.accCategories.TabIndex = 0;
            //
            // btnAccept
            //
            this.btnAccept.ImageAlign = System.Drawing.ContentAlignment.MiddleLeft;
            this.btnAccept.Location = new System.Drawing.Point(658, 702);
            this.btnAccept.Margin = new System.Windows.Forms.Padding(2);
            this.btnAccept.Name = "btnAccept";
            this.btnAccept.Size = new System.Drawing.Size(114, 30);
            this.btnAccept.TabIndex = 1;
            this.btnAccept.Text = "btnAccept";
            this.btnAccept.TextAlign = System.Drawing.ContentAlignment.MiddleRight;
            this.btnAccept.Click += new System.EventHandler(this.AcceptClickHandler);
            //
            // btnCancel
            //
            this.btnCancel.DialogResult = System.Windows.Forms.DialogResult.Cancel;
            this.btnCancel.ImageAlign = System.Drawing.ContentAlignment.MiddleLeft;
            this.btnCancel.Location = new System.Drawing.Point(788, 702);
            this.btnCancel.Margin = new System.Windows.Forms.Padding(2);
            this.btnCancel.Name = "btnCancel";
            this.btnCancel.Size = new System.Drawing.Size(114, 30);
            this.btnCancel.TabIndex = 2;
            this.btnCancel.Text = "btnCancel";
            this.btnCancel.TextAlign = System.Drawing.ContentAlignment.MiddleRight;
            //
            // btnResetDefaults
            //
            this.btnResetDefaults.Location = new System.Drawing.Point(14, 702);
            this.btnResetDefaults.Margin = new System.Windows.Forms.Padding(10);
            this.btnResetDefaults.Name = "btnResetDefaults";
            this.btnResetDefaults.Size = new System.Drawing.Size(212, 30);
            this.btnResetDefaults.TabIndex = 1;
            this.btnResetDefaults.Text = "btnResetDefaults";
            this.btnResetDefaults.Click += new System.EventHandler(this.btnResetDefaults_Click);
            //
            // OptionsDlg
            //
            this.AcceptButton = this.btnAccept;
            this.AutoScaleDimensions = new System.Drawing.SizeF(120F, 120F);
            this.AutoScaleMode = System.Windows.Forms.AutoScaleMode.Dpi;
            this.CancelButton = this.btnCancel;
            this.ClientSize = new System.Drawing.Size(920, 746);
            this.Controls.Add(this.splNav);
            this.Controls.Add(this.btnResetDefaults);
            this.Controls.Add(this.btnAccept);
            this.Controls.Add(this.btnCancel);
            this.Font = new System.Drawing.Font("Tahoma", 8.25F, System.Drawing.FontStyle.Regular, System.Drawing.GraphicsUnit.Point, ((byte)(204)));
            this.FormBorderStyle = System.Windows.Forms.FormBorderStyle.FixedDialog;
            this.Margin = new System.Windows.Forms.Padding(2);
            this.MaximizeBox = false;
            this.MinimizeBox = false;
            this.Name = "OptionsDlg";
            this.ShowInTaskbar = false;
            this.StartPosition = System.Windows.Forms.FormStartPosition.CenterParent;
            this.Text = "OptionsDlg";
            this.splNav.ResumeLayout(false);
            this.PageControl1.ResumeLayout(false);
            this.ResumeLayout(false);
        }
    }
}
