namespace GKUI.Forms.Options
{
    partial class OptionsNamesTablePage
    {
        private System.Windows.Forms.Label lblSearch;
        private System.Windows.Forms.TextBox txtSearch;
        private GKUI.Components.GKSheetList slNames;

        private void InitializeComponent()
        {
            this.lblSearch = new System.Windows.Forms.Label();
            this.txtSearch = new System.Windows.Forms.TextBox();
            this.slNames = new GKUI.Components.GKSheetList();
            this.SuspendLayout();
            // pageNamesTable
            //
            this.BackColor = System.Drawing.SystemColors.Control;
            this.Controls.Add(this.slNames);
            this.Controls.Add(this.txtSearch);
            this.Controls.Add(this.lblSearch);
            this.Location = new System.Drawing.Point(4, 26);
            this.Margin = new System.Windows.Forms.Padding(0);
            this.Name = "pageNamesTable";
            this.Padding = new System.Windows.Forms.Padding(10);
            this.Size = new System.Drawing.Size(741, 762);
            this.TabIndex = 6;
            this.Text = "pageNamesTable";
            //
            // lblSearch
            //
            this.lblSearch.AutoSize = true;
            this.lblSearch.Location = new System.Drawing.Point(10, 13);
            this.lblSearch.Name = "lblSearch";
            this.lblSearch.Size = new System.Drawing.Size(58, 13);
            this.lblSearch.TabIndex = 0;
            this.lblSearch.Text = "Search";
            //
            // txtSearch
            //
            this.txtSearch.Anchor = System.Windows.Forms.AnchorStyles.Top | System.Windows.Forms.AnchorStyles.Left | System.Windows.Forms.AnchorStyles.Right;
            this.txtSearch.Location = new System.Drawing.Point(75, 10);
            this.txtSearch.Name = "txtSearch";
            this.txtSearch.Size = new System.Drawing.Size(656, 20);
            this.txtSearch.TabIndex = 1;
            this.txtSearch.TextChanged += new System.EventHandler(this.TxtSearch_TextChanged);
            //
            // slNames
            //
            this.slNames.Anchor = System.Windows.Forms.AnchorStyles.Top | System.Windows.Forms.AnchorStyles.Bottom | System.Windows.Forms.AnchorStyles.Left | System.Windows.Forms.AnchorStyles.Right;
            this.slNames.Location = new System.Drawing.Point(10, 36);
            this.slNames.Margin = new System.Windows.Forms.Padding(2);
            this.slNames.Name = "slNames";
            this.slNames.Size = new System.Drawing.Size(721, 716);
            this.slNames.TabIndex = 2;
            //
            this.ResumeLayout(false);
            this.PerformLayout();
        }
    }
}
