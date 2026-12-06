namespace GKUI.Forms.Options
{
    partial class OptionsPluginsPage
    {
        private GKUI.Components.GKListView lvPlugins;

        private void InitializeComponent()
        {
            this.lvPlugins = new GKUI.Components.GKListView();
            this.SuspendLayout();
            // pagePlugins
            //
            this.BackColor = System.Drawing.SystemColors.Control;
            this.Controls.Add(this.lvPlugins);
            this.Location = new System.Drawing.Point(4, 26);
            this.Margin = new System.Windows.Forms.Padding(0);
            this.Name = "pagePlugins";
            this.Padding = new System.Windows.Forms.Padding(10);
            this.Size = new System.Drawing.Size(741, 762);
            this.TabIndex = 6;
            this.Text = "pagePlugins";
            //
            // lvPlugins
            //
            this.lvPlugins.Dock = System.Windows.Forms.DockStyle.Fill;
            this.lvPlugins.FullRowSelect = true;
            this.lvPlugins.HideSelection = false;
            this.lvPlugins.Location = new System.Drawing.Point(10, 10);
            this.lvPlugins.Margin = new System.Windows.Forms.Padding(2);
            this.lvPlugins.MultiSelect = false;
            this.lvPlugins.Name = "lvPlugins";
            this.lvPlugins.OwnerDraw = true;
            this.lvPlugins.SelectedIndex = -1;
            this.lvPlugins.Size = new System.Drawing.Size(721, 742);
            this.lvPlugins.TabIndex = 0;
            this.lvPlugins.UseCompatibleStateImageBehavior = false;
            this.lvPlugins.View = System.Windows.Forms.View.Details;
            //
            this.ResumeLayout(false);
        }
    }
}
