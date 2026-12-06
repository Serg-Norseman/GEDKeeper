namespace GKUI.Forms.Options
{
    partial class OptionsEventTypesPage
    {
        private GKUI.Components.GKSheetList slEventTypes;

        private void InitializeComponent()
        {
            this.slEventTypes = new GKUI.Components.GKSheetList();
            this.SuspendLayout();
            // pageEventTypes
            //
            this.BackColor = System.Drawing.SystemColors.Control;
            this.Controls.Add(this.slEventTypes);
            this.Location = new System.Drawing.Point(4, 26);
            this.Margin = new System.Windows.Forms.Padding(0);
            this.Name = "pageEventTypes";
            this.Padding = new System.Windows.Forms.Padding(10);
            this.Size = new System.Drawing.Size(741, 762);
            this.TabIndex = 6;
            this.Text = "pageEventTypes";
            //
            // slEventTypes
            //
            this.slEventTypes.Dock = System.Windows.Forms.DockStyle.Fill;
            this.slEventTypes.Location = new System.Drawing.Point(10, 10);
            this.slEventTypes.Margin = new System.Windows.Forms.Padding(2);
            this.slEventTypes.Name = "slEventTypes";
            this.slEventTypes.Size = new System.Drawing.Size(721, 742);
            this.slEventTypes.TabIndex = 0;
            //
            this.ResumeLayout(false);
        }
    }
}
