namespace GKUI.Forms.Options
{
    partial class OptionsColumnsPage
    {
        private System.Windows.Forms.Button btnColumnDown;
        private System.Windows.Forms.Button btnColumnUp;
        private GKUI.Components.GKListView lstPersonColumns;
        private System.Windows.Forms.Panel panel1;

        private void InitializeComponent()
        {
            this.panel1 = new System.Windows.Forms.Panel();
            this.lstPersonColumns = new GKUI.Components.GKListView();
            this.btnColumnUp = new System.Windows.Forms.Button();
            this.btnColumnDown = new System.Windows.Forms.Button();
            this.SuspendLayout();
            this.panel1.SuspendLayout();
            // pageViewPersons
            //
            this.Controls.Add(this.panel1);
            this.Controls.Add(this.btnColumnUp);
            this.Controls.Add(this.btnColumnDown);
            this.Location = new System.Drawing.Point(4, 26);
            this.Margin = new System.Windows.Forms.Padding(2);
            this.Name = "pageViewPersons";
            this.Size = new System.Drawing.Size(713, 712);
            this.TabIndex = 1;
            this.Text = "pageViewPersons";
            //
            // panel1
            //
            this.panel1.Controls.Add(this.lstPersonColumns);
            this.panel1.Dock = System.Windows.Forms.DockStyle.Left;
            this.panel1.Location = new System.Drawing.Point(0, 0);
            this.panel1.Margin = new System.Windows.Forms.Padding(2);
            this.panel1.Name = "panel1";
            this.panel1.Padding = new System.Windows.Forms.Padding(10);
            this.panel1.Size = new System.Drawing.Size(488, 712);
            this.panel1.TabIndex = 2;
            //
            // lstPersonColumns
            //
            this.lstPersonColumns.Dock = System.Windows.Forms.DockStyle.Fill;
            this.lstPersonColumns.FullRowSelect = true;
            this.lstPersonColumns.HideSelection = false;
            this.lstPersonColumns.Location = new System.Drawing.Point(10, 10);
            this.lstPersonColumns.Margin = new System.Windows.Forms.Padding(2);
            this.lstPersonColumns.Name = "lstPersonColumns";
            this.lstPersonColumns.OwnerDraw = true;
            this.lstPersonColumns.SelectedIndex = -1;
            this.lstPersonColumns.Size = new System.Drawing.Size(468, 692);
            this.lstPersonColumns.TabIndex = 1;
            this.lstPersonColumns.UseCompatibleStateImageBehavior = false;
            this.lstPersonColumns.View = System.Windows.Forms.View.Details;
            //
            // btnColumnUp
            //
            this.btnColumnUp.Location = new System.Drawing.Point(498, 10);
            this.btnColumnUp.Margin = new System.Windows.Forms.Padding(10, 10, 10, 0);
            this.btnColumnUp.Name = "btnColumnUp";
            this.btnColumnUp.Size = new System.Drawing.Size(39, 34);
            this.btnColumnUp.TabIndex = 0;
            this.btnColumnUp.Click += new System.EventHandler(this.btnColumnUp_Click);
            //
            // btnColumnDown
            //
            this.btnColumnDown.Location = new System.Drawing.Point(498, 54);
            this.btnColumnDown.Margin = new System.Windows.Forms.Padding(10);
            this.btnColumnDown.Name = "btnColumnDown";
            this.btnColumnDown.Size = new System.Drawing.Size(39, 34);
            this.btnColumnDown.TabIndex = 1;
            this.btnColumnDown.Click += new System.EventHandler(this.btnColumnDown_Click);
            //
            this.ResumeLayout(false);
            this.panel1.ResumeLayout(false);
        }
    }
}
