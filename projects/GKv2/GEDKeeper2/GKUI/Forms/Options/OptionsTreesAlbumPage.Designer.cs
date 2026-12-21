namespace GKUI.Forms.Options
{
    partial class OptionsTreesAlbumPage
    {
        private System.Windows.Forms.CheckBox chkPackFragments;
        private System.Windows.Forms.Label lblGensMin;
        private System.Windows.Forms.NumericUpDown numGensMin;
        private System.Windows.Forms.Label lblBorders;
        private System.Windows.Forms.ComboBox cmbBorders;

        private void InitializeComponent()
        {
            this.chkPackFragments = new System.Windows.Forms.CheckBox();
            this.lblGensMin = new System.Windows.Forms.Label();
            this.numGensMin = new System.Windows.Forms.NumericUpDown();
            this.lblBorders = new System.Windows.Forms.Label();
            this.cmbBorders = new System.Windows.Forms.ComboBox();
            this.SuspendLayout();
            //
            // chkPackFragments
            //
            this.chkPackFragments.AutoSize = true;
            this.chkPackFragments.Location = new System.Drawing.Point(20, 28);
            this.chkPackFragments.Margin = new System.Windows.Forms.Padding(10, 0, 0, 5);
            this.chkPackFragments.Name = "chkPackFragments";
            this.chkPackFragments.Size = new System.Drawing.Size(349, 21);
            this.chkPackFragments.TabIndex = 0;
            this.chkPackFragments.Text = "chkPackFragments";
            //
            // lblGensMin
            //
            this.lblGensMin.AutoSize = true;
            this.lblGensMin.Location = new System.Drawing.Point(20, 60);
            this.lblGensMin.Margin = new System.Windows.Forms.Padding(2, 0, 2, 0);
            this.lblGensMin.Name = "lblGensMin";
            this.lblGensMin.Size = new System.Drawing.Size(80, 21);
            this.lblGensMin.TabIndex = 1;
            this.lblGensMin.Text = "lblGensMin";
            //
            // numGensMin
            //
            this.numGensMin.Location = new System.Drawing.Point(400, 57);
            this.numGensMin.Margin = new System.Windows.Forms.Padding(2);
            this.numGensMin.Maximum = new decimal(new int[] { 20, 0, 0, 0 });
            this.numGensMin.Minimum = new decimal(new int[] { 1, 0, 0, 0 });
            this.numGensMin.Name = "numGensMin";
            this.numGensMin.Size = new System.Drawing.Size(60, 25);
            this.numGensMin.TabIndex = 2;
            this.numGensMin.Value = new decimal(new int[] { 2, 0, 0, 0 });
            //
            // lblBorders
            //
            this.lblBorders.AutoSize = true;
            this.lblBorders.Location = new System.Drawing.Point(20, 92);
            this.lblBorders.Margin = new System.Windows.Forms.Padding(2, 0, 2, 0);
            this.lblBorders.Name = "lblBorders";
            this.lblBorders.Size = new System.Drawing.Size(80, 21);
            this.lblBorders.TabIndex = 3;
            this.lblBorders.Text = "lblBorders";
            //
            // cmbBorders
            //
            this.cmbBorders.DropDownStyle = System.Windows.Forms.ComboBoxStyle.DropDownList;
            this.cmbBorders.Location = new System.Drawing.Point(400, 89);
            this.cmbBorders.Margin = new System.Windows.Forms.Padding(2);
            this.cmbBorders.Name = "cmbBorders";
            this.cmbBorders.Size = new System.Drawing.Size(230, 25);
            this.cmbBorders.TabIndex = 4;
            //
            // pageTreesAlbum
            //
            this.Controls.Add(this.chkPackFragments);
            this.Controls.Add(this.lblGensMin);
            this.Controls.Add(this.numGensMin);
            this.Controls.Add(this.lblBorders);
            this.Controls.Add(this.cmbBorders);
            this.Location = new System.Drawing.Point(4, 26);
            this.Margin = new System.Windows.Forms.Padding(2);
            this.Name = "pageTreesAlbum";
            this.Padding = new System.Windows.Forms.Padding(10);
            this.Size = new System.Drawing.Size(741, 762);
            this.TabIndex = 4;
            this.Text = "pageTreesAlbum";
            this.ResumeLayout(false);
        }
    }
}
