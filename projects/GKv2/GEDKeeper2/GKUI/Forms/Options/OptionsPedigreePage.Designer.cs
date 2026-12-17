namespace GKUI.Forms.Options
{
    partial class OptionsPedigreePage
    {
        private System.Windows.Forms.CheckBox chkAssociations;
        private System.Windows.Forms.CheckBox chkAttributes;
        private System.Windows.Forms.CheckBox chkGenerations;
        private System.Windows.Forms.CheckBox chkNotes;
        private System.Windows.Forms.CheckBox chkPortraits;
        private System.Windows.Forms.CheckBox chkSortEvents;
        private System.Windows.Forms.CheckBox chkSourceCitations;
        private System.Windows.Forms.CheckBox chkSourcePages;
        private System.Windows.Forms.CheckBox chkSources;
        private System.Windows.Forms.ComboBox cmbAscendNumbering;
        private System.Windows.Forms.ComboBox cmbDescendNumbering;
        private System.Windows.Forms.GroupBox grpPedigree;
        private System.Windows.Forms.GroupBox grpPedigreeFormat;
        private System.Windows.Forms.Label lblAscendNumbering;
        private System.Windows.Forms.Label lblDescendNumbering;
        private System.Windows.Forms.RadioButton radCompact;
        private System.Windows.Forms.RadioButton radExcess;

        private void InitializeComponent()
        {
            this.grpPedigree = new System.Windows.Forms.GroupBox();
            this.chkAttributes = new System.Windows.Forms.CheckBox();
            this.chkNotes = new System.Windows.Forms.CheckBox();
            this.chkGenerations = new System.Windows.Forms.CheckBox();
            this.chkSources = new System.Windows.Forms.CheckBox();
            this.chkAssociations = new System.Windows.Forms.CheckBox();
            this.grpPedigreeFormat = new System.Windows.Forms.GroupBox();
            this.radExcess = new System.Windows.Forms.RadioButton();
            this.radCompact = new System.Windows.Forms.RadioButton();
            this.lblAscendNumbering = new System.Windows.Forms.Label();
            this.cmbAscendNumbering = new System.Windows.Forms.ComboBox();
            this.lblDescendNumbering = new System.Windows.Forms.Label();
            this.cmbDescendNumbering = new System.Windows.Forms.ComboBox();
            this.chkSourcePages = new System.Windows.Forms.CheckBox();
            this.chkPortraits = new System.Windows.Forms.CheckBox();
            this.chkSourceCitations = new System.Windows.Forms.CheckBox();
            this.chkSortEvents = new System.Windows.Forms.CheckBox();
            this.SuspendLayout();
            this.grpPedigree.SuspendLayout();
            this.grpPedigreeFormat.SuspendLayout();
            // pagePedigree
            //
            this.Controls.Add(this.grpPedigree);
            this.Location = new System.Drawing.Point(4, 26);
            this.Margin = new System.Windows.Forms.Padding(2);
            this.Name = "pagePedigree";
            this.Padding = new System.Windows.Forms.Padding(10);
            this.Size = new System.Drawing.Size(741, 762);
            this.TabIndex = 3;
            this.Text = "pagePedigree";
            //
            // grpPedigree
            //
            this.grpPedigree.Controls.Add(this.lblDescendNumbering);
            this.grpPedigree.Controls.Add(this.cmbDescendNumbering);
            this.grpPedigree.Controls.Add(this.lblAscendNumbering);
            this.grpPedigree.Controls.Add(this.cmbAscendNumbering);
            this.grpPedigree.Controls.Add(this.chkAttributes);
            this.grpPedigree.Controls.Add(this.chkNotes);
            this.grpPedigree.Controls.Add(this.chkGenerations);
            this.grpPedigree.Controls.Add(this.chkSources);
            this.grpPedigree.Controls.Add(this.chkSourcePages);
            this.grpPedigree.Controls.Add(this.chkSourceCitations);
            this.grpPedigree.Controls.Add(this.chkPortraits);
            this.grpPedigree.Controls.Add(this.chkAssociations);
            this.grpPedigree.Controls.Add(this.chkSortEvents);
            this.grpPedigree.Controls.Add(this.grpPedigreeFormat);
            this.grpPedigree.Location = new System.Drawing.Point(12, 12);
            this.grpPedigree.Margin = new System.Windows.Forms.Padding(2);
            this.grpPedigree.Name = "grpPedigree";
            this.grpPedigree.Padding = new System.Windows.Forms.Padding(10);
            this.grpPedigree.Size = new System.Drawing.Size(480, 456);
            this.grpPedigree.TabIndex = 0;
            this.grpPedigree.TabStop = false;
            this.grpPedigree.Text = "grpPedigree";
            //
            // chkAttributes
            //
            this.chkAttributes.AutoSize = true;
            this.chkAttributes.Location = new System.Drawing.Point(20, 28);
            this.chkAttributes.Margin = new System.Windows.Forms.Padding(10, 0, 0, 5);
            this.chkAttributes.Name = "chkAttributes";
            this.chkAttributes.Size = new System.Drawing.Size(349, 21);
            this.chkAttributes.TabIndex = 0;
            this.chkAttributes.Text = "chkAttributes";
            //
            // chkNotes
            //
            this.chkNotes.AutoSize = true;
            this.chkNotes.Location = new System.Drawing.Point(20, 52);
            this.chkNotes.Margin = new System.Windows.Forms.Padding(10, 0, 0, 5);
            this.chkNotes.Name = "chkNotes";
            this.chkNotes.Size = new System.Drawing.Size(349, 21);
            this.chkNotes.TabIndex = 1;
            this.chkNotes.Text = "chkNotes";
            //
            // chkGenerations
            //
            this.chkGenerations.AutoSize = true;
            this.chkGenerations.Location = new System.Drawing.Point(20, 148);
            this.chkGenerations.Margin = new System.Windows.Forms.Padding(10, 0, 0, 5);
            this.chkGenerations.Name = "chkGenerations";
            this.chkGenerations.Size = new System.Drawing.Size(349, 21);
            this.chkGenerations.TabIndex = 2;
            this.chkGenerations.Text = "chkGenerations";
            //
            // chkPortraits
            //
            this.chkPortraits.AutoSize = true;
            this.chkPortraits.Location = new System.Drawing.Point(20, 172);
            this.chkPortraits.Margin = new System.Windows.Forms.Padding(10, 0, 0, 5);
            this.chkPortraits.Name = "chkPortraits";
            this.chkPortraits.Size = new System.Drawing.Size(349, 21);
            this.chkPortraits.TabIndex = 2;
            this.chkPortraits.Text = "chkPortraits";
            //
            // chkAssociations
            //
            this.chkAssociations.AutoSize = true;
            this.chkAssociations.Location = new System.Drawing.Point(20, 196);
            this.chkAssociations.Margin = new System.Windows.Forms.Padding(10, 0, 0, 5);
            this.chkAssociations.Name = "chkAssociations";
            this.chkAssociations.Size = new System.Drawing.Size(349, 21);
            this.chkAssociations.TabIndex = 2;
            this.chkAssociations.Text = "chkAssociations";
            //
            // chkSortEvents
            //
            this.chkSortEvents.AutoSize = true;
            this.chkSortEvents.Location = new System.Drawing.Point(20, 220);
            this.chkSortEvents.Margin = new System.Windows.Forms.Padding(10, 0, 0, 5);
            this.chkSortEvents.Name = "chkSortEvents";
            this.chkSortEvents.Size = new System.Drawing.Size(349, 21);
            this.chkSortEvents.TabIndex = 2;
            this.chkSortEvents.Text = "chkSortEvents";
            //
            // chkSources
            //
            this.chkSources.AutoSize = true;
            this.chkSources.Location = new System.Drawing.Point(20, 76);
            this.chkSources.Margin = new System.Windows.Forms.Padding(10, 0, 0, 5);
            this.chkSources.Name = "chkSources";
            this.chkSources.Size = new System.Drawing.Size(349, 21);
            this.chkSources.TabIndex = 2;
            this.chkSources.Text = "chkSources";
            //
            // chkSourcePages
            //
            this.chkSourcePages.AutoSize = true;
            this.chkSourcePages.Location = new System.Drawing.Point(40, 100);
            this.chkSourcePages.Margin = new System.Windows.Forms.Padding(10, 0, 0, 5);
            this.chkSourcePages.Name = "chkSourcePages";
            this.chkSourcePages.Size = new System.Drawing.Size(349, 21);
            this.chkSourcePages.TabIndex = 2;
            this.chkSourcePages.Text = "chkSourcePages";
            //
            // chkSourceCitations
            //
            this.chkSourceCitations.AutoSize = true;
            this.chkSourceCitations.Location = new System.Drawing.Point(40, 124);
            this.chkSourceCitations.Margin = new System.Windows.Forms.Padding(10, 0, 0, 5);
            this.chkSourceCitations.Name = "chkSourceCitations";
            this.chkSourceCitations.Size = new System.Drawing.Size(349, 21);
            this.chkSourceCitations.TabIndex = 2;
            this.chkSourceCitations.Text = "chkSourceCitations";
            //
            // grpPedigreeFormat
            //
            this.grpPedigreeFormat.Controls.Add(this.radExcess);
            this.grpPedigreeFormat.Controls.Add(this.radCompact);
            this.grpPedigreeFormat.Location = new System.Drawing.Point(20, 252);
            this.grpPedigreeFormat.Margin = new System.Windows.Forms.Padding(2);
            this.grpPedigreeFormat.Name = "grpPedigreeFormat";
            this.grpPedigreeFormat.Padding = new System.Windows.Forms.Padding(10);
            this.grpPedigreeFormat.Size = new System.Drawing.Size(349, 101);
            this.grpPedigreeFormat.TabIndex = 3;
            this.grpPedigreeFormat.TabStop = false;
            this.grpPedigreeFormat.Text = "grpPedigreeFormat";
            //
            // radExcess
            //
            this.radExcess.AutoSize = true;
            this.radExcess.Location = new System.Drawing.Point(10, 28);
            this.radExcess.Margin = new System.Windows.Forms.Padding(0, 0, 0, 5);
            this.radExcess.Name = "radExcess";
            this.radExcess.Size = new System.Drawing.Size(146, 30);
            this.radExcess.TabIndex = 3;
            this.radExcess.Text = "radExcess";
            //
            // radCompact
            //
            this.radCompact.AutoSize = true;
            this.radCompact.Location = new System.Drawing.Point(10, 62);
            this.radCompact.Margin = new System.Windows.Forms.Padding(0);
            this.radCompact.Name = "radCompact";
            this.radCompact.Size = new System.Drawing.Size(146, 29);
            this.radCompact.TabIndex = 2;
            this.radCompact.Text = "radCompact";
            //
            // lblAscendNumbering
            //
            this.lblAscendNumbering.AutoSize = true;
            this.lblAscendNumbering.Location = new System.Drawing.Point(17, 385);
            this.lblAscendNumbering.Margin = new System.Windows.Forms.Padding(2, 0, 2, 0);
            this.lblAscendNumbering.Name = "lblAscendNumbering";
            this.lblAscendNumbering.Size = new System.Drawing.Size(164, 21);
            this.lblAscendNumbering.TabIndex = 5;
            this.lblAscendNumbering.Text = "lblAscendNumbering";
            //
            // cmbAscendNumbering
            //
            this.cmbAscendNumbering.DropDownStyle = System.Windows.Forms.ComboBoxStyle.DropDownList;
            this.cmbAscendNumbering.Location = new System.Drawing.Point(233, 382);
            this.cmbAscendNumbering.Margin = new System.Windows.Forms.Padding(2);
            this.cmbAscendNumbering.Name = "cmbAscendNumbering";
            this.cmbAscendNumbering.Size = new System.Drawing.Size(230, 25);
            this.cmbAscendNumbering.TabIndex = 6;
            //
            // lblDescendNumbering
            //
            this.lblDescendNumbering.AutoSize = true;
            this.lblDescendNumbering.Location = new System.Drawing.Point(17, 414);
            this.lblDescendNumbering.Margin = new System.Windows.Forms.Padding(2, 0, 2, 0);
            this.lblDescendNumbering.Name = "lblDescendNumbering";
            this.lblDescendNumbering.Size = new System.Drawing.Size(175, 21);
            this.lblDescendNumbering.TabIndex = 7;
            this.lblDescendNumbering.Text = "lblDescendNumbering";
            //
            // cmbDescendNumbering
            //
            this.cmbDescendNumbering.DropDownStyle = System.Windows.Forms.ComboBoxStyle.DropDownList;
            this.cmbDescendNumbering.Location = new System.Drawing.Point(233, 411);
            this.cmbDescendNumbering.Margin = new System.Windows.Forms.Padding(2);
            this.cmbDescendNumbering.Name = "cmbDescendNumbering";
            this.cmbDescendNumbering.Size = new System.Drawing.Size(230, 25);
            this.cmbDescendNumbering.TabIndex = 8;
            //
            this.ResumeLayout(false);
            this.grpPedigree.ResumeLayout(false);
            this.grpPedigreeFormat.ResumeLayout(false);
        }
    }
}
