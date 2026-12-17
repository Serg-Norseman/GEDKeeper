namespace GKUI.Forms.Options
{
    partial class OptionsNavigationPage
    {
        private System.Windows.Forms.CheckBox chkSAFByAllNames;
        private System.Windows.Forms.CheckBox chkSourceFilterChecksEvents;
        private System.Windows.Forms.CheckBox chkConvenientSourcesFormat;
        private System.Windows.Forms.CheckBox chkUseBirthDatesInPSF;
        private System.Windows.Forms.CheckBox chkUseSurnamesInPSF;
        private System.Windows.Forms.ComboBox cmbMatchPatternMethod;
        private System.Windows.Forms.Label lblMatchPatternMethod;

        private void InitializeComponent()
        {
            this.chkSAFByAllNames = new System.Windows.Forms.CheckBox();
            this.chkSourceFilterChecksEvents = new System.Windows.Forms.CheckBox();
            this.chkConvenientSourcesFormat = new System.Windows.Forms.CheckBox();
            this.chkUseSurnamesInPSF = new System.Windows.Forms.CheckBox();
            this.chkUseBirthDatesInPSF = new System.Windows.Forms.CheckBox();
            this.lblMatchPatternMethod = new System.Windows.Forms.Label();
            this.cmbMatchPatternMethod = new System.Windows.Forms.ComboBox();
            this.SuspendLayout();
            // pageNavigation
            //
            this.Controls.Add(this.chkUseSurnamesInPSF);
            this.Controls.Add(this.chkUseBirthDatesInPSF);
            this.Controls.Add(this.lblMatchPatternMethod);
            this.Controls.Add(this.cmbMatchPatternMethod);
            this.Controls.Add(this.chkSAFByAllNames);
            this.Controls.Add(this.chkSourceFilterChecksEvents);
            this.Controls.Add(this.chkConvenientSourcesFormat);
            this.Location = new System.Drawing.Point(4, 26);
            this.Margin = new System.Windows.Forms.Padding(2);
            this.Name = "pageNavigation";
            this.Size = new System.Drawing.Size(713, 712);
            this.TabIndex = 1;
            this.Text = "pageNavigation";
            //
            // chkUseSurnamesInPSF
            //
            this.chkUseSurnamesInPSF.AutoSize = true;
            this.chkUseSurnamesInPSF.Location = new System.Drawing.Point(11, 8);
            this.chkUseSurnamesInPSF.Margin = new System.Windows.Forms.Padding(2);
            this.chkUseSurnamesInPSF.Name = "chkUseSurnamesInPSF";
            this.chkUseSurnamesInPSF.Size = new System.Drawing.Size(500, 21);
            this.chkUseSurnamesInPSF.TabIndex = 4;
            this.chkUseSurnamesInPSF.Text = "chkUseSurnamesInPSF";
            //
            // chkUseBirthDatesInPSF
            //
            this.chkUseBirthDatesInPSF.AutoSize = true;
            this.chkUseBirthDatesInPSF.Location = new System.Drawing.Point(11, 34);
            this.chkUseBirthDatesInPSF.Margin = new System.Windows.Forms.Padding(2);
            this.chkUseBirthDatesInPSF.Name = "chkUseBirthDatesInPSF";
            this.chkUseBirthDatesInPSF.Size = new System.Drawing.Size(500, 21);
            this.chkUseBirthDatesInPSF.TabIndex = 4;
            this.chkUseBirthDatesInPSF.Text = "chkUseBirthDatesInPSF";
            //
            // lblMatchPatternMethod
            //
            this.lblMatchPatternMethod.AutoSize = true;
            this.lblMatchPatternMethod.Location = new System.Drawing.Point(11, 68);
            this.lblMatchPatternMethod.Margin = new System.Windows.Forms.Padding(2, 0, 2, 0);
            this.lblMatchPatternMethod.Name = "lblMatchPatternMethod";
            this.lblMatchPatternMethod.Size = new System.Drawing.Size(175, 21);
            this.lblMatchPatternMethod.TabIndex = 7;
            this.lblMatchPatternMethod.Text = "lblMatchPatternMethod";
            //
            // cmbMatchPatternMethod
            //
            this.cmbMatchPatternMethod.DropDownStyle = System.Windows.Forms.ComboBoxStyle.DropDownList;
            this.cmbMatchPatternMethod.Location = new System.Drawing.Point(233, 66);
            this.cmbMatchPatternMethod.Margin = new System.Windows.Forms.Padding(2);
            this.cmbMatchPatternMethod.Name = "cmbMatchPatternMethod";
            this.cmbMatchPatternMethod.Size = new System.Drawing.Size(260, 25);
            this.cmbMatchPatternMethod.TabIndex = 8;
            //
            // chkSAFByAllNames
            //
            this.chkSAFByAllNames.AutoSize = true;
            this.chkSAFByAllNames.Location = new System.Drawing.Point(11, 102);
            this.chkSAFByAllNames.Margin = new System.Windows.Forms.Padding(10, 0, 0, 5);
            this.chkSAFByAllNames.Name = "chkSAFByAllNames";
            this.chkSAFByAllNames.Size = new System.Drawing.Size(600, 22);
            this.chkSAFByAllNames.TabIndex = 9;
            this.chkSAFByAllNames.Text = "chkSAFByAllNames";
            //
            // chkSourceFilterChecksEvents
            //
            this.chkSourceFilterChecksEvents.AutoSize = true;
            this.chkSourceFilterChecksEvents.Location = new System.Drawing.Point(11, 132);
            this.chkSourceFilterChecksEvents.Margin = new System.Windows.Forms.Padding(10, 0, 0, 5);
            this.chkSourceFilterChecksEvents.Name = "chkSourceFilterChecksEvents";
            this.chkSourceFilterChecksEvents.Size = new System.Drawing.Size(600, 22);
            this.chkSourceFilterChecksEvents.TabIndex = 10;
            this.chkSourceFilterChecksEvents.Text = "chkSourceFilterChecksEvents";
            //
            // chkConvenientSourcesFormat
            //
            this.chkConvenientSourcesFormat.AutoSize = true;
            this.chkConvenientSourcesFormat.Location = new System.Drawing.Point(11, 162);
            this.chkConvenientSourcesFormat.Margin = new System.Windows.Forms.Padding(10, 0, 0, 5);
            this.chkConvenientSourcesFormat.Name = "chkConvenientSourcesFormat";
            this.chkConvenientSourcesFormat.Size = new System.Drawing.Size(600, 22);
            this.chkConvenientSourcesFormat.TabIndex = 11;
            this.chkConvenientSourcesFormat.Text = "chkConvenientSourcesFormat";
            //
            this.ResumeLayout(false);
        }
    }
}
