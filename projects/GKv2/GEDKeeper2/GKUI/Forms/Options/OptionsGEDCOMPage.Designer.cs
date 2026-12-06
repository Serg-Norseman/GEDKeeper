namespace GKUI.Forms.Options
{
    partial class OptionsGEDCOMPage
    {
        private System.Windows.Forms.CheckBox chkCharsetDetection;
        private System.Windows.Forms.CheckBox chkDisableNonStdFeatures;
        private System.Windows.Forms.CheckBox chkEnableStdValidation;
        private System.Windows.Forms.CheckBox chkKeepRichNames;
        private System.Windows.Forms.CheckBox chkUseExtendedNotes;
        private System.Windows.Forms.CheckBox chkFilesOverwriteWarn;

        private void InitializeComponent()
        {
            this.chkCharsetDetection = new System.Windows.Forms.CheckBox();
            this.chkUseExtendedNotes = new System.Windows.Forms.CheckBox();
            this.chkKeepRichNames = new System.Windows.Forms.CheckBox();
            this.chkDisableNonStdFeatures = new System.Windows.Forms.CheckBox();
            this.chkEnableStdValidation = new System.Windows.Forms.CheckBox();
            this.chkFilesOverwriteWarn = new System.Windows.Forms.CheckBox();
            this.SuspendLayout();
            // pageGEDCOM
            //
            this.Controls.Add(this.chkEnableStdValidation);
            this.Controls.Add(this.chkDisableNonStdFeatures);
            this.Controls.Add(this.chkUseExtendedNotes);
            this.Controls.Add(this.chkKeepRichNames);
            this.Controls.Add(this.chkCharsetDetection);
            this.Controls.Add(this.chkFilesOverwriteWarn);
            this.Location = new System.Drawing.Point(4, 26);
            this.Margin = new System.Windows.Forms.Padding(2);
            this.Name = "pageGEDCOM";
            this.Padding = new System.Windows.Forms.Padding(10);
            this.Size = new System.Drawing.Size(741, 762);
            this.TabIndex = 0;
            this.Text = "GEDCOM";
            //
            // chkCharsetDetection
            //
            this.chkCharsetDetection.AutoSize = true;
            this.chkCharsetDetection.Location = new System.Drawing.Point(20, 20);
            this.chkCharsetDetection.Margin = new System.Windows.Forms.Padding(10, 10, 10, 0);
            this.chkCharsetDetection.Name = "chkCharsetDetection";
            this.chkCharsetDetection.Size = new System.Drawing.Size(158, 21);
            this.chkCharsetDetection.TabIndex = 9;
            this.chkCharsetDetection.Text = "chkCharsetDetection";
            //
            // chkEnableStdValidation
            //
            this.chkEnableStdValidation.AutoSize = true;
            this.chkEnableStdValidation.Location = new System.Drawing.Point(20, 82);
            this.chkEnableStdValidation.Margin = new System.Windows.Forms.Padding(10, 0, 0, 5);
            this.chkEnableStdValidation.Name = "chkEnableStdValidation";
            this.chkEnableStdValidation.Size = new System.Drawing.Size(600, 22);
            this.chkEnableStdValidation.TabIndex = 18;
            this.chkEnableStdValidation.Text = "chkEnableStdValidation";
            //
            // chkDisableNonStdFeatures
            //
            this.chkDisableNonStdFeatures.AutoSize = true;
            this.chkDisableNonStdFeatures.Location = new System.Drawing.Point(20, 51);
            this.chkDisableNonStdFeatures.Margin = new System.Windows.Forms.Padding(10, 0, 0, 5);
            this.chkDisableNonStdFeatures.Name = "chkDisableNonStdFeatures";
            this.chkDisableNonStdFeatures.Size = new System.Drawing.Size(600, 22);
            this.chkDisableNonStdFeatures.TabIndex = 1;
            this.chkDisableNonStdFeatures.Text = "chkDisableNonStdFeatures";
            //
            // chkUseExtendedNotes
            //
            this.chkUseExtendedNotes.AutoSize = true;
            this.chkUseExtendedNotes.Location = new System.Drawing.Point(20, 113);
            this.chkUseExtendedNotes.Margin = new System.Windows.Forms.Padding(10, 0, 0, 5);
            this.chkUseExtendedNotes.Name = "chkUseExtendedNotes";
            this.chkUseExtendedNotes.Size = new System.Drawing.Size(600, 22);
            this.chkUseExtendedNotes.TabIndex = 12;
            this.chkUseExtendedNotes.Text = "chkUseExtendedNotes";
            //
            // chkKeepRichNames
            //
            this.chkKeepRichNames.AutoSize = true;
            this.chkKeepRichNames.Location = new System.Drawing.Point(20, 144);
            this.chkKeepRichNames.Margin = new System.Windows.Forms.Padding(10, 0, 0, 5);
            this.chkKeepRichNames.Name = "chkKeepRichNames";
            this.chkKeepRichNames.Size = new System.Drawing.Size(600, 22);
            this.chkKeepRichNames.TabIndex = 12;
            this.chkKeepRichNames.Text = "chkKeepRichNames";
            //
            // chkFilesOverwriteWarn
            //
            this.chkFilesOverwriteWarn.AutoSize = true;
            this.chkFilesOverwriteWarn.Location = new System.Drawing.Point(20, 175);
            this.chkFilesOverwriteWarn.Margin = new System.Windows.Forms.Padding(10, 0, 0, 5);
            this.chkFilesOverwriteWarn.Name = "chkFilesOverwriteWarn";
            this.chkFilesOverwriteWarn.Size = new System.Drawing.Size(600, 22);
            this.chkFilesOverwriteWarn.TabIndex = 16;
            this.chkFilesOverwriteWarn.Text = "chkFilesOverwriteWarn";
            //
            this.ResumeLayout(false);
            this.PerformLayout();
        }
    }
}
