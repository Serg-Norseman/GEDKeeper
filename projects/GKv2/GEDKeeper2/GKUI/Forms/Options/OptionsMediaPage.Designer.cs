namespace GKUI.Forms.Options
{
    partial class OptionsMediaPage
    {
        private System.Windows.Forms.CheckBox chkAllowDeleteMediaFileFromRefs;
        private System.Windows.Forms.CheckBox chkAllowDeleteMediaFileFromStgArc;
        private System.Windows.Forms.CheckBox chkAllowMediaDirectRefs;
        private System.Windows.Forms.CheckBox chkAllowMediaStoreRelativeReferences;
        private System.Windows.Forms.CheckBox chkDeleteMediaFileWithoutConfirm;
        private System.Windows.Forms.CheckBox chkEmbeddedMediaPlayer;
        private System.Windows.Forms.CheckBox chkHighlightInaccessibleFiles;
        private System.Windows.Forms.CheckBox chkRemovableMediaWarning;
        private System.Windows.Forms.ComboBox cmbMediaStoreDefault;
        private System.Windows.Forms.Label lblMediaStoreDefault;
        private System.Windows.Forms.Label lblSlideshowInterval;
        private System.Windows.Forms.NumericUpDown numSlideshowInterval;

        private void InitializeComponent()
        {
            this.cmbMediaStoreDefault = new System.Windows.Forms.ComboBox();
            this.lblSlideshowInterval = new System.Windows.Forms.Label();
            this.numSlideshowInterval = new System.Windows.Forms.NumericUpDown();
            this.chkDeleteMediaFileWithoutConfirm = new System.Windows.Forms.CheckBox();
            this.chkAllowDeleteMediaFileFromRefs = new System.Windows.Forms.CheckBox();
            this.chkAllowDeleteMediaFileFromStgArc = new System.Windows.Forms.CheckBox();
            this.lblMediaStoreDefault = new System.Windows.Forms.Label();
            this.chkAllowMediaStoreRelativeReferences = new System.Windows.Forms.CheckBox();
            this.chkAllowMediaDirectRefs = new System.Windows.Forms.CheckBox();
            this.chkEmbeddedMediaPlayer = new System.Windows.Forms.CheckBox();
            this.chkRemovableMediaWarning = new System.Windows.Forms.CheckBox();
            this.chkHighlightInaccessibleFiles = new System.Windows.Forms.CheckBox();
            this.SuspendLayout();
            // pageMultimedia
            //
            this.BackColor = System.Drawing.SystemColors.Control;
            this.Controls.Add(this.cmbMediaStoreDefault);
            this.Controls.Add(this.chkDeleteMediaFileWithoutConfirm);
            this.Controls.Add(this.chkAllowDeleteMediaFileFromRefs);
            this.Controls.Add(this.chkAllowDeleteMediaFileFromStgArc);
            this.Controls.Add(this.lblMediaStoreDefault);
            this.Controls.Add(this.chkAllowMediaStoreRelativeReferences);
            this.Controls.Add(this.chkAllowMediaDirectRefs);
            this.Controls.Add(this.chkEmbeddedMediaPlayer);
            this.Controls.Add(this.chkRemovableMediaWarning);
            this.Controls.Add(this.lblSlideshowInterval);
            this.Controls.Add(this.numSlideshowInterval);
            this.Controls.Add(this.chkHighlightInaccessibleFiles);
            this.Location = new System.Drawing.Point(4, 26);
            this.Margin = new System.Windows.Forms.Padding(2);
            this.Name = "pageMultimedia";
            this.Padding = new System.Windows.Forms.Padding(10);
            this.Size = new System.Drawing.Size(741, 762);
            this.TabIndex = 6;
            this.Text = "pageMultimedia";
            //
            // cmbMediaStoreDefault
            //
            this.cmbMediaStoreDefault.DropDownStyle = System.Windows.Forms.ComboBoxStyle.DropDownList;
            this.cmbMediaStoreDefault.FormattingEnabled = true;
            this.cmbMediaStoreDefault.Location = new System.Drawing.Point(382, 181);
            this.cmbMediaStoreDefault.Margin = new System.Windows.Forms.Padding(2);
            this.cmbMediaStoreDefault.Name = "cmbMediaStoreDefault";
            this.cmbMediaStoreDefault.Size = new System.Drawing.Size(268, 25);
            this.cmbMediaStoreDefault.TabIndex = 12;
            //
            // chkDeleteMediaFileWithoutConfirm
            //
            this.chkDeleteMediaFileWithoutConfirm.AutoSize = true;
            this.chkDeleteMediaFileWithoutConfirm.Location = new System.Drawing.Point(20, 308);
            this.chkDeleteMediaFileWithoutConfirm.Margin = new System.Windows.Forms.Padding(10);
            this.chkDeleteMediaFileWithoutConfirm.Name = "chkDeleteMediaFileWithoutConfirm";
            this.chkDeleteMediaFileWithoutConfirm.Size = new System.Drawing.Size(240, 21);
            this.chkDeleteMediaFileWithoutConfirm.TabIndex = 11;
            this.chkDeleteMediaFileWithoutConfirm.Text = "chkDeleteMediaFileWithoutConfirm";
            //
            // chkAllowDeleteMediaFileFromRefs
            //
            this.chkAllowDeleteMediaFileFromRefs.AutoSize = true;
            this.chkAllowDeleteMediaFileFromRefs.Location = new System.Drawing.Point(20, 266);
            this.chkAllowDeleteMediaFileFromRefs.Margin = new System.Windows.Forms.Padding(10);
            this.chkAllowDeleteMediaFileFromRefs.Name = "chkAllowDeleteMediaFileFromRefs";
            this.chkAllowDeleteMediaFileFromRefs.Size = new System.Drawing.Size(230, 21);
            this.chkAllowDeleteMediaFileFromRefs.TabIndex = 11;
            this.chkAllowDeleteMediaFileFromRefs.Text = "chkAllowDeleteMediaFileFromRefs";
            //
            // chkAllowDeleteMediaFileFromStgArc
            //
            this.chkAllowDeleteMediaFileFromStgArc.AutoSize = true;
            this.chkAllowDeleteMediaFileFromStgArc.Location = new System.Drawing.Point(20, 225);
            this.chkAllowDeleteMediaFileFromStgArc.Margin = new System.Windows.Forms.Padding(10);
            this.chkAllowDeleteMediaFileFromStgArc.Name = "chkAllowDeleteMediaFileFromStgArc";
            this.chkAllowDeleteMediaFileFromStgArc.Size = new System.Drawing.Size(245, 21);
            this.chkAllowDeleteMediaFileFromStgArc.TabIndex = 11;
            this.chkAllowDeleteMediaFileFromStgArc.Text = "chkAllowDeleteMediaFileFromStgArc";
            //
            // lblMediaStoreDefault
            //
            this.lblMediaStoreDefault.AutoSize = true;
            this.lblMediaStoreDefault.Location = new System.Drawing.Point(20, 184);
            this.lblMediaStoreDefault.Margin = new System.Windows.Forms.Padding(10);
            this.lblMediaStoreDefault.Name = "lblMediaStoreDefault";
            this.lblMediaStoreDefault.Size = new System.Drawing.Size(130, 17);
            this.lblMediaStoreDefault.TabIndex = 11;
            this.lblMediaStoreDefault.Text = "lblMediaStoreDefault";
            //
            // chkAllowMediaStoreRelativeReferences
            //
            this.chkAllowMediaStoreRelativeReferences.AutoSize = true;
            this.chkAllowMediaStoreRelativeReferences.Location = new System.Drawing.Point(20, 142);
            this.chkAllowMediaStoreRelativeReferences.Margin = new System.Windows.Forms.Padding(10);
            this.chkAllowMediaStoreRelativeReferences.Name = "chkAllowMediaStoreRelativeReferences";
            this.chkAllowMediaStoreRelativeReferences.Size = new System.Drawing.Size(263, 21);
            this.chkAllowMediaStoreRelativeReferences.TabIndex = 11;
            this.chkAllowMediaStoreRelativeReferences.Text = "chkAllowMediaStoreRelativeReferences";
            //
            // chkAllowMediaDirectRefs
            //
            this.chkAllowMediaDirectRefs.AutoSize = true;
            this.chkAllowMediaDirectRefs.Location = new System.Drawing.Point(20, 102);
            this.chkAllowMediaDirectRefs.Margin = new System.Windows.Forms.Padding(10);
            this.chkAllowMediaDirectRefs.Name = "chkAllowMediaDirectRefs";
            this.chkAllowMediaDirectRefs.Size = new System.Drawing.Size(178, 21);
            this.chkAllowMediaDirectRefs.TabIndex = 11;
            this.chkAllowMediaDirectRefs.Text = "chkAllowMediaDirectRefs";
            //
            // chkEmbeddedMediaPlayer
            //
            this.chkEmbeddedMediaPlayer.AutoSize = true;
            this.chkEmbeddedMediaPlayer.Location = new System.Drawing.Point(20, 61);
            this.chkEmbeddedMediaPlayer.Margin = new System.Windows.Forms.Padding(10);
            this.chkEmbeddedMediaPlayer.Name = "chkEmbeddedMediaPlayer";
            this.chkEmbeddedMediaPlayer.Size = new System.Drawing.Size(189, 21);
            this.chkEmbeddedMediaPlayer.TabIndex = 11;
            this.chkEmbeddedMediaPlayer.Text = "chkEmbeddedMediaPlayer";
            //
            // chkRemovableMediaWarning
            //
            this.chkRemovableMediaWarning.AutoSize = true;
            this.chkRemovableMediaWarning.Location = new System.Drawing.Point(20, 20);
            this.chkRemovableMediaWarning.Margin = new System.Windows.Forms.Padding(10);
            this.chkRemovableMediaWarning.Name = "chkRemovableMediaWarning";
            this.chkRemovableMediaWarning.Size = new System.Drawing.Size(206, 21);
            this.chkRemovableMediaWarning.TabIndex = 10;
            this.chkRemovableMediaWarning.Text = "chkRemovableMediaWarning";
            //
            // chkHighlightInaccessibleFiles
            //
            this.chkHighlightInaccessibleFiles.AutoSize = true;
            this.chkHighlightInaccessibleFiles.Location = new System.Drawing.Point(20, 350);
            this.chkHighlightInaccessibleFiles.Margin = new System.Windows.Forms.Padding(10);
            this.chkHighlightInaccessibleFiles.Name = "chkHighlightInaccessibleFiles";
            this.chkHighlightInaccessibleFiles.Size = new System.Drawing.Size(206, 21);
            this.chkHighlightInaccessibleFiles.TabIndex = 11;
            this.chkHighlightInaccessibleFiles.Text = "chkHighlightInaccessibleFiles";
            //
            // lblSlideshowInterval
            //
            this.lblSlideshowInterval.AutoSize = true;
            this.lblSlideshowInterval.Location = new System.Drawing.Point(20, 392);
            this.lblSlideshowInterval.Margin = new System.Windows.Forms.Padding(10);
            this.lblSlideshowInterval.Name = "lblSlideshowInterval";
            this.lblSlideshowInterval.Size = new System.Drawing.Size(200, 17);
            this.lblSlideshowInterval.TabIndex = 11;
            this.lblSlideshowInterval.Text = "lblSlideshowInterval";
            //
            // numSlideshowInterval
            //
            this.numSlideshowInterval.Location = new System.Drawing.Point(382, 390);
            this.numSlideshowInterval.Margin = new System.Windows.Forms.Padding(2);
            this.numSlideshowInterval.Maximum = new decimal(new int[] { 3600, 0, 0, 0 });
            this.numSlideshowInterval.Minimum = new decimal(new int[] { 1, 0, 0, 0 });
            this.numSlideshowInterval.Name = "numSlideshowInterval";
            this.numSlideshowInterval.Size = new System.Drawing.Size(60, 25);
            this.numSlideshowInterval.TabIndex = 13;
            this.numSlideshowInterval.Value = new decimal(new int[] { 1, 0, 0, 0 });
            //
            this.ResumeLayout(false);
            this.PerformLayout();
        }
    }
}
