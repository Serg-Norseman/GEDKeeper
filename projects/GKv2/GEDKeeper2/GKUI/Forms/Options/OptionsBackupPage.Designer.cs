namespace GKUI.Forms.Options
{
    partial class OptionsBackupPage
    {
        private System.Windows.Forms.Button btnExtBackupFolderChoose;
        private System.Windows.Forms.CheckBox chkAutosave;
        private System.Windows.Forms.CheckBox chkExtBackupEnabled;
        private System.Windows.Forms.GroupBox groupBox1;
        private System.Windows.Forms.GroupBox grpFileBackup;
        private System.Windows.Forms.Label lblBackupRevisionsMaxCount;
        private System.Windows.Forms.Label lblExtBackupFolder;
        private System.Windows.Forms.Label lblMinutes;
        private System.Windows.Forms.NumericUpDown numASMin;
        private System.Windows.Forms.NumericUpDown numBackupRevisionsMaxCount;
        private System.Windows.Forms.RadioButton radFBEachRevision;
        private System.Windows.Forms.RadioButton radFBNone;
        private System.Windows.Forms.RadioButton radFBOnlyPrev;
        private System.Windows.Forms.TextBox txtExtBackupFolder;

        private void InitializeComponent()
        {
            this.groupBox1 = new System.Windows.Forms.GroupBox();
            this.lblBackupRevisionsMaxCount = new System.Windows.Forms.Label();
            this.lblMinutes = new System.Windows.Forms.Label();
            this.numBackupRevisionsMaxCount = new System.Windows.Forms.NumericUpDown();
            this.numASMin = new System.Windows.Forms.NumericUpDown();
            this.chkAutosave = new System.Windows.Forms.CheckBox();
            this.grpFileBackup = new System.Windows.Forms.GroupBox();
            this.radFBEachRevision = new System.Windows.Forms.RadioButton();
            this.radFBOnlyPrev = new System.Windows.Forms.RadioButton();
            this.radFBNone = new System.Windows.Forms.RadioButton();
            this.chkExtBackupEnabled = new System.Windows.Forms.CheckBox();
            this.lblExtBackupFolder = new System.Windows.Forms.Label();
            this.txtExtBackupFolder = new System.Windows.Forms.TextBox();
            this.btnExtBackupFolderChoose = new System.Windows.Forms.Button();
            this.groupBox1.SuspendLayout();
            ((System.ComponentModel.ISupportInitialize)(this.numBackupRevisionsMaxCount)).BeginInit();
            ((System.ComponentModel.ISupportInitialize)(this.numASMin)).BeginInit();
            this.grpFileBackup.SuspendLayout();
            this.SuspendLayout();
            // pageComBackup
            //
            this.Controls.Add(this.groupBox1);
            this.Location = new System.Drawing.Point(4, 26);
            this.Margin = new System.Windows.Forms.Padding(2);
            this.Name = "pageComBackup";
            this.Padding = new System.Windows.Forms.Padding(10);
            this.Size = new System.Drawing.Size(741, 762);
            this.TabIndex = 0;
            this.Text = "pageComBackup";
            //
            // groupBox1
            //
            this.groupBox1.Controls.Add(this.lblBackupRevisionsMaxCount);
            this.groupBox1.Controls.Add(this.lblMinutes);
            this.groupBox1.Controls.Add(this.numBackupRevisionsMaxCount);
            this.groupBox1.Controls.Add(this.numASMin);
            this.groupBox1.Controls.Add(this.chkAutosave);
            this.groupBox1.Controls.Add(this.grpFileBackup);
            this.groupBox1.Controls.Add(this.btnExtBackupFolderChoose);
            this.groupBox1.Controls.Add(this.txtExtBackupFolder);
            this.groupBox1.Controls.Add(this.lblExtBackupFolder);
            this.groupBox1.Controls.Add(this.chkExtBackupEnabled);
            this.groupBox1.Location = new System.Drawing.Point(10, 10);
            this.groupBox1.Margin = new System.Windows.Forms.Padding(10);
            this.groupBox1.Name = "groupBox1";
            this.groupBox1.Padding = new System.Windows.Forms.Padding(2);
            this.groupBox1.Size = new System.Drawing.Size(490, 360);
            this.groupBox1.TabIndex = 6;
            this.groupBox1.TabStop = false;
            //
            // chkExtBackupEnabled
            //
            this.chkExtBackupEnabled.AutoSize = true;
            this.chkExtBackupEnabled.Location = new System.Drawing.Point(12, 252);
            this.chkExtBackupEnabled.Name = "chkExtBackupEnabled";
            this.chkExtBackupEnabled.Size = new System.Drawing.Size(259, 30);
            this.chkExtBackupEnabled.TabIndex = 3;
            this.chkExtBackupEnabled.Text = "chkExtBackupEnabled";
            this.chkExtBackupEnabled.CheckedChanged += new System.EventHandler(this.chkExtBackupEnabled_CheckedChanged);
            //
            // lblExtBackupFolder
            //
            this.lblExtBackupFolder.AutoSize = true;
            this.lblExtBackupFolder.Location = new System.Drawing.Point(12, 285);
            this.lblExtBackupFolder.Name = "lblExtBackupFolder";
            this.lblExtBackupFolder.Size = new System.Drawing.Size(57, 17);
            this.lblExtBackupFolder.TabIndex = 7;
            this.lblExtBackupFolder.Text = "lblExtBackupFolder";
            //
            // txtExtBackupFolder
            //
            this.txtExtBackupFolder.Location = new System.Drawing.Point(12, 305);
            this.txtExtBackupFolder.Name = "txtExtBackupFolder";
            this.txtExtBackupFolder.ReadOnly = true;
            this.txtExtBackupFolder.Size = new System.Drawing.Size(344, 24);
            this.txtExtBackupFolder.TabIndex = 8;
            //
            // btnExtBackupFolderChoose
            //
            this.btnExtBackupFolderChoose.Enabled = false;
            this.btnExtBackupFolderChoose.Location = new System.Drawing.Point(366, 302);
            this.btnExtBackupFolderChoose.Name = "btnExtBackupFolderChoose";
            this.btnExtBackupFolderChoose.Size = new System.Drawing.Size(113, 30);
            this.btnExtBackupFolderChoose.TabIndex = 9;
            this.btnExtBackupFolderChoose.Text = "Folder choose...";
            this.btnExtBackupFolderChoose.Click += new System.EventHandler(this.btnExtBackupFolderChoose_Click);
            //
            // lblBackupRevisionsMaxCount
            //
            this.lblBackupRevisionsMaxCount.AutoSize = true;
            this.lblBackupRevisionsMaxCount.Location = new System.Drawing.Point(12, 215);
            this.lblBackupRevisionsMaxCount.Margin = new System.Windows.Forms.Padding(10, 10, 10, 0);
            this.lblBackupRevisionsMaxCount.Name = "lblBackupRevisionsMaxCount";
            this.lblBackupRevisionsMaxCount.Size = new System.Drawing.Size(320, 29);
            this.lblBackupRevisionsMaxCount.TabIndex = 10;
            this.lblBackupRevisionsMaxCount.Text = "BackupRevisionsMaxCount";
            //
            // lblMinutes
            //
            this.lblMinutes.AutoSize = true;
            this.lblMinutes.Location = new System.Drawing.Point(289, 188);
            this.lblMinutes.Margin = new System.Windows.Forms.Padding(2, 0, 2, 0);
            this.lblMinutes.Name = "lblMinutes";
            this.lblMinutes.Size = new System.Drawing.Size(66, 17);
            this.lblMinutes.TabIndex = 9;
            this.lblMinutes.Text = "lblMinutes";
            //
            // numBackupRevisionsMaxCount
            //
            this.numBackupRevisionsMaxCount.Location = new System.Drawing.Point(335, 212);
            this.numBackupRevisionsMaxCount.Margin = new System.Windows.Forms.Padding(2);
            this.numBackupRevisionsMaxCount.Maximum = new decimal(new int[] {
            1000,
            0,
            0,
            0});
            this.numBackupRevisionsMaxCount.Name = "numBackupRevisionsMaxCount";
            this.numBackupRevisionsMaxCount.Size = new System.Drawing.Size(60, 24);
            this.numBackupRevisionsMaxCount.TabIndex = 8;
            this.numBackupRevisionsMaxCount.Value = new decimal(new int[] {
            1,
            0,
            0,
            0});
            //
            // numASMin
            //
            this.numASMin.Location = new System.Drawing.Point(234, 182);
            this.numASMin.Margin = new System.Windows.Forms.Padding(2);
            this.numASMin.Maximum = new decimal(new int[] {
            120,
            0,
            0,
            0});
            this.numASMin.Minimum = new decimal(new int[] {
            1,
            0,
            0,
            0});
            this.numASMin.Name = "numASMin";
            this.numASMin.Size = new System.Drawing.Size(49, 24);
            this.numASMin.TabIndex = 8;
            this.numASMin.Value = new decimal(new int[] {
            1,
            0,
            0,
            0});
            //
            // chkAutosave
            //
            this.chkAutosave.AutoSize = true;
            this.chkAutosave.Location = new System.Drawing.Point(12, 184);
            this.chkAutosave.Margin = new System.Windows.Forms.Padding(10, 10, 10, 0);
            this.chkAutosave.Name = "chkAutosave";
            this.chkAutosave.Size = new System.Drawing.Size(109, 21);
            this.chkAutosave.TabIndex = 7;
            this.chkAutosave.Text = "chkAutosave";
            this.chkAutosave.UseVisualStyleBackColor = true;
            //
            // grpFileBackup
            //
            this.grpFileBackup.Controls.Add(this.radFBEachRevision);
            this.grpFileBackup.Controls.Add(this.radFBOnlyPrev);
            this.grpFileBackup.Controls.Add(this.radFBNone);
            this.grpFileBackup.Location = new System.Drawing.Point(12, 30);
            this.grpFileBackup.Margin = new System.Windows.Forms.Padding(10);
            this.grpFileBackup.Name = "grpFileBackup";
            this.grpFileBackup.Padding = new System.Windows.Forms.Padding(2);
            this.grpFileBackup.Size = new System.Drawing.Size(342, 136);
            this.grpFileBackup.TabIndex = 6;
            this.grpFileBackup.TabStop = false;
            this.grpFileBackup.Text = "grpFileBackup";
            //
            // radFBEachRevision
            //
            this.radFBEachRevision.AutoSize = true;
            this.radFBEachRevision.Location = new System.Drawing.Point(12, 98);
            this.radFBEachRevision.Margin = new System.Windows.Forms.Padding(10);
            this.radFBEachRevision.Name = "radFBEachRevision";
            this.radFBEachRevision.Size = new System.Drawing.Size(294, 24);
            this.radFBEachRevision.TabIndex = 2;
            this.radFBEachRevision.TabStop = true;
            this.radFBEachRevision.Text = "radFBEachRevision";
            this.radFBEachRevision.UseVisualStyleBackColor = true;
            //
            // radFBOnlyPrev
            //
            this.radFBOnlyPrev.AutoSize = true;
            this.radFBOnlyPrev.Location = new System.Drawing.Point(12, 64);
            this.radFBOnlyPrev.Margin = new System.Windows.Forms.Padding(10, 10, 10, 0);
            this.radFBOnlyPrev.Name = "radFBOnlyPrev";
            this.radFBOnlyPrev.Size = new System.Drawing.Size(294, 24);
            this.radFBOnlyPrev.TabIndex = 1;
            this.radFBOnlyPrev.TabStop = true;
            this.radFBOnlyPrev.Text = "radFBOnlyPrev";
            this.radFBOnlyPrev.UseVisualStyleBackColor = true;
            //
            // radFBNone
            //
            this.radFBNone.AutoSize = true;
            this.radFBNone.Location = new System.Drawing.Point(12, 30);
            this.radFBNone.Margin = new System.Windows.Forms.Padding(10, 10, 10, 0);
            this.radFBNone.Name = "radFBNone";
            this.radFBNone.Size = new System.Drawing.Size(294, 24);
            this.radFBNone.TabIndex = 0;
            this.radFBNone.TabStop = true;
            this.radFBNone.Text = "radFBNone";
            this.radFBNone.UseVisualStyleBackColor = true;
            //
            this.ResumeLayout(false);
            this.PerformLayout();
            this.groupBox1.ResumeLayout(false);
            this.groupBox1.PerformLayout();
            ((System.ComponentModel.ISupportInitialize)(this.numBackupRevisionsMaxCount)).EndInit();
            ((System.ComponentModel.ISupportInitialize)(this.numASMin)).EndInit();
            this.grpFileBackup.ResumeLayout(false);
        }
    }
}
