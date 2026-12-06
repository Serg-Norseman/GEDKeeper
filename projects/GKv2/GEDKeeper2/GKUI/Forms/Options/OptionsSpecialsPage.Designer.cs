namespace GKUI.Forms.Options
{
    partial class OptionsSpecialsPage
    {
        private System.Windows.Forms.CheckBox chkExtendedKinships;
        private System.Windows.Forms.CheckBox chkShortKinshipForm;

        private void InitializeComponent()
        {
            this.chkShortKinshipForm = new System.Windows.Forms.CheckBox();
            this.chkExtendedKinships = new System.Windows.Forms.CheckBox();
            this.SuspendLayout();
            // pageSpecials
            //
            this.Controls.Add(this.chkShortKinshipForm);
            this.Controls.Add(this.chkExtendedKinships);
            this.BackColor = System.Drawing.SystemColors.Control;
            this.Location = new System.Drawing.Point(4, 26);
            this.Margin = new System.Windows.Forms.Padding(0);
            this.Name = "pageSpecials";
            this.Padding = new System.Windows.Forms.Padding(10);
            this.Size = new System.Drawing.Size(741, 762);
            this.TabIndex = 5;
            this.Text = "pageSpecials";
            //
            // chkShortKinshipForm
            //
            this.chkShortKinshipForm.AutoSize = true;
            this.chkShortKinshipForm.Location = new System.Drawing.Point(20, 20);
            this.chkShortKinshipForm.Margin = new System.Windows.Forms.Padding(2);
            this.chkShortKinshipForm.Name = "chkShortKinshipForm";
            this.chkShortKinshipForm.Size = new System.Drawing.Size(302, 21);
            this.chkShortKinshipForm.TabIndex = 4;
            this.chkShortKinshipForm.Text = "chkShortKinshipForm";
            //
            // chkExtendedKinships
            //
            this.chkExtendedKinships.AutoSize = true;
            this.chkExtendedKinships.Location = new System.Drawing.Point(20, 51);
            this.chkExtendedKinships.Margin = new System.Windows.Forms.Padding(10, 0, 0, 5);
            this.chkExtendedKinships.Name = "chkExtendedKinships";
            this.chkExtendedKinships.Size = new System.Drawing.Size(600, 22);
            this.chkExtendedKinships.TabIndex = 17;
            this.chkExtendedKinships.Text = "chkExtendedKinships";
            //
            this.ResumeLayout(false);
        }
    }
}
