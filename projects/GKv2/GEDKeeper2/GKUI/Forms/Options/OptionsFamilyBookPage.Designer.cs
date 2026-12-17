namespace GKUI.Forms.Options
{
    partial class OptionsFamilyBookPage
    {
        private System.Windows.Forms.CheckBox chkFBIncludeEvents;
        private System.Windows.Forms.CheckBox chkFBIncludeFamilyEvents;
        private System.Windows.Forms.CheckBox chkFBIncludeNotes;
        private System.Windows.Forms.CheckBox chkFBMergeNotes;

        private void InitializeComponent()
        {
            this.chkFBIncludeEvents = new System.Windows.Forms.CheckBox();
            this.chkFBIncludeFamilyEvents = new System.Windows.Forms.CheckBox();
            this.chkFBIncludeNotes = new System.Windows.Forms.CheckBox();
            this.chkFBMergeNotes = new System.Windows.Forms.CheckBox();
            this.SuspendLayout();
            //
            // chkFBIncludeEvents
            //
            this.chkFBIncludeEvents.AutoSize = true;
            this.chkFBIncludeEvents.Location = new System.Drawing.Point(20, 28);
            this.chkFBIncludeEvents.Margin = new System.Windows.Forms.Padding(10, 0, 0, 5);
            this.chkFBIncludeEvents.Name = "chkFBIncludeEvents";
            this.chkFBIncludeEvents.Size = new System.Drawing.Size(349, 21);
            this.chkFBIncludeEvents.TabIndex = 0;
            this.chkFBIncludeEvents.Text = "chkFBIncludeEvents";
            //
            // chkFBIncludeFamilyEvents
            //
            this.chkFBIncludeFamilyEvents.AutoSize = true;
            this.chkFBIncludeFamilyEvents.Location = new System.Drawing.Point(40, 56);
            this.chkFBIncludeFamilyEvents.Margin = new System.Windows.Forms.Padding(10, 0, 0, 5);
            this.chkFBIncludeFamilyEvents.Name = "chkFBIncludeFamilyEvents";
            this.chkFBIncludeFamilyEvents.Size = new System.Drawing.Size(349, 21);
            this.chkFBIncludeFamilyEvents.TabIndex = 1;
            this.chkFBIncludeFamilyEvents.Text = "chkFBIncludeFamilyEvents";
            //
            // chkFBIncludeNotes
            //
            this.chkFBIncludeNotes.AutoSize = true;
            this.chkFBIncludeNotes.Location = new System.Drawing.Point(20, 84);
            this.chkFBIncludeNotes.Margin = new System.Windows.Forms.Padding(10, 0, 0, 5);
            this.chkFBIncludeNotes.Name = "chkFBIncludeNotes";
            this.chkFBIncludeNotes.Size = new System.Drawing.Size(349, 21);
            this.chkFBIncludeNotes.TabIndex = 2;
            this.chkFBIncludeNotes.Text = "chkFBIncludeNotes";
            //
            // chkFBMergeNotes
            //
            this.chkFBMergeNotes.AutoSize = true;
            this.chkFBMergeNotes.Location = new System.Drawing.Point(40, 112);
            this.chkFBMergeNotes.Margin = new System.Windows.Forms.Padding(10, 0, 0, 5);
            this.chkFBMergeNotes.Name = "chkFBMergeNotes";
            this.chkFBMergeNotes.Size = new System.Drawing.Size(349, 21);
            this.chkFBMergeNotes.TabIndex = 3;
            this.chkFBMergeNotes.Text = "chkFBMergeNotes";
            //
            // pageFamilyBook
            //
            this.Controls.Add(this.chkFBIncludeEvents);
            this.Controls.Add(this.chkFBIncludeFamilyEvents);
            this.Controls.Add(this.chkFBIncludeNotes);
            this.Controls.Add(this.chkFBMergeNotes);
            this.Location = new System.Drawing.Point(4, 26);
            this.Margin = new System.Windows.Forms.Padding(2);
            this.Name = "pageFamilyBook";
            this.Padding = new System.Windows.Forms.Padding(10);
            this.Size = new System.Drawing.Size(741, 762);
            this.TabIndex = 4;
            this.Text = "pageFamilyBook";
            this.ResumeLayout(false);
        }
    }
}
