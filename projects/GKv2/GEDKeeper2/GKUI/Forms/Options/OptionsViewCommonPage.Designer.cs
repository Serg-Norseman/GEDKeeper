namespace GKUI.Forms.Options
{
    partial class OptionsViewCommonPage
    {
        private System.Windows.Forms.CheckBox chkAutoSortChildren;
        private System.Windows.Forms.CheckBox chkAutoSortSpouses;
        private System.Windows.Forms.CheckBox chkAutoSortEvents;
        private System.Windows.Forms.CheckBox chkHighlightUnmarried;
        private System.Windows.Forms.CheckBox chkHighlightUnparented;
        private System.Windows.Forms.CheckBox chkLocalizedCalendarSignatures;
        private System.Windows.Forms.CheckBox chkOverrideThemesFont;
        private System.Windows.Forms.CheckBox chkPlacesWithAddress;
        private System.Windows.Forms.CheckBox chkShortenDateRanges;
        private System.Windows.Forms.CheckBox chkShowDatesCalendar;
        private System.Windows.Forms.CheckBox chkShowDatesSigns;
        private System.Windows.Forms.CheckBox chkShowNumberOfSubstructures;
        private System.Windows.Forms.GroupBox grpDateFormat;
        private System.Windows.Forms.Label lblUIFont;
        private System.Windows.Forms.Label lblUIFontTitle;
        private System.Windows.Forms.Panel panUIFont;
        private System.Windows.Forms.RadioButton radDMY;
        private System.Windows.Forms.RadioButton radYMD;

        private void InitializeComponent()
        {
            this.grpDateFormat = new System.Windows.Forms.GroupBox();
            this.radYMD = new System.Windows.Forms.RadioButton();
            this.radDMY = new System.Windows.Forms.RadioButton();
            this.chkPlacesWithAddress = new System.Windows.Forms.CheckBox();
            this.chkHighlightUnparented = new System.Windows.Forms.CheckBox();
            this.chkLocalizedCalendarSignatures = new System.Windows.Forms.CheckBox();
            this.chkShowDatesSigns = new System.Windows.Forms.CheckBox();
            this.chkShowDatesCalendar = new System.Windows.Forms.CheckBox();
            this.chkAutoSortSpouses = new System.Windows.Forms.CheckBox();
            this.chkAutoSortEvents = new System.Windows.Forms.CheckBox();
            this.chkAutoSortChildren = new System.Windows.Forms.CheckBox();
            this.chkHighlightUnmarried = new System.Windows.Forms.CheckBox();
            this.chkShortenDateRanges = new System.Windows.Forms.CheckBox();
            this.chkShowNumberOfSubstructures = new System.Windows.Forms.CheckBox();
            this.lblUIFontTitle = new System.Windows.Forms.Label();
            this.panUIFont = new System.Windows.Forms.Panel();
            this.lblUIFont = new System.Windows.Forms.Label();
            this.chkOverrideThemesFont = new System.Windows.Forms.CheckBox();
            this.SuspendLayout();
            this.grpDateFormat.SuspendLayout();
            // pageViewCommon
            //
            this.Controls.Add(this.chkShowNumberOfSubstructures);
            this.Controls.Add(this.chkShortenDateRanges);
            this.Controls.Add(this.grpDateFormat);
            this.Controls.Add(this.chkPlacesWithAddress);
            this.Controls.Add(this.chkHighlightUnparented);
            this.Controls.Add(this.chkLocalizedCalendarSignatures);
            this.Controls.Add(this.chkShowDatesSigns);
            this.Controls.Add(this.chkShowDatesCalendar);
            this.Controls.Add(this.chkAutoSortSpouses);
            this.Controls.Add(this.chkAutoSortEvents);
            this.Controls.Add(this.chkAutoSortChildren);
            this.Controls.Add(this.chkHighlightUnmarried);
            this.Controls.Add(this.lblUIFontTitle);
            this.Controls.Add(this.panUIFont);
            this.Controls.Add(this.chkOverrideThemesFont);
            this.Location = new System.Drawing.Point(4, 26);
            this.Margin = new System.Windows.Forms.Padding(2);
            this.Name = "pageViewCommon";
            this.Padding = new System.Windows.Forms.Padding(10);
            this.Size = new System.Drawing.Size(713, 712);
            this.TabIndex = 0;
            this.Text = "pageViewCommon";
            //
            // lblUIFontTitle
            //
            this.lblUIFontTitle.AutoSize = true;
            this.lblUIFontTitle.Location = new System.Drawing.Point(11, 424);
            this.lblUIFontTitle.Margin = new System.Windows.Forms.Padding(10, 0, 0, 5);
            this.lblUIFontTitle.Name = "lblUIFontTitle";
            this.lblUIFontTitle.Size = new System.Drawing.Size(100, 20);
            this.lblUIFontTitle.TabIndex = 0;
            this.lblUIFontTitle.Text = "lblUIFontTitle";
            //
            // panUIFont
            //
            this.panUIFont.BorderStyle = System.Windows.Forms.BorderStyle.Fixed3D;
            this.panUIFont.Controls.Add(this.lblUIFont);
            this.panUIFont.Cursor = System.Windows.Forms.Cursors.Hand;
            this.panUIFont.Location = new System.Drawing.Point(100, 418);
            this.panUIFont.Margin = new System.Windows.Forms.Padding(10, 0, 0, 5);
            this.panUIFont.Name = "panUIFont";
            this.panUIFont.Size = new System.Drawing.Size(215, 32);
            this.panUIFont.TabIndex = 21;
            this.panUIFont.Click += new System.EventHandler(this.panUIFont_Click);
            //
            // lblUIFont
            //
            this.lblUIFont.Dock = System.Windows.Forms.DockStyle.Fill;
            this.lblUIFont.Location = new System.Drawing.Point(0, 0);
            this.lblUIFont.Margin = new System.Windows.Forms.Padding(2, 0, 2, 0);
            this.lblUIFont.Name = "lblUIFont";
            this.lblUIFont.Size = new System.Drawing.Size(211, 28);
            this.lblUIFont.TabIndex = 0;
            this.lblUIFont.Text = "lblUIFont";
            this.lblUIFont.TextAlign = System.Drawing.ContentAlignment.MiddleCenter;
            this.lblUIFont.Click += new System.EventHandler(this.panUIFont_Click);
            //
            // chkOverrideThemesFont
            //
            this.chkOverrideThemesFont.AutoSize = true;
            this.chkOverrideThemesFont.Location = new System.Drawing.Point(11, 456);
            this.chkOverrideThemesFont.Margin = new System.Windows.Forms.Padding(10, 0, 0, 5);
            this.chkOverrideThemesFont.Name = "chkOverrideThemesFont";
            this.chkOverrideThemesFont.Size = new System.Drawing.Size(600, 22);
            this.chkOverrideThemesFont.TabIndex = 22;
            this.chkOverrideThemesFont.Text = "chkOverrideThemesFont";
            //
            // chkShowNumberOfSubstructures
            //
            this.chkShowNumberOfSubstructures.AutoSize = true;
            this.chkShowNumberOfSubstructures.Location = new System.Drawing.Point(11, 398);
            this.chkShowNumberOfSubstructures.Margin = new System.Windows.Forms.Padding(10, 0, 0, 5);
            this.chkShowNumberOfSubstructures.Name = "chkShowNumberOfSubstructures";
            this.chkShowNumberOfSubstructures.Size = new System.Drawing.Size(600, 22);
            this.chkShowNumberOfSubstructures.TabIndex = 10;
            this.chkShowNumberOfSubstructures.Text = "chkShowNumberOfSubstructures";
            //
            // chkShortenDateRanges
            //
            this.chkShortenDateRanges.AutoSize = true;
            this.chkShortenDateRanges.Location = new System.Drawing.Point(11, 184);
            this.chkShortenDateRanges.Margin = new System.Windows.Forms.Padding(10, 0, 0, 5);
            this.chkShortenDateRanges.Name = "chkShortenDateRanges";
            this.chkShortenDateRanges.Size = new System.Drawing.Size(600, 22);
            this.chkShortenDateRanges.TabIndex = 4;
            this.chkShortenDateRanges.Text = "chkShortenDateRanges";
            //
            // grpDateFormat
            //
            this.grpDateFormat.Controls.Add(this.radYMD);
            this.grpDateFormat.Controls.Add(this.radDMY);
            this.grpDateFormat.Location = new System.Drawing.Point(11, 10);
            this.grpDateFormat.Margin = new System.Windows.Forms.Padding(2);
            this.grpDateFormat.Name = "grpDateFormat";
            this.grpDateFormat.Padding = new System.Windows.Forms.Padding(2);
            this.grpDateFormat.Size = new System.Drawing.Size(259, 88);
            this.grpDateFormat.TabIndex = 0;
            this.grpDateFormat.TabStop = false;
            this.grpDateFormat.Text = "grpDateFormat";
            //
            // radYMD
            //
            this.radYMD.AutoSize = true;
            this.radYMD.Location = new System.Drawing.Point(11, 49);
            this.radYMD.Margin = new System.Windows.Forms.Padding(2);
            this.radYMD.Name = "radYMD";
            this.radYMD.Size = new System.Drawing.Size(146, 29);
            this.radYMD.TabIndex = 1;
            this.radYMD.Text = "YYYY.MM.DD";
            //
            // radDMY
            //
            this.radDMY.AutoSize = true;
            this.radDMY.Location = new System.Drawing.Point(11, 19);
            this.radDMY.Margin = new System.Windows.Forms.Padding(2);
            this.radDMY.Name = "radDMY";
            this.radDMY.Size = new System.Drawing.Size(146, 30);
            this.radDMY.TabIndex = 0;
            this.radDMY.Text = "DD.MM.YYYY";
            //
            // chkPlacesWithAddress
            //
            this.chkPlacesWithAddress.AutoSize = true;
            this.chkPlacesWithAddress.Location = new System.Drawing.Point(11, 242);
            this.chkPlacesWithAddress.Margin = new System.Windows.Forms.Padding(2);
            this.chkPlacesWithAddress.Name = "chkPlacesWithAddress";
            this.chkPlacesWithAddress.Size = new System.Drawing.Size(302, 21);
            this.chkPlacesWithAddress.TabIndex = 5;
            this.chkPlacesWithAddress.Text = "chkPlacesWithAddress";
            //
            // chkHighlightUnparented
            //
            this.chkHighlightUnparented.AutoSize = true;
            this.chkHighlightUnparented.Location = new System.Drawing.Point(11, 268);
            this.chkHighlightUnparented.Margin = new System.Windows.Forms.Padding(2);
            this.chkHighlightUnparented.Name = "chkHighlightUnparented";
            this.chkHighlightUnparented.Size = new System.Drawing.Size(302, 21);
            this.chkHighlightUnparented.TabIndex = 6;
            this.chkHighlightUnparented.Text = "chkHighlightUnparented";
            //
            // chkLocalizedCalendarSignatures
            //
            this.chkLocalizedCalendarSignatures.AutoSize = true;
            this.chkLocalizedCalendarSignatures.Location = new System.Drawing.Point(11, 159);
            this.chkLocalizedCalendarSignatures.Margin = new System.Windows.Forms.Padding(2);
            this.chkLocalizedCalendarSignatures.Name = "chkLocalizedCalendarSignatures";
            this.chkLocalizedCalendarSignatures.Size = new System.Drawing.Size(338, 21);
            this.chkLocalizedCalendarSignatures.TabIndex = 3;
            this.chkLocalizedCalendarSignatures.Text = "chkLocalizedCalendarSignatures";
            //
            // chkShowDatesSigns
            //
            this.chkShowDatesSigns.AutoSize = true;
            this.chkShowDatesSigns.Location = new System.Drawing.Point(11, 134);
            this.chkShowDatesSigns.Margin = new System.Windows.Forms.Padding(2);
            this.chkShowDatesSigns.Name = "chkShowDatesSigns";
            this.chkShowDatesSigns.Size = new System.Drawing.Size(338, 21);
            this.chkShowDatesSigns.TabIndex = 2;
            this.chkShowDatesSigns.Text = "chkShowDatesSigns";
            //
            // chkShowDatesCalendar
            //
            this.chkShowDatesCalendar.AutoSize = true;
            this.chkShowDatesCalendar.Location = new System.Drawing.Point(11, 108);
            this.chkShowDatesCalendar.Margin = new System.Windows.Forms.Padding(2);
            this.chkShowDatesCalendar.Name = "chkShowDatesCalendar";
            this.chkShowDatesCalendar.Size = new System.Drawing.Size(338, 21);
            this.chkShowDatesCalendar.TabIndex = 1;
            this.chkShowDatesCalendar.Text = "chkShowDatesCalendar";
            //
            // chkHighlightUnmarried
            //
            this.chkHighlightUnmarried.AutoSize = true;
            this.chkHighlightUnmarried.Location = new System.Drawing.Point(11, 294);
            this.chkHighlightUnmarried.Margin = new System.Windows.Forms.Padding(2);
            this.chkHighlightUnmarried.Name = "chkHighlightUnmarried";
            this.chkHighlightUnmarried.Size = new System.Drawing.Size(302, 21);
            this.chkHighlightUnmarried.TabIndex = 7;
            this.chkHighlightUnmarried.Text = "chkHighlightUnmarried";
            //
            // chkAutoSortChildren
            //
            this.chkAutoSortChildren.AutoSize = true;
            this.chkAutoSortChildren.Location = new System.Drawing.Point(11, 320);
            this.chkAutoSortChildren.Margin = new System.Windows.Forms.Padding(2);
            this.chkAutoSortChildren.Name = "chkAutoSortChildren";
            this.chkAutoSortChildren.Size = new System.Drawing.Size(302, 21);
            this.chkAutoSortChildren.TabIndex = 8;
            this.chkAutoSortChildren.Text = "chkAutoSortChildren";
            //
            // chkAutoSortSpouses
            //
            this.chkAutoSortSpouses.AutoSize = true;
            this.chkAutoSortSpouses.Location = new System.Drawing.Point(11, 346);
            this.chkAutoSortSpouses.Margin = new System.Windows.Forms.Padding(2);
            this.chkAutoSortSpouses.Name = "chkAutoSortSpouses";
            this.chkAutoSortSpouses.Size = new System.Drawing.Size(302, 21);
            this.chkAutoSortSpouses.TabIndex = 9;
            this.chkAutoSortSpouses.Text = "chkAutoSortSpouses";
            //
            // chkAutoSortEvents
            //
            this.chkAutoSortEvents.AutoSize = true;
            this.chkAutoSortEvents.Location = new System.Drawing.Point(11, 372);
            this.chkAutoSortEvents.Margin = new System.Windows.Forms.Padding(2);
            this.chkAutoSortEvents.Name = "chkAutoSortEvents";
            this.chkAutoSortEvents.Size = new System.Drawing.Size(302, 21);
            this.chkAutoSortEvents.TabIndex = 9;
            this.chkAutoSortEvents.Text = "chkAutoSortEvents";
            //
            this.ResumeLayout(false);
            this.grpDateFormat.ResumeLayout(false);
        }
    }
}
