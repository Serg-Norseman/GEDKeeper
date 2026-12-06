namespace GKUI.Forms.Options
{
    partial class OptionsGeoPage
    {
        private System.Windows.Forms.CheckBox chkELAbbreviatedNames;
        private System.Windows.Forms.CheckBox chkExtendedLocations;
        private System.Windows.Forms.CheckBox chkReversePlacesOrder;
        private System.Windows.Forms.CheckBox chkSearchPlacesWithoutCoords;
        private System.Windows.Forms.ComboBox cmbGeocoder;
        private System.Windows.Forms.ComboBox cmbGeoSearchCountry;
        private System.Windows.Forms.Label lblGeocoder;
        private System.Windows.Forms.Label lblGeoSearchCountry;

        private void InitializeComponent()
        {
            this.lblGeoSearchCountry = new System.Windows.Forms.Label();
            this.lblGeocoder = new System.Windows.Forms.Label();
            this.cmbGeoSearchCountry = new System.Windows.Forms.ComboBox();
            this.cmbGeocoder = new System.Windows.Forms.ComboBox();
            this.chkExtendedLocations = new System.Windows.Forms.CheckBox();
            this.chkELAbbreviatedNames = new System.Windows.Forms.CheckBox();
            this.chkReversePlacesOrder = new System.Windows.Forms.CheckBox();
            this.chkSearchPlacesWithoutCoords = new System.Windows.Forms.CheckBox();
            this.SuspendLayout();
            // pageGeo
            //
            this.Controls.Add(this.lblGeoSearchCountry);
            this.Controls.Add(this.lblGeocoder);
            this.Controls.Add(this.cmbGeoSearchCountry);
            this.Controls.Add(this.cmbGeocoder);
            this.Controls.Add(this.chkExtendedLocations);
            this.Controls.Add(this.chkELAbbreviatedNames);
            this.Controls.Add(this.chkReversePlacesOrder);
            this.Controls.Add(this.chkSearchPlacesWithoutCoords);
            this.Location = new System.Drawing.Point(4, 26);
            this.Margin = new System.Windows.Forms.Padding(2);
            this.Name = "pageGeo";
            this.Size = new System.Drawing.Size(713, 712);
            this.TabIndex = 1;
            this.Text = "pageGeo";
            //
            // lblGeocoder
            //
            this.lblGeocoder.AutoSize = true;
            this.lblGeocoder.Location = new System.Drawing.Point(11, 8);
            this.lblGeocoder.Margin = new System.Windows.Forms.Padding(2, 0, 2, 0);
            this.lblGeocoder.Name = "lblGeocoder";
            this.lblGeocoder.Size = new System.Drawing.Size(79, 17);
            this.lblGeocoder.TabIndex = 0;
            this.lblGeocoder.Text = "lblGeocoder";
            //
            // cmbGeocoder
            //
            this.cmbGeocoder.DropDownStyle = System.Windows.Forms.ComboBoxStyle.DropDownList;
            this.cmbGeocoder.Items.AddRange(new object[] {
            "Google",
            "Yandex",
            "OSM"});
            this.cmbGeocoder.Location = new System.Drawing.Point(300, 8);
            this.cmbGeocoder.Margin = new System.Windows.Forms.Padding(2);
            this.cmbGeocoder.Name = "cmbGeocoder";
            this.cmbGeocoder.Size = new System.Drawing.Size(230, 25);
            this.cmbGeocoder.TabIndex = 4;
            //
            // lblGeoSearchCountry
            //
            this.lblGeoSearchCountry.AutoSize = true;
            this.lblGeoSearchCountry.Location = new System.Drawing.Point(11, 34);
            this.lblGeoSearchCountry.Margin = new System.Windows.Forms.Padding(2, 0, 2, 0);
            this.lblGeoSearchCountry.Name = "lblGeoSearchCountry";
            this.lblGeoSearchCountry.Size = new System.Drawing.Size(216, 17);
            this.lblGeoSearchCountry.TabIndex = 0;
            this.lblGeoSearchCountry.Text = "Restriction geo search by country";
            //
            // cmbGeoSearchCountry
            //
            this.cmbGeoSearchCountry.Items.AddRange(new object[] {
            "Google",
            "Yandex",
            "OSM"});
            this.cmbGeoSearchCountry.Location = new System.Drawing.Point(300, 34);
            this.cmbGeoSearchCountry.Margin = new System.Windows.Forms.Padding(2);
            this.cmbGeoSearchCountry.Name = "cmbGeoSearchCountry";
            this.cmbGeoSearchCountry.Size = new System.Drawing.Size(138, 25);
            this.cmbGeoSearchCountry.TabIndex = 4;
            //
            // chkExtendedLocations
            //
            this.chkExtendedLocations.AutoSize = true;
            this.chkExtendedLocations.Location = new System.Drawing.Point(11, 70);
            this.chkExtendedLocations.Margin = new System.Windows.Forms.Padding(10, 0, 0, 5);
            this.chkExtendedLocations.Name = "chkExtendedLocations";
            this.chkExtendedLocations.Size = new System.Drawing.Size(600, 22);
            this.chkExtendedLocations.TabIndex = 18;
            this.chkExtendedLocations.Text = "chkExtendedLocations";
            //
            // chkELAbbreviatedNames
            //
            this.chkELAbbreviatedNames.AutoSize = true;
            this.chkELAbbreviatedNames.Location = new System.Drawing.Point(41, 96);
            this.chkELAbbreviatedNames.Margin = new System.Windows.Forms.Padding(10, 0, 0, 5);
            this.chkELAbbreviatedNames.Name = "chkELAbbreviatedNames";
            this.chkELAbbreviatedNames.Size = new System.Drawing.Size(600, 22);
            this.chkELAbbreviatedNames.TabIndex = 18;
            this.chkELAbbreviatedNames.Text = "chkELAbbreviatedNames";
            //
            // chkReversePlacesOrder
            //
            this.chkReversePlacesOrder.AutoSize = true;
            this.chkReversePlacesOrder.Location = new System.Drawing.Point(11, 122);
            this.chkReversePlacesOrder.Margin = new System.Windows.Forms.Padding(10, 0, 0, 5);
            this.chkReversePlacesOrder.Name = "chkReversePlacesOrder";
            this.chkReversePlacesOrder.Size = new System.Drawing.Size(600, 22);
            this.chkReversePlacesOrder.TabIndex = 19;
            this.chkReversePlacesOrder.Text = "chkReversePlacesOrder";
            //
            // chkSearchPlacesWithoutCoords
            //
            this.chkSearchPlacesWithoutCoords.AutoSize = true;
            this.chkSearchPlacesWithoutCoords.Location = new System.Drawing.Point(11, 148);
            this.chkSearchPlacesWithoutCoords.Margin = new System.Windows.Forms.Padding(10, 0, 0, 5);
            this.chkSearchPlacesWithoutCoords.Name = "chkSearchPlacesWithoutCoords";
            this.chkSearchPlacesWithoutCoords.Size = new System.Drawing.Size(600, 22);
            this.chkSearchPlacesWithoutCoords.TabIndex = 20;
            this.chkSearchPlacesWithoutCoords.Text = "chkSearchPlacesWithoutCoords";
            //
            this.ResumeLayout(false);
            this.PerformLayout();
        }
    }
}
