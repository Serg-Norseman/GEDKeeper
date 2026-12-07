/*
 *  GEDKeeper, the personal genealogical database editor.
 *  Copyright (C) 2009-2026 by Sergey V. Zhdanovskih.
 *
 *  Licensed under the GNU General Public License (GPL) v3.
 *  See LICENSE file in the project root for full license information.
 */

using System;
using System.Collections.Generic;
using BSLib;
using GDModel;
using GKCore.Controllers;
using GKCore.Design.Controls;
using GKCore.Locales;
using GKCore.Media;
using Microsoft.Maui.Controls;
using Microsoft.Maui.Graphics;
using IImage = GKCore.Design.Graphics.IImage;

namespace GKUI.Components
{
    public class ImageView : ContentView, ILocalizable, IImageView
    {
        private GDMMultimediaRecord fMediaRecord;
        private MediaViewerController fController;

        private ImageBox imageBox;
        private StackLayout toolStrip;
        private GKComboBox cbZoomLevels;
        private Button btnSizeToFit;
        private Button btnZoomIn;
        private Button btnZoomOut;


        public List<NamedRegion> NamedRegions
        {
            get { return imageBox.NamedRegions; }
        }

        public bool ShowNamedRegionTips
        {
            get { return imageBox.ShowNamedRegionTips; }
            set { imageBox.ShowNamedRegionTips = value; }
        }

        public bool ShowToolbar
        {
            get { return toolStrip.IsVisible; }
            set { toolStrip.IsVisible = value; }
        }

        public ImageBoxSelectionMode SelectionMode
        {
            get { return imageBox.SelectionMode; }
            set { imageBox.SelectionMode = value; }
        }

        public ExtRect SelectionRegion
        {
            get {
                var selectRegion = imageBox.SelectionRegion;
                return ExtRect.Create((int)selectRegion.Left, (int)selectRegion.Top, (int)selectRegion.Right, (int)selectRegion.Bottom);
            }
            set {
                imageBox.SelectionRegion = new Rect(value.Left, value.Top, value.GetWidth(), value.GetHeight());
            }
        }


        public bool Enabled
        {
            get { return base.IsEnabled; }
            set { base.IsEnabled = value; }
        }

        public bool Visible
        {
            get { return base.IsVisible; }
            set { base.IsVisible = value; }
        }


        public ImageView()
        {
            InitializeComponent();

            FillZoomLevels();
        }

        public void Activate()
        {
            Focus();
        }

        public void SetLocale()
        {
            // not used
        }

        public void ApplyTheme()
        {
            // not supported
        }

        #region Component design

        private void InitializeComponent()
        {
            btnSizeToFit = new Button();
            btnSizeToFit.ImageSource = UIHelper.LoadResourceImage("Resources.btn_size_to_fit.png");
            btnSizeToFit.Clicked += btnSizeToFit_Click;

            btnZoomIn = new Button();
            btnZoomIn.ImageSource = UIHelper.LoadResourceImage("Resources.btn_zoom_in.png");
            btnZoomIn.Clicked += btnZoomIn_Click;

            btnZoomOut = new Button();
            btnZoomOut.ImageSource = UIHelper.LoadResourceImage("Resources.btn_zoom_out.png");
            btnZoomOut.Clicked += btnZoomOut_Click;

            cbZoomLevels = new GKComboBox();
            cbZoomLevels.WidthRequest = 140;
            cbZoomLevels.SelectedIndexChanged += cbZoomLevels_SelectedIndexChanged;

            toolStrip = new StackLayout() {
                Orientation = StackOrientation.Horizontal,
                Spacing = 8,
                Children = { btnSizeToFit, btnZoomIn, btnZoomOut, cbZoomLevels },
                VerticalOptions = LayoutOptions.Start
            };

            imageBox = new ImageBox();
            imageBox.SelectionMode = ImageBoxSelectionMode.Zoom;
            imageBox.ZoomChanged += imageBox_ZoomChanged;
            imageBox.VerticalOptions = LayoutOptions.FillAndExpand;

            Content = new StackLayout() {
                Orientation = StackOrientation.Vertical,
                Children = { toolStrip, imageBox }
            };
        }

        #endregion

        public void ClearNamedRegions()
        {
            imageBox.NamedRegions.Clear();
        }

        public void Refresh()
        {
            imageBox.Invalidate();
        }

        public void AddNamedRegion(string name, ExtRect region)
        {
            imageBox.NamedRegions.Add(new NamedRegion(name, region));
        }

        public void OpenImage(MediaViewerController controller, IImage image)
        {
            fController = controller;
            if (fController != null) {
                fMediaRecord = fController.MultimediaRecord;
            }

            if (image != null) {
                OpenImage(image);
            }
        }

        public void OpenImage(IImage image)
        {
            if (image != null) {
                imageBox.BeginUpdate();

                imageBox.Image = image;
                ZoomToFit();

                imageBox.EndUpdate();
            }
        }

        public void ZoomToFit()
        {
            imageBox.ZoomToFit();
            UpdateZoomLevels();
        }

        private void FillZoomLevels()
        {
            cbZoomLevels.SelectedIndexChanged -= cbZoomLevels_SelectedIndexChanged;

            cbZoomLevels.Items.Clear();
            foreach (int zoom in imageBox.ZoomLevels)
                cbZoomLevels.AddItem(string.Format("{0}%", zoom), zoom);

            cbZoomLevels.SelectedIndexChanged += cbZoomLevels_SelectedIndexChanged;
        }

        private void UpdateZoomLevels()
        {
            cbZoomLevels.SelectedIndexChanged -= cbZoomLevels_SelectedIndexChanged;

            // the exact ZoomToFit value may be missing in ZoomLevels - select
            // the nearest one (GKComboBox.Text can only select existing items)
            int idx = imageBox.ZoomLevels.IndexOf(FindNearestZoom(imageBox.ZoomLevels, imageBox.Zoom));
            if (idx >= 0) cbZoomLevels.SelectedIndex = idx;

            cbZoomLevels.SelectedIndexChanged += cbZoomLevels_SelectedIndexChanged;
        }

        private static int FindNearestZoom(List<int> zoomLevels, int zoomLevel)
        {
            int min = int.MaxValue;
            int minVal = 0;

            int size = zoomLevels.Count;
            for (int i = 0; i < size; i++) {
                int val = zoomLevels[i];
                int d = Math.Abs(val - zoomLevel);
                if (min > d) {
                    min = d;
                    minVal = val;
                }
            }

            return minVal;
        }

        private void btnSizeToFit_Click(object sender, EventArgs e)
        {
            ZoomToFit();
        }

        private void btnZoomIn_Click(object sender, EventArgs e)
        {
            imageBox.ZoomIn();
        }

        private void btnZoomOut_Click(object sender, EventArgs e)
        {
            imageBox.ZoomOut();
        }

        private void imageBox_ZoomChanged(object sender, EventArgs e)
        {
            UpdateZoomLevels();
        }

        private void cbZoomLevels_SelectedIndexChanged(object sender, EventArgs e)
        {
            string text = cbZoomLevels.Text;
            // number w/out '%'
            if (!string.IsNullOrEmpty(text) && text.EndsWith("%")) {
                int zoom = Convert.ToInt32(text.Substring(0, text.Length - 1));
                imageBox.Zoom = zoom;
            }
        }
    }
}
