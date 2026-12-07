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
using GKCore.Media;
using Microsoft.Maui;
using Microsoft.Maui.Graphics;
using IImage = GKCore.Design.Graphics.IImage;

namespace GKUI.Components
{
    /// <summary>
    ///   Component for displaying images with support for scrolling and zooming.
    ///   MAUI implementation on the native GraphicsView/ICanvas basis of the
    ///   ScrollablePanel; the touch scrolling is left to the native ScrollView,
    ///   the selection processing has no "Handled" - the selection rectangle is
    ///   anchored to the content coordinates, so the native panning does not
    ///   distort it.
    /// </summary>
    public sealed class ImageBox : ScrollablePanel
    {
        private readonly List<NamedRegion> fNamedRegions;
        private readonly List<int> fZoomLevels;

        private bool fAllowZoom;
        private bool fAutoPan;
        private int fDropShadowSize;
        private IImage fImage;
        private Color fImageBorderColor;
        private bool fIsPanning;
        private bool fIsSelecting;
        private bool fPendingZoomToFit;
        private int fScaledImageHeight;
        private int fScaledImageWidth;
        private Color fSelectionColor;
        private ImageBoxSelectionMode fSelectionMode;
        private Rect fSelectionRegion;
        private bool fShowNamedRegionTips;
        private bool fSizeToFit;
        private Point fStartMousePosition;
        private int fUpdateCount;
        private int fZoom;
        private Size fImageSize;
        private float fZoomFactor;
        private Thickness fImagePadding;


        /// <summary>
        ///   Occurs when the Image property is changed.
        /// </summary>
        public event EventHandler ImageChanged;

        /// <summary>
        ///   Occurs when the SelectionRegion property is changed.
        /// </summary>
        public event EventHandler SelectionRegionChanged;

        /// <summary>
        ///   Occurs when the Zoom property is changed.
        /// </summary>
        public event EventHandler ZoomChanged;


        /// <summary>
        ///   Gets or sets a value indicating whether the user can change the zoom level.
        /// </summary>
        public bool AllowZoom
        {
            get { return fAllowZoom; }
            set { fAllowZoom = value; }
        }

        /// <summary>
        ///   Gets or sets if the mouse can be used to pan the control.
        /// </summary>
        public bool AutoPan
        {
            get { return fAutoPan; }
            set {
                if (fAutoPan != value) {
                    fAutoPan = value;
                    if (value)
                        SizeToFit = false;
                }
            }
        }

        /// <summary>
        ///   Gets or sets the image (the GKCore handler over the platform image).
        /// </summary>
        public IImage Image
        {
            get { return fImage; }
            set {
                if (fImage != value) {
                    fImage = value;
                    AdjustLayout();
                    OnImageChanged(EventArgs.Empty);
                }
            }
        }

        public List<NamedRegion> NamedRegions
        {
            get { return fNamedRegions; }
        }

        /// <summary>
        ///   Gets or sets the selection mode.
        /// </summary>
        public ImageBoxSelectionMode SelectionMode
        {
            get { return fSelectionMode; }
            set { fSelectionMode = value; }
        }

        /// <summary>
        ///   Gets or sets the selection region.
        /// </summary>
        public Rect SelectionRegion
        {
            get { return fSelectionRegion; }
            set {
                if (fSelectionRegion != value) {
                    fSelectionRegion = value;
                    InvalidateContent();
                    OnSelectionRegionChanged(EventArgs.Empty);
                }
            }
        }

        public bool ShowNamedRegionTips
        {
            get { return fShowNamedRegionTips; }
            set { fShowNamedRegionTips = value; }
        }

        /// <summary>
        ///   Gets or sets a value indicating whether the control should automatically size to fit the image contents.
        /// </summary>
        public bool SizeToFit
        {
            get { return fSizeToFit; }
            set {
                if (fSizeToFit != value) {
                    fSizeToFit = value;
                    AdjustLayout();

                    if (value)
                        AutoPan = false;
                    else
                        ActualSize();
                }
            }
        }

        /// <summary>
        ///   Gets or sets the zoom.
        /// </summary>
        public int Zoom
        {
            get { return fZoom; }
            set {
                if (value < ImageBoxConstants.MIN_ZOOM)
                    value = ImageBoxConstants.MIN_ZOOM;
                else if (value > ImageBoxConstants.MAX_ZOOM)
                    value = ImageBoxConstants.MAX_ZOOM;

                if (fZoom != value) {
                    fZoom = value;

                    AdjustLayout();
                    OnZoomChanged(EventArgs.Empty);
                }
            }
        }

        /// <summary>
        ///   Gets or sets the zoom levels.
        /// </summary>
        public List<int> ZoomLevels
        {
            get { return fZoomLevels; }
        }


        public ImageBox()
        {
            BackgroundColor = Colors.Gray;
            Padding = new Thickness(0);
            CenteredImage = true;

            fNamedRegions = new List<NamedRegion>();
            fZoomLevels = new List<int>(new[] { 7, 10, 15, 20, 25, 30, 50, 70, 100, 150, 200, 300, 400, 500, 600, 700, 800, 1200, 1600 });

            fAllowZoom = true;
            fAutoPan = true;
            fDropShadowSize = 3;
            fImageBorderColor = Colors.AliceBlue;
            fImagePadding = new Thickness(10);
            fSelectionColor = Colors.LightBlue;
            fZoom = 100;

            SizeChanged += OnSizeChanged;
        }

        private bool AllowPainting()
        {
            return fUpdateCount == 0;
        }

        /// <summary>
        ///   Resets the zoom to 100%.
        /// </summary>
        public void ActualSize()
        {
            if (fSizeToFit)
                SizeToFit = false;

            Zoom = 100;
        }

        /// <summary>
        ///   Disables any redrawing of the image box
        /// </summary>
        public void BeginUpdate()
        {
            fUpdateCount++;
        }

        /// <summary>
        ///   Enables the redrawing of the image box
        /// </summary>
        public void EndUpdate()
        {
            if (fUpdateCount > 0)
                fUpdateCount--;

            if (AllowPainting())
                InvalidateContent();
        }

        /// <summary>
        ///   Scrolls the control to the given point in the image, offset at the specified display point
        /// </summary>
        /// <param name="imageLocation">The point of the image to attempt to scroll to.</param>
        /// <param name="relativeDisplayPoint">The relative display point to offset scrolling by.</param>
        public void ScrollTo(Point imageLocation, Point relativeDisplayPoint)
        {
            int x = (int)((imageLocation.X * fZoomFactor) - relativeDisplayPoint.X);
            int y = (int)((imageLocation.Y * fZoomFactor) - relativeDisplayPoint.Y);

            UpdateScrollPosition(x, y);
        }

        public void Invalidate()
        {
            InvalidateContent();
        }

        /// <summary>
        ///   Zooms into the image.
        /// </summary>
        public void ZoomIn()
        {
            if (fSizeToFit) {
                int previousZoom = fZoom;
                SizeToFit = false;
                Zoom = previousZoom; // Stop the zoom getting reset to 100% before calculating the new zoom
            }

            Zoom = NextZoom(fZoom);
        }

        /// <summary>
        ///   Zooms out of the image.
        /// </summary>
        public void ZoomOut()
        {
            if (fSizeToFit) {
                int previousZoom = fZoom;
                SizeToFit = false;
                Zoom = previousZoom; // Stop the zoom getting reset to 100% before calculating the new zoom
            }

            Zoom = PreviousZoom(fZoom);
        }

        /// <summary>
        ///   Zooms to the maximum size for displaying the entire image within the bounds of the control.
        /// </summary>
        public void ZoomToFit()
        {
            var innerRectangle = base.Viewport;
            if (fImageSize.IsZero || innerRectangle.IsEmpty()) {
                // the panel is not laid out yet (the image is opened before the
                // first SizeChanged): defer the fit until the viewport gets its
                // real size (see OnSizeChanged)
                fPendingZoomToFit = true;
                return;
            }

            double aspectRatio = GfxHelper.ZoomToFit(fImage.Width, fImage.Height, (float)(innerRectangle.Width - fImagePadding.HorizontalThickness), (float)(innerRectangle.Height - fImagePadding.VerticalThickness));
            double zoom = aspectRatio * 100.0;

            fPendingZoomToFit = false;
            Zoom = (int)Math.Round(Math.Floor(zoom));
        }

        /// <summary>
        ///   Adjusts the view port to fit the given region.
        /// </summary>
        /// <param name="rectangle">The rectangle to fit the view port to.</param>
        public void ZoomToRegion(Rect rectangle)
        {
            var clientSize = new Size(Viewport.Width, Viewport.Height);
            double ratioX = clientSize.Width / rectangle.Width;
            double ratioY = clientSize.Height / rectangle.Height;
            double zoomFactor = Math.Min(ratioX, ratioY);
            int cx = (int)(rectangle.X + (rectangle.Width / 2));
            int cy = (int)(rectangle.Y + (rectangle.Height / 2));

            Zoom = (int)(zoomFactor * 100);

            // Centers the given point in the image in the center of the control
            ScrollTo(new Point(cx, cy), new Point(Viewport.Width / 2, Viewport.Height / 2));
        }

        private void AdjustLayout()
        {
            var clientSize = ClientRectangle.Size;
            if (clientSize.Height <= 0 || clientSize.Width <= 0)
                return;

            fImageSize = (fImage != null) ? new Size(fImage.Width, fImage.Height) : Size.Zero;
            fZoomFactor = fZoom / 100.0f;

            fScaledImageHeight = (int)(fImageSize.Height * fZoomFactor);
            fScaledImageWidth = (int)(fImageSize.Width * fZoomFactor);

            if (fSizeToFit) {
                ZoomToFit();
            } else if (!fImageSize.IsZero) {
                SetImageSize(new ExtSize(fScaledImageWidth, fScaledImageHeight), true);
            }

            InvalidateContent();
        }

        private Rect GetOffsetRectangle(Rect source)
        {
            Rect scaledRect = new Rect(
                ImageRect.Left + (source.Left * fZoomFactor),
                ImageRect.Top + (source.Top * fZoomFactor),
                (source.Width * fZoomFactor),
                (source.Height * fZoomFactor));

            return scaledRect;
        }

        private Point PointToImage(Point point, bool fitToBounds)
        {
            int x, y;

            Point pt = GetImageRelativeLocation(point, false);
            if (ImageViewport.Contains((int)pt.X, (int)pt.Y) || fitToBounds) {
                x = Algorithms.CheckBounds((int)((pt.X - ImageRect.Left) / fZoomFactor), 0, (int)fImageSize.Width);
                y = Algorithms.CheckBounds((int)((pt.Y - ImageRect.Top) / fZoomFactor), 0, (int)fImageSize.Height);
            } else {
                // Return Point.Zero if we couldn't match
                x = 0;
                y = 0;
            }

            return new Point(x, y);
        }

        private void DrawImageBorder(ICanvas gfx)
        {
            Rect viewPort = ImageRect;

            gfx.StrokeColor = fImageBorderColor;
            gfx.StrokeSize = 1;
            gfx.DrawRectangle((float)viewPort.Left - 1, (float)viewPort.Top - 1, (float)viewPort.Width + 1, (float)viewPort.Height + 1);

            gfx.FillColor = fImageBorderColor.WithAlpha(0.5f);
            gfx.FillRectangle((float)viewPort.Right + 1, (float)viewPort.Top + fDropShadowSize, fDropShadowSize, (float)viewPort.Height);
            gfx.FillRectangle((float)viewPort.Left + fDropShadowSize, (float)viewPort.Bottom + 1, (float)viewPort.Width + 1, fDropShadowSize);
        }

        protected override void OnDraw(ICanvas canvas, RectF dirtyRect)
        {
            if (!AllowPainting()) return;

            canvas.FillColor = BackgroundColor;
            canvas.FillRectangle(dirtyRect.Left, dirtyRect.Top, dirtyRect.Width, dirtyRect.Height);

            // draw the image
            if (fImage != null) {
                DrawImageBorder(canvas);

                var mauiImage = ((XFImageHandler)fImage).Handle;
                canvas.DrawImage(mauiImage, (float)ImageRect.Left, (float)ImageRect.Top, (float)ImageRect.Width, (float)ImageRect.Height);

                // draw the selection
                if (fSelectionRegion != Rect.Zero) {
                    Rect rect = GetOffsetRectangle(fSelectionRegion);

                    canvas.FillColor = fSelectionColor.WithAlpha(0.25f);
                    canvas.FillRectangle((float)rect.Left, (float)rect.Top, (float)rect.Width, (float)rect.Height);

                    canvas.StrokeColor = fSelectionColor;
                    canvas.StrokeSize = 1;
                    canvas.DrawRectangle((float)rect.Left, (float)rect.Top, (float)rect.Width, (float)rect.Height);
                }

                // draw named regions
                canvas.StrokeColor = fImageBorderColor;
                canvas.StrokeSize = 2;
                foreach (var region in fNamedRegions) {
                    Rect rect = GetOffsetRectangle(UIHelper.Rt2Rt(region.Region));
                    canvas.DrawRectangle((float)rect.Left, (float)rect.Top, (float)rect.Width, (float)rect.Height);
                }
            }
        }

        private void OnSizeChanged(object sender, EventArgs e)
        {
            AdjustLayout();

            // the deferred fit (ZoomToFit on an empty viewport); ZoomToFit keeps
            // the flag set if the viewport is still empty
            if (fPendingZoomToFit) {
                ZoomToFit();
            }
        }

        private void OnImageChanged(EventArgs e)
        {
            ImageChanged?.Invoke(this, e);
        }

        private void OnSelectionRegionChanged(EventArgs e)
        {
            SelectionRegionChanged?.Invoke(this, e);
        }

        private void OnZoomChanged(EventArgs e)
        {
            ZoomChanged?.Invoke(this, e);
        }

        private void SetPanning(bool value)
        {
            if (fIsPanning != value) {
                fIsPanning = value;
                // no cursor handling on the touch platform
            }
        }

        private void SetSelecting(bool value)
        {
            if (fIsSelecting != value) {
                if (!value && fSelectionMode == ImageBoxSelectionMode.Zoom) {
                    if (fSelectionRegion.Width > ImageBoxConstants.SELECTION_DEAD_ZONE && fSelectionRegion.Height > ImageBoxConstants.SELECTION_DEAD_ZONE) {
                        // Adjusts the view port to fit the given region
                        ZoomToRegion(fSelectionRegion);

                        SelectionRegion = Rect.Zero;
                    }
                }
                fIsSelecting = value;
            }
        }

        private void ProcessPanning(MouseEventArgs e, ImageBoxSelectionMode selectionMode)
        {
            // Performs mouse/touch based panning
            Point mpt = e.Location;
            if (fAutoPan && selectionMode == ImageBoxSelectionMode.None) {
                if (!fIsPanning && (HScroll || VScroll)) {
                    fStartMousePosition = mpt;
                    SetPanning(true);
                }

                if (fIsPanning) {
                    int dx = -(int)(mpt.X - fStartMousePosition.X);
                    int dy = -(int)(mpt.Y - fStartMousePosition.Y);
                    AdjustScroll(dx, dy);
                    fStartMousePosition = mpt;
                }
            }
        }

        private void ProcessSelection(MouseEventArgs e)
        {
            // Performs touch/mouse based region selection
            if (fSelectionMode == ImageBoxSelectionMode.None) return;

            Point mpt = e.Location;
            if (!fIsSelecting) {
                fStartMousePosition = mpt;
                SetSelecting(true);
                return;
            }

            double x, y, w, h;

            if (mpt.X < fStartMousePosition.X) {
                x = mpt.X;
                w = fStartMousePosition.X - mpt.X;
            } else {
                x = fStartMousePosition.X;
                w = mpt.X - fStartMousePosition.X;
            }

            if (mpt.Y < fStartMousePosition.Y) {
                y = mpt.Y;
                h = fStartMousePosition.Y - mpt.Y;
            } else {
                y = fStartMousePosition.Y;
                h = mpt.Y - fStartMousePosition.Y;
            }

            double imageOffsetX = ImageRect.Left;
            double imageOffsetY = ImageRect.Top;
            x = (x - imageOffsetX) / fZoomFactor;
            y = (y - imageOffsetY) / fZoomFactor;
            w = w / fZoomFactor;
            h = h / fZoomFactor;

            // Fits a given rectangle's coordinates to match image boundaries
            if (x < 0) x = 0;
            if (y < 0) y = 0;
            if (x + w > fImageSize.Width) w = fImageSize.Width - x;
            if (y + h > fImageSize.Height) h = fImageSize.Height - y;

            SelectionRegion = new Rect(x, y, w, h);
        }

        protected override void OnMouseDown(MouseEventArgs e)
        {
            if (e.Buttons == GKMouseButton.Left && fSelectionMode != ImageBoxSelectionMode.None)
                SelectionRegion = Rect.Zero;

            base.OnMouseDown(e);
        }

        protected override void OnMouseMove(MouseEventArgs e)
        {
            switch (e.Buttons) {
                case GKMouseButton.Left:
                    if (fSelectionMode != ImageBoxSelectionMode.None) {
                        // while the selection is active, the touches are handled
                        // to not fight with the native scroll (the Skia-era
                        // semantic; on GraphicsView the "Handled" is not
                        // available, the selection stays content-anchored)
                        ProcessPanning(e, ImageBoxSelectionMode.Zoom);
                        ProcessSelection(e);
                        e.Handled = true;
                    }
                    break;

                case GKMouseButton.Right:
                    ProcessPanning(e, ImageBoxSelectionMode.None);
                    break;
            }

            base.OnMouseMove(e);
        }

        protected override void OnMouseUp(MouseEventArgs e)
        {
            if (fIsPanning)
                SetPanning(false);

            if (fIsSelecting)
                SetSelecting(false);

            base.OnMouseUp(e);
        }

        protected override void OnMouseWheel(MouseEventArgs e)
        {
            if (fAllowZoom && !fSizeToFit) {
                bool isZoomIn = e.Delta > 0;
                var cursorPosition = e.Location;

                Point currentPixel = PointToImage(cursorPosition, false);
                int currentZoom = fZoom;

                Zoom = isZoomIn ? NextZoom(fZoom) : PreviousZoom(fZoom);

                if (fZoom != currentZoom)
                    ScrollTo(currentPixel, cursorPosition);
            }

            base.OnMouseWheel(e);
        }

        private int FindNearestZoom(int zoomLevel)
        {
            int min = int.MaxValue;
            int minVal = 0;

            int size = fZoomLevels.Count;
            if (size != 0) {
                for (int i = 0; i < size; i++) {
                    int val = fZoomLevels[i];
                    int d = Math.Abs(val - zoomLevel);
                    if (min > d) {
                        min = d;
                        minVal = val;
                    }
                }
            }

            return minVal;
        }

        private int NextZoom(int zoomLevel)
        {
            int index = fZoomLevels.IndexOf(FindNearestZoom(zoomLevel));
            if (index < fZoomLevels.Count - 1)
                index++;

            return fZoomLevels[index];
        }

        private int PreviousZoom(int zoomLevel)
        {
            int index = fZoomLevels.IndexOf(FindNearestZoom(zoomLevel));
            if (index > 0)
                index--;

            return fZoomLevels[index];
        }
    }
}
