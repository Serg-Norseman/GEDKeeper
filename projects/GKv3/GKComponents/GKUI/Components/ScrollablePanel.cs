/*
 *  GEDKeeper, the personal genealogical database editor.
 *  Copyright (C) 2009-2026 by Sergey V. Zhdanovskih.
 *
 *  Licensed under the GNU General Public License (GPL) v3.
 *  See LICENSE file in the project root for full license information.
 */

//#define DEBUG_VIEWPORT

using System;
using System.Runtime.InteropServices;
using BSLib;
using Eto.Drawing;
using Eto.Forms;
using GKCore;
using GKCore.Design;

namespace GKUI.Components
{
    /// <summary>
    /// Base scrollable canvas panel for the chart components (CustomChart), HyperView
    /// and ImageBox. The public interface must stay identical across all variants
    /// (GKv2/GKv3/GKvX): any divergence here breaks the components on other platforms.
    ///
    /// Architecture layers:
    /// 1. Scroll engine: the Eto Scrollable base; the nested Drawable canvas (fCanvas)
    ///    is the real painting surface (VirtualCanvas == false), its size is always
    ///    max(imageSize, viewport) - see SetImageSize.
    /// 2. Viewport state: fViewport (visible area), fImageSize/fImageRect/fImageViewport
    ///    (virtual image geometry), fMouseOffset (scroll compensation for mouse coords).
    /// 3. Protected contract: the infrastructure inherited components are built upon -
    ///    SetImageSize, AdjustScroll, UpdateScrollPosition, InvalidateContent,
    ///    GetImageRelativeLocation, GetControlRelativeLocation, ImageRect, CenteredImage,
    ///    OnPaint, OnFontChanged.
    /// 4. Platform glue (Eto): event plumbing and workarounds (Linux/Gtk mouse coordinates,
    ///    MacOS/Wpf VisibleRect quirks).
    /// </summary>
    public class ScrollablePanel : Scrollable, IScrollableContainer
    {
        // ---------------------------------------------------------------------------
        // Contract registry (cross-implementation; keep in sync across GKv2/GKv3/GKvX).
        // Target: identical composition of public/protected members on all variants;
        // platform glue is documented here, not unified.
        //
        // Common contract (all variants):
        //   consts: SmallChange, LargeChange;
        //   props: CanvasRectangle, ClientRectangle, Font, HScroll, VScroll,
        //     ImageViewport, Viewport, VirtualCanvas, MouseOffset, TextColor;
        //   protected: CenteredImage, ImageRect, SetImageSize(ExtSize, noRedraw),
        //     AdjustScroll, UpdateScrollPosition, InvalidateContent,
        //     GetImageRelativeLocation(mpt, buttons), GetControlRelativeLocation(mpt, buttons);
        // shared math: ScrollableMath.ComputePlacement (GKCore.Design).
        //
        // Variant specifics (v3):
        //   ClientRectangle    - own prop here and on vX (platform rect type);
        //                        on v2 - base Control.ClientRectangle;
        //   CanvasRectangle    - here and on vX; on v2 (VirtualCanvas == true) = ClientRectangle;
        //   TextColor          - here, on v2 and on vX;
        //   Font/OnFontChanged - real here; v2 - base Control.Font/Control.OnFontChanged;
        //                        vX - stub (the value is stored but not applied);
        //   CreateGraphics     - shim here (SVG export only); v2 - base Control.CreateGraphics;
        //                        vX - stub, returns null;
        //   paint hook         - OnPaint(PaintEventArgs) here; vX - OnDraw(ICanvas, RectF);
        //                        v2 - none (derivatives override Panel.OnPaint);
        //   input plumbing     - Eto virtuals here (OnMouseDown/OnMouseWheel; the
        //                        derivatives override OnMouseDoubleClick etc.); v2 - the
        //                        WinForms virtuals on the derivatives; vX - centralized
        //                        own MouseEventArgs/ZoomEventArgs, touch pipeline,
        //                        manual double-tap (OnMouseDoubleClick) and pinch (OnZoom);
        //   keyboard           - KeyDownHandler/KeyUpHandler here (the touch platform
        //                        has none);
        //   viewport feeders   - here: OnShown/OnSizeChanged/OnScroll;
        //                        vX: SizeChanged/Scrolled handlers; v2: OnScroll.
        // ---------------------------------------------------------------------------

        #region Contract constants

        public const int SmallChange = 1;
        public const int LargeChange = 10;

        #endregion

        #region Internal state (viewport / image geometry)

        private readonly Drawable fCanvas;
        private bool fCenteredImage;
        private Font fFont;
        private bool fHasHScroll;
        private bool fHasVScroll;
        private Size fImageSize;
        private Rectangle fImageRect;
        private ExtRect fImageViewport;
        private int fMouseOffsetX, fMouseOffsetY;
        private Color fTextColor;
        private ExtRect fViewport;

        #endregion

        #region Contract: properties

        /// <summary>
        /// Gets the bounds of the inner canvas in control coordinates.
        /// </summary>
        public Rectangle CanvasRectangle
        {
            get { return fCanvas.Bounds; }
        }

        /// <summary>
        /// Gets or sets a value indicating whether the virtual image is centered
        /// when it fits into the viewport.
        /// </summary>
        protected bool CenteredImage
        {
            get { return fCenteredImage; }
            set { fCenteredImage = value; }
        }

        /// <summary>
        /// Gets the rectangle that represents the client area of the control.
        /// </summary>
        public Rectangle ClientRectangle
        {
            get {
                var clientSize = base.ClientSize;
                return new Rectangle(0, 0, clientSize.Width, clientSize.Height);
            }
        }

        /// <summary>
        /// Gets or sets the font used by inherited components for text drawing.
        /// </summary>
        public Font Font
        {
            get { return fFont; }
            set {
                if (fFont != value) {
                    fFont = value;
                    OnFontChanged(EventArgs.Empty);
                }
            }
        }

        /// <summary>
        /// Gets the display rectangle of the virtual image inside the control
        /// (computed by UpdateProperties, taking centering into account).
        /// </summary>
        protected Rectangle ImageRect
        {
            get { return fImageRect; }
        }

        /// <summary>
        /// Gets the part of the virtual image visible in the viewport,
        /// in image (content) coordinates.
        /// </summary>
        public ExtRect ImageViewport
        {
            get { return fImageViewport; }
        }

        /// <summary>
        /// Gets the scroll offset compensation used for mouse coordinate mapping
        /// (see GetImageRelativeLocation).
        /// </summary>
        public Point MouseOffset
        {
            get {
                return new Point(fMouseOffsetX, fMouseOffsetY);
            }
        }

        /// <summary>
        /// Gets a value indicating whether the virtual image is wider than the viewport.
        /// </summary>
        public bool HScroll
        {
            get { return fHasHScroll; }
        }

        /// <summary>
        /// Gets a value indicating whether the virtual image is taller than the viewport.
        /// </summary>
        public bool VScroll
        {
            get { return fHasVScroll; }
        }

        /// <summary>
        /// Gets or sets the default color for text drawing of inherited components.
        /// </summary>
        public Color TextColor
        {
            get { return fTextColor; }
            set { fTextColor = value; }
        }

        /// <summary>
        /// The rectangle that is visible to the user.
        /// </summary>
        public ExtRect Viewport
        {
            get { return fViewport; }
        }

        /// <summary>
        /// Always false: this implementation uses a real nested canvas sized to the content.
        /// </summary>
        public bool VirtualCanvas
        {
            get { return false; }
        }

        #endregion

        #region Initialization

        public ScrollablePanel()
        {
            base.ExpandContentHeight = true;
            base.ExpandContentWidth = true;
            base.Padding = new Padding(0);

            fCanvas = new Drawable();
            fCanvas.Paint += PaintHandler;
            fCanvas.KeyDown += KeyDownHandler;
            fCanvas.KeyUp += KeyUpHandler;
            fCanvas.CanFocus = true;
            Content = fCanvas;

            fFont = SystemFonts.Label();
            fTextColor = SystemColors.ControlText;

            SetImageSize(new ExtSize(100, 100), false);
        }

        private void KeyDownHandler(object sender, KeyEventArgs e)
        {
            OnKeyDown(e);
        }

        private void KeyUpHandler(object sender, KeyEventArgs e)
        {
            OnKeyUp(e);
        }

        #endregion

        #region Viewport tracking

        protected override void OnShown(EventArgs e)
        {
            UpdateViewport();
            base.OnShown(e);
        }

        protected override void OnSizeChanged(EventArgs e)
        {
            UpdateViewport();
            base.OnSizeChanged(e);
        }

        protected override void OnScroll(ScrollEventArgs e)
        {
            if (UpdateViewport())
                fCanvas.Invalidate();
            base.OnScroll(e);
        }

        private bool UpdateViewport()
        {
            try {
                if (Loaded) {
                    fViewport = UIHelper.Rt2Rt(VisibleRect);
                    UpdateProperties();
                    return true;
                }
                return false;
            } catch (Exception ex) {
                Logger.WriteError("ScrollablePanel.UpdateProperties()", ex);
                return false;
            }
        }

        /// <summary>
        /// Recomputes the internal geometry from the current viewport:
        /// scroll flags (fHasHScroll/fHasVScroll), the display rectangle of the
        /// virtual image (fImageRect), its visible part (fImageViewport) and the
        /// mouse offset compensation (fMouseOffsetX/fMouseOffsetY).
        /// The math is shared across all variants via ScrollableMath (GKCore).
        /// </summary>
        private void UpdateProperties()
        {
            var placement = ScrollableMath.ComputePlacement(fViewport, fImageSize.Width, fImageSize.Height, fCenteredImage);

            fHasHScroll = placement.HasHScroll;
            fHasVScroll = placement.HasVScroll;
            fImageRect = new Rectangle(placement.ImageRect.Left, placement.ImageRect.Top, placement.ImageRect.Width, placement.ImageRect.Height);
            fImageViewport = placement.ImageViewport;
            fMouseOffsetX = placement.MouseOffsetX;
            fMouseOffsetY = placement.MouseOffsetY;
        }

        #endregion

        #region Scroll API (protected contract)

        /// <summary>
        /// Updates the scroll position.
        /// </summary>
        /// <param name="posX">The X position.</param>
        /// <param name="posY">The Y position.</param>
        protected void UpdateScrollPosition(int posX, int posY)
        {
            ScrollPosition = new Point(posX, posY);
        }

        /// <summary>
        /// Adjusts the scroll.
        /// </summary>
        /// <param name="dx">The X shift.</param>
        /// <param name="dy">The Y shift.</param>
        protected void AdjustScroll(int dx, int dy)
        {
            Point curScroll = base.ScrollPosition;
            UpdateScrollPosition(curScroll.X + dx, curScroll.Y + dy);
        }

        /// <summary>
        /// Sets the sizes of canvas.
        /// </summary>
        /// <param name="imageSize">The size of canvas.</param>
        /// <param name="noRedraw">Flag of the need to redraw.</param>
        /// <remarks>
        /// Invariant: the inner canvas is never smaller than the viewport
        /// (a zero-sized platform canvas would never receive paint passes);
        /// the same invariant is used by ScrollableCanvasView (GKvX).
        /// </remarks>
        protected void SetImageSize(ExtSize imageSize, bool noRedraw = false)
        {
            if (!imageSize.IsEmpty && (fImageSize.Width != imageSize.Width || fImageSize.Height != imageSize.Height)) {
                fImageSize = new Size(imageSize.Width, imageSize.Height);

                var clientSize = fViewport;
                int canvWidth = Math.Max(imageSize.Width, clientSize.Width);
                int canvHeight = Math.Max(imageSize.Height, clientSize.Height);
                fCanvas.Size = new Size(canvWidth, canvHeight);

                base.UpdateScrollSizes();
                UpdateProperties();
            }

            if (!noRedraw) Invalidate();
        }

        #endregion

        #region Coordinate mapping (protected contract)

        /// <summary>
        /// Maps the event location to the image (content) coordinate space.
        /// </summary>
        /// <param name="mpt">The event location.</param>
        /// <param name="buttons">True if any mouse button is pressed.</param>
        /// <remarks>
        /// In Eto/Gtk, mouse events coming to Scrollable handlers have coordinates
        /// with the origin of the Scrollable control if no key is pressed and
        /// with the origin of the nested Canvas if any key is pressed.
        /// </remarks>
        protected Point GetImageRelativeLocation(PointF mpt, bool buttons)
        {
            Point pt;
            if (RuntimeInformation.IsOSPlatform(OSPlatform.Linux) && buttons) {
                int aX = (int)mpt.X - fImageViewport.Left;
                int aY = (int)mpt.Y - fImageViewport.Top;

                pt = new Point(aX, aY);
            } else {
                // the event coordinates are relative to the control (the
                // viewport); fMouseOffset carries the scroll offset, so the
                // result is the content (canvas) coordinate
                pt = new Point((int)mpt.X + fMouseOffsetX, (int)mpt.Y + fMouseOffsetY);
            }

            return pt;
        }

        /// <summary>
        /// Maps the event location to the control coordinate space.
        /// </summary>
        /// <param name="mpt">The event location.</param>
        /// <param name="buttons">True if any mouse button is pressed.</param>
        /// <remarks>
        /// In Eto/Gtk, mouse events coming to Scrollable handlers have coordinates
        /// with the origin of the Scrollable control if no key is pressed and
        /// with the origin of the nested Canvas if any key is pressed.
        /// </remarks>
        protected PointF GetControlRelativeLocation(PointF mpt, bool buttons)
        {
            PointF pt;
            if (RuntimeInformation.IsOSPlatform(OSPlatform.Linux) && buttons) {
                int aX = (int)mpt.X - ((!fHasHScroll) ? 0 : fMouseOffsetX);
                int aY = (int)mpt.Y - ((!fHasVScroll) ? 0 : fMouseOffsetY);

                pt = new PointF(aX, aY);
            } else {
                pt = new PointF(mpt.X, mpt.Y);
            }

            return pt;
        }

        #endregion

        #region Painting (protected contract)

        /// <summary>
        /// Paint hook for inherited components; called on each repaint
        /// of the inner canvas.
        /// </summary>
        protected virtual void OnPaint(PaintEventArgs e)
        {
        }

        private void PaintHandler(object sender, PaintEventArgs e)
        {
            OnPaint(e);

            // Diagnostics of viewport/image geometry (DEBUG_VIEWPORT only)
#if DEBUG_VIEWPORT
            var gfx = e.Graphics;
            using (var pen = new Pen(Colors.Red, 1.0f)) {
                gfx.DrawRectangle(pen, new Rectangle(fImageViewport.Left, fImageViewport.Top, fImageSize.Width - 1, fImageSize.Height - 1));
            }
            using (var pen = new Pen(Colors.Blue, 1.0f)) {
                gfx.DrawRectangle(pen, new Rectangle(fViewport.Left, fViewport.Top, fViewport.Width - 1, fViewport.Height - 1));
            }
            using (var brush = new SolidBrush(Colors.Fuchsia)) {
                Point center = fImageRect.Center;
                gfx.FillRectangle(brush, new Rectangle(center.X - 3, center.Y - 3, 6, 6));
            }
#endif
        }

        /// <summary>
        /// Forces the repaint of the inner canvas.
        /// </summary>
        protected void InvalidateContent()
        {
            fCanvas.Invalidate();
        }

        #endregion

        #region Platform glue (Eto)

        /// <summary>
        /// Raises the font change notification for inherited components (see Font).
        /// </summary>
        protected virtual void OnFontChanged(EventArgs e)
        {
        }

        /// <summary>
        /// Unsupported in Wpf and maybe in other platforms (exclude WinForms), don't use;
        /// required only for the SVG export in CustomChart on supported platforms.
        /// </summary>
        public Graphics CreateGraphics()
        {
            if (fCanvas.SupportsCreateGraphics) {
                return fCanvas.CreateGraphics();
            } else {
                return null;
            }
        }

        protected override void OnMouseDown(MouseEventArgs e)
        {
            if (!HasFocus) {
                Focus();
            }

            e.Handled = true;
            base.OnMouseDown(e);
        }

        protected override void OnMouseWheel(MouseEventArgs e)
        {
            int delta = -(int)(e.Delta.Height * 120.0f);

            if (Keys.None == e.Modifiers) {
                AdjustScroll(0, delta);
            } else if (Keys.Shift == e.Modifiers) {
                AdjustScroll(delta, 0);
            }

            e.Handled = true;
            base.OnMouseWheel(e);
        }

        #endregion
    }
}
