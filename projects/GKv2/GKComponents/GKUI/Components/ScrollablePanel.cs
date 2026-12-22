/*
 *  GEDKeeper, the personal genealogical database editor.
 *  Copyright (C) 2009-2026 by Sergey V. Zhdanovskih.
 *
 *  Licensed under the GNU General Public License (GPL) v3.
 *  See LICENSE file in the project root for full license information.
 */

using System;
using System.Drawing;
using System.Windows.Forms;
using BSLib;
using GKCore.Design;

namespace GKUI.Components
{
    /// <summary>
    /// Base scrollable canvas panel for the chart components (CustomChart), HyperView
    /// and ImageBox. The public interface must stay identical across all variants
    /// (GKv2/GKv3/GKvX): any divergence here breaks the components on other platforms.
    ///
    /// WinForms implementation: there is no nested canvas, the content is drawn
    /// directly on the panel with AutoScrollPosition compensation in the derivatives
    /// (VirtualCanvas == true). See the contract registry below.
    /// </summary>
    public class ScrollablePanel : Panel, IScrollableContainer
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
        // Variant specifics (v2):
        //   HScroll/VScroll   - base ScrollableControl properties (scrollbar visibility);
        //     on v3/vX - own computed flags "the image is larger than the viewport";
        //   ClientRectangle   - base Control.ClientRectangle;
        //   CanvasRectangle   - equals ClientRectangle (VirtualCanvas == true);
        //   Font/OnFontChanged - base Control.Font/Control.OnFontChanged;
        //   CreateGraphics    - base Control.CreateGraphics;
        //   paint hook        - none here: derivatives override Panel.OnPaint directly
        //     (v3 - the OnPaint(PaintEventArgs) hook in ScrollablePanel;
        //     vX - OnDraw(ICanvas, RectF));
        //   input             - derivatives override the WinForms handlers directly
        //     (OnMouseDown/OnMouseWheel/OnMouseDoubleClick etc.); v3/vX have the
        //     centralized input plumbing in ScrollablePanel;
        //   SmallChange/LargeChange - consts for contract parity; the derivatives still
        //     use the SmallChange/LargeChange values of the native scrollbars;
        //   SetImageSize      - keeps AutoScrollMinSize = imageSize + Padding;
        //   GetClientRect(includePadding) - v2-only helper (the client area with or
        //     without the padding; v3/vX have no analog);
        //   GetImageRelativeLocation - buttons is ignored (WinForms has no Gtk origin switch);
        //   OnScroll          - ThumbTrack workaround is the platform glue.
        // ---------------------------------------------------------------------------

        #region Contract constants

        public const int SmallChange = 1;
        public const int LargeChange = 10;

        #endregion

        #region Internal state (viewport / image geometry)

        private bool fCenteredImage;
        private Size fImageSize;
        private Rectangle fImageRect;
        private ExtRect fImageViewport;
        private int fMouseOffsetX, fMouseOffsetY;
        private Color fTextColor;

        #endregion

        #region Contract: properties

        /// <summary>
        /// Gets the bounds of the canvas in control coordinates; with
        /// VirtualCanvas == true the canvas equals the client area.
        /// </summary>
        public Rectangle CanvasRectangle
        {
            get { return ClientRectangle; }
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
            get {
                var scrollPos = AutoScrollPosition;
                var clientSize = ClientSize;
                return ExtRect.CreateBounds(Math.Abs(scrollPos.X), Math.Abs(scrollPos.Y), clientSize.Width, clientSize.Height);
            }
        }

        /// <summary>
        /// Always true: this implementation has no nested canvas; the derivatives
        /// draw the content directly on the panel.
        /// </summary>
        public bool VirtualCanvas
        {
            get { return true; }
        }

        #endregion

        #region Initialization

        public ScrollablePanel()
        {
            AutoScroll = true;
            ResizeRedraw = true;

            fTextColor = SystemColors.ControlText;
        }

        #endregion

        #region Viewport tracking

        protected override void OnScroll(ScrollEventArgs e)
        {
            if (e.Type == ScrollEventType.ThumbTrack) {
                switch (e.ScrollOrientation) {
                    case ScrollOrientation.HorizontalScroll:
                        AutoScrollPosition = new Point(e.NewValue, -AutoScrollPosition.Y);
                        break;

                    case ScrollOrientation.VerticalScroll:
                        AutoScrollPosition = new Point(-AutoScrollPosition.X, e.NewValue);
                        break;
                }
            }

            UpdateProperties();

            base.OnScroll(e);
        }

        /// <summary>
        /// Recomputes the internal geometry from the current viewport:
        /// the display rectangle of the virtual image (fImageRect), its visible
        /// part (fImageViewport) and the mouse offset compensation
        /// (fMouseOffsetX/fMouseOffsetY).
        /// The math is shared across all variants via ScrollableMath (GKCore).
        /// </summary>
        private void UpdateProperties()
        {
            var viewport = this.Viewport;
            var placement = ScrollableMath.ComputePlacement(viewport, fImageSize.Width, fImageSize.Height, fCenteredImage);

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
            AutoScrollPosition = new Point(posX, posY);
        }

        /// <summary>
        /// Adjusts the scroll.
        /// </summary>
        /// <param name="dx">The X shift.</param>
        /// <param name="dy">The Y shift.</param>
        protected void AdjustScroll(int dx, int dy)
        {
            UpdateScrollPosition(HorizontalScroll.Value + dx, VerticalScroll.Value + dy);
        }

        /// <summary>
        /// Sets the sizes of canvas.
        /// </summary>
        /// <param name="imageSize">The size of canvas.</param>
        /// <param name="noRedraw">Flag of the need to redraw.</param>
        /// <remarks>
        /// Keeps AutoScrollMinSize = imageSize + Padding - the WinForms scrollbars
        /// are driven by these values; centering is done by the derivatives.
        /// </remarks>
        protected void SetImageSize(ExtSize imageSize, bool noRedraw = false)
        {
            if (AutoScroll && !imageSize.IsEmpty) {
                fImageSize = new Size(imageSize.Width, imageSize.Height);

                AutoScrollMinSize = new Size(imageSize.Width + Padding.Horizontal, imageSize.Height + Padding.Vertical);

                UpdateProperties();
            }

            if (!noRedraw) InvalidateContent();
        }

        #endregion

        #region Coordinate mapping (protected contract)

        /// <summary>
        /// Maps the event location to the image (content) coordinate space.
        /// </summary>
        /// <param name="mpt">The event location.</param>
        /// <param name="buttons">True if any mouse button is pressed; ignored
        /// on WinForms (no Gtk origin switch).</param>
        protected Point GetImageRelativeLocation(PointF mpt, bool buttons)
        {
            return new Point((int)mpt.X + Math.Abs(AutoScrollPosition.X), (int)mpt.Y + Math.Abs(AutoScrollPosition.Y));
        }

        /// <summary>
        /// Maps the event location to the control coordinate space; on WinForms
        /// the event coordinates are already control-relative.
        /// </summary>
        /// <param name="mpt">The event location.</param>
        /// <param name="buttons">True if any mouse button is pressed; ignored
        /// on WinForms (no Gtk origin switch).</param>
        protected PointF GetControlRelativeLocation(PointF mpt, bool buttons)
        {
            return mpt;
        }

        #endregion

        #region Platform glue (WinForms)

        /// <summary>
        /// Forces the repaint of the content.
        /// </summary>
        protected void InvalidateContent()
        {
            Invalidate();
        }

        /// <summary>
        /// Returns the client rectangle, optionally reduced by the padding.
        /// </summary>
        protected Rectangle GetClientRect(bool includePadding)
        {
            int left = 0;
            int top = 0;
            int width = ClientSize.Width;
            int height = ClientSize.Height;

            if (includePadding) {
                left += Padding.Left;
                top += Padding.Top;
                width -= Padding.Horizontal;
                height -= Padding.Vertical;
            }

            return new Rectangle(left, top, width, height);
        }

        protected override void OnMouseDown(MouseEventArgs e)
        {
            if (!Focused) {
                Focus();
            }

            base.OnMouseDown(e);
        }

        const int WM_HSCROLL = 0x0114;
        const int WM_VSCROLL = 0x0115;
        const int WM_MOUSEWHEEL = 0x020A;
        const int WM_MOUSEHWHEEL = 0x020E;
        const int WM_SETREDRAW = 0x000B;

        protected override void WndProc(ref Message m)
        {
            if (m.Msg == WM_HSCROLL || m.Msg == WM_VSCROLL || m.Msg == WM_MOUSEWHEEL || m.Msg == WM_MOUSEHWHEEL) {
                // WinForms scrolls the AutoScroll content with ScrollWindowEx: the
                // screen buffer is physically shifted by the scroll delta BEFORE
                // the queued partial repaint, so the permanently painted mini-map
                // floats by the delta. Lock the screen updates for the native
                // scroll processing — with the redraw lock the shift does not
                // reach the screen; then force a full synchronous repaint.
                Win32.SendMessage(Handle, WM_SETREDRAW, (IntPtr)0, IntPtr.Zero);
                try {
                    base.WndProc(ref m);
                } finally {
                    Win32.SendMessage(Handle, WM_SETREDRAW, (IntPtr)1, IntPtr.Zero);
                }

                Invalidate();
                Update();
            } else {
                base.WndProc(ref m);
            }
        }

        /// <summary>
        /// Performs the scroll-producing action with the screen updates locked
        /// (the ScrollWindowEx shift of the AutoScroll content does not reach
        /// the screen); a full synchronous repaint follows.
        /// </summary>
        protected void ScrollLocked(Action action)
        {
            Win32.SendMessage(Handle, WM_SETREDRAW, (IntPtr)0, IntPtr.Zero);
            try {
                action();
            } finally {
                Win32.SendMessage(Handle, WM_SETREDRAW, (IntPtr)1, IntPtr.Zero);
            }

            Invalidate();
            Update();
        }

        #endregion
    }
}
