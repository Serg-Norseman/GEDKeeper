/*
 *  GEDKeeper, the personal genealogical database editor.
 *  Copyright (C) 2009-2026 by Sergey V. Zhdanovskih.
 *
 *  Licensed under the GNU General Public License (GPL) v3.
 *  See LICENSE file in the project root for full license information.
 */

using System;
using BSLib;
using GKCore.Design;
using Microsoft.Maui;
using Microsoft.Maui.Controls;
using Microsoft.Maui.Graphics;
using Font = Microsoft.Maui.Graphics.Font;

namespace GKUI.Components
{
    /// <summary>
    /// Neutral mouse button indicator (the platform-agnostic replacement
    /// of the former SKMouseButton in the touch pipeline).
    /// </summary>
    public enum GKMouseButton
    {
        Unknown,
        Left,
        Right
    }


    /// <summary>
    /// Touch event arguments mapped from the native GraphicsView interaction
    /// pipeline; the platform-specific counterpart of the mouse events of
    /// the desktop variants.
    /// </summary>
    public class MouseEventArgs : EventArgs
    {
        public GKMouseButton Buttons { get; private set; }

        public Point Location { get; private set; }

        public bool Handled { get; set; }

        public float Pressure { get; private set; }

        public int Delta { get; private set; }

        public MouseEventArgs(GKMouseButton buttons, Point location, int delta = 0, float pressure = 1f)
        {
            Buttons = buttons;
            Location = location;
            Delta = delta;
            Pressure = pressure;
        }
    }


    /// <summary>
    /// Pinch zoom event arguments (consumed by TreeChartBox).
    /// </summary>
    public class ZoomEventArgs : EventArgs
    {
        public float Scale { get; } = 1.0f;

        public Point ScaleOrigin { get; }

        public ZoomEventArgs(float scale, Point origin)
        {
            Scale = scale;
            ScaleOrigin = origin;
        }
    }


    /// <summary>
    /// Base scrollable canvas panel for the chart components (CustomChart) and ImageBox.
    /// The public interface must stay identical across all variants
    /// (GKv2/GKv3/GKvX): any divergence here breaks the components on other platforms.
    ///
    /// MAUI implementation: the ScrollView base (scroll engine) + the nested
    /// GraphicsView (the real painting surface, VirtualCanvas == false) on the
    /// native ICanvas drawing stack, its size is always max(imageSize, viewport)
    /// - see UpdateCanvasSize. Touch events are mapped from the GraphicsView
    /// interaction pipeline into the own MouseEventArgs pipeline. HyperView
    /// shares this host (merged with the former ScrollableCanvasView).
    /// See the contract registry below.
    /// </summary>
    public class ScrollablePanel : ScrollView, IScrollableContainer, IDrawable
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
        // Variant specifics (vX):
        //   ClientRectangle/CanvasRectangle - own props here (platform Rect type);
        //   TextColor - Maui Graphics Color;
        //   Font/OnFontChanged - stub: the value is stored but not applied;
        //   CreateGraphics - stub, returns null (no SVG export path here;
        //     v2 - base Control.CreateGraphics, v3 - the shim);
        //   paint hook - OnDraw(ICanvas, RectF), the Draw() of the nested
        //     GraphicsView's IDrawable (was OnPaint(SKPaintSurfaceEventArgs) in
        //     the Skia era);
        //   input plumbing - own MouseEventArgs/ZoomEventArgs (neutral
        //     GKMouseButton), the GraphicsView interaction pipeline
        //     (Start/Drag/End/CancelInteraction -> OnMouseDown/Move/Up);
        //     the double-tap and pinch are tracked MANUALLY in the pipeline
        //     (double-tap -> OnMouseDoubleClick, pinch -> OnZoom, consumed
        //     by TreeChartBox) - GestureRecognizers must never be attached
        //     to the canvas (on Android they install the View.Touch listener
        //     whose detectors consume the events before the GraphicsView's
        //     OnTouchEvent - all the interactions die);
        //     the interactions have no "Handled" - the native scroll of the
        //     base ScrollView is never suppressed (a deviation from the Skia
        //     era, accepted on the wave 4.2);
        //   OnMouseWheel - virtual, not wired (no wheel events on the touch
        //     platform; the wheel scrolls the ScrollView natively);
        //   viewport feeders - SizeChanged/Scrolled handlers;
        //   GetImageRelativeLocation/GetControlRelativeLocation - pass-throughs:
        //     touch coordinates are already content-relative;
        //   keyboard handling - none (touch platform; desktop variants process keys
        //     in the derivatives);
        //   SetImageSize - the scrollbars are driven by the MAUI layout of the
        //     requested canvas sizes (no analog of UpdateScrollSizes here).
        // ---------------------------------------------------------------------------

        #region Contract constants

        public const int SmallChange = 1;
        public const int LargeChange = 10;

        #endregion

        #region Internal state (viewport / image geometry)

        private readonly GraphicsView fCanvas;
        private bool fCenteredImage;
        private Font fFont;
        private bool fHasHScroll;
        private bool fHasVScroll;
        private ExtSize fImageSize;
        private Rect fImageRect;
        private ExtRect fImageViewport;
        private int fMouseOffsetX, fMouseOffsetY;
        private Color fTextColor;
        private ExtRect fViewport;

        #endregion

        #region Contract: properties

        /// <summary>
        /// Gets the bounds of the inner canvas in control coordinates.
        /// </summary>
        public Rect CanvasRectangle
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
        public Rect ClientRectangle
        {
            get {
                // the visible area of the ScrollView (the overlay scrollbars on
                // mobile do not consume space; ContentSize is the size of the
                // content, not the viewport)
                return new Rect(0, 0, base.Width, base.Height);
            }
        }

        /// <summary>
        /// Stub for the contract parity: the value is stored but not applied
        /// (MAUI has no simple font for the canvas drawing).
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
        protected Rect ImageRect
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
            base.Padding = new Thickness(0);

            fCanvas = new GraphicsView() {
                // the configuration is proven by the former ScrollableCanvasView:
                // the canvas is positioned at the start and sized by request
                // (always max(imageSize, viewport) - see UpdateCanvasSize); the
                // centering of a smaller image is done by the placement math
                // (CenteredImage), not by the layout alignment
                HorizontalOptions = LayoutOptions.Start,
                VerticalOptions = LayoutOptions.Start,
                WidthRequest = 100,
                HeightRequest = 100,
                Drawable = this
            };
            Content = fCanvas;

            // touch pipeline: the GraphicsView interaction events. IMPORTANT:
            // no GestureRecognizers may be attached to the canvas - on Android
            // they install the platform View.Touch listener, its detectors
            // consume the motion events and the OnTouchEvent of the
            // PlatformTouchGraphicsView (the source of the interaction events)
            // is never called (the GesturePlatformManager.Android behavior that
            // killed all the clicks on the wave 4.2 first attempt). The
            // double-tap and pinch are tracked manually in the pipeline.
            fCanvas.StartInteraction += OnStartInteraction;
            fCanvas.DragInteraction += OnDragInteraction;
            fCanvas.EndInteraction += OnEndInteraction;
            fCanvas.CancelInteraction += OnCancelInteraction;

            base.Orientation = ScrollOrientation.Both;
            base.SizeChanged += OnSizeChanged;
            base.Scrolled += OnScroll;

            fFont = Font.Default;
            fTextColor = Colors.Black;

            SetImageSize(new ExtSize(100, 100), false);
        }

        #endregion

        #region Viewport tracking

        private void OnSizeChanged(object sender, EventArgs e)
        {
            if (Width > 0 && Height > 0) {
                fViewport = new ExtRect((int)ScrollX, (int)ScrollY, (int)Width, (int)Height);
                // the derivatives' OnSizeAllocated runs before the SizeChanged
                // event and calls SetImageSize with the stale viewport - re-clamp
                // the canvas here with the fresh size
                UpdateCanvasSize();
                UpdateProperties();
                // the draw pass after the canvas resize (the parity of the
                // former ScrollableCanvasView.OnSizeChanged)
                InvalidateContent();
            }
        }

        private void OnScroll(object sender, ScrolledEventArgs e)
        {
            fViewport = new ExtRect((int)ScrollX, (int)ScrollY, (int)Width, (int)Height);
            UpdateProperties();
            fCanvas.Invalidate();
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
            fImageRect = new Rect(placement.ImageRect.Left, placement.ImageRect.Top, placement.ImageRect.Width, placement.ImageRect.Height);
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
            SetScrolledPosition(posX, posY);
        }

        /// <summary>
        /// Adjusts the scroll.
        /// </summary>
        /// <param name="dx">The X shift.</param>
        /// <param name="dy">The Y shift.</param>
        protected void AdjustScroll(int dx, int dy)
        {
            UpdateScrollPosition((int)ScrollX + dx, (int)ScrollY + dy);
        }

        /// <summary>
        /// Sets the sizes of canvas.
        /// </summary>
        /// <param name="imageSize">The size of canvas.</param>
        /// <param name="noRedraw">Flag of the need to redraw.</param>
        /// <remarks>
        /// Invariant: the inner canvas is never smaller than the viewport
        /// (a zero-sized platform canvas would never receive draw passes);
        /// the same invariant is used by the GraphicsView-based components
        /// (HyperView etc.). The scrollbars are driven by the MAUI layout of
        /// the requested canvas sizes (there is no analog of
        /// UpdateScrollSizes here).
        /// </remarks>
        protected void SetImageSize(ExtSize imageSize, bool noRedraw = false)
        {
            if (!imageSize.IsEmpty && (fImageSize.Width != imageSize.Width || fImageSize.Height != imageSize.Height)) {
                fImageSize = imageSize;

                UpdateCanvasSize();
                UpdateProperties();
            }

            if (!noRedraw) InvalidateContent();
        }

        /// <summary>
        /// Clamps the inner canvas to the invariant "the canvas is never smaller
        /// than the viewport" (a zero-sized platform canvas would never receive
        /// draw passes). SetImageSize usually runs before the first layout, when
        /// the viewport is still empty, so the clamp is refreshed on every
        /// viewport change (OnSizeChanged).
        /// </summary>
        private void UpdateCanvasSize()
        {
            int canvWidth = Math.Max(fImageSize.Width, fViewport.Width);
            int canvHeight = Math.Max(fImageSize.Height, fViewport.Height);
            fCanvas.WidthRequest = canvWidth;
            fCanvas.HeightRequest = canvHeight;
        }

        #endregion

        #region Coordinate mapping (protected contract)

        /// <summary>
        /// Maps the event location to the image (content) coordinate space;
        /// the pass-through: touch coordinates are already content-relative
        /// (the nested canvas spans the whole content area).
        /// </summary>
        /// <param name="mpt">The event location.</param>
        /// <param name="buttons">True if any touch/mouse button is pressed
        /// (kept for the signature parity with GKv2/GKv3).</param>
        protected Point GetImageRelativeLocation(Point mpt, bool buttons)
        {
            return mpt;
        }

        /// <summary>
        /// Maps the event location to the control coordinate space; the
        /// pass-through, same reason as in GetImageRelativeLocation.
        /// </summary>
        /// <param name="mpt">The event location.</param>
        /// <param name="buttons">True if any touch/mouse button is pressed
        /// (kept for the signature parity with GKv2/GKv3).</param>
        protected Point GetControlRelativeLocation(Point mpt, bool buttons)
        {
            return mpt;
        }

        #endregion

        #region Painting (protected contract)

        void IDrawable.Draw(ICanvas canvas, RectF dirtyRect)
        {
            OnDraw(canvas, dirtyRect);
        }

        /// <summary>
        /// Paint hook for inherited components; called on each repaint
        /// of the inner GraphicsView.
        /// </summary>
        protected virtual void OnDraw(ICanvas canvas, RectF dirtyRect)
        {
        }

        /// <summary>
        /// Forces the repaint of the inner canvas.
        /// </summary>
        protected void InvalidateContent()
        {
            fCanvas.Invalidate();
        }

        #endregion

        #region Touch input pipeline

        // the manual double-tap detection (the replacement for the former
        // TapGestureRecognizer(2); the values follow the Android defaults)
        private const int DoubleTapInterval = 400;   // ms (ViewConfiguration.doubleTapTimeout)
        private const float DoubleTapSlop = 24f;     // logical units

        private PointF fInteractionStartPoint;
        private int fLastTapTime;
        private PointF fLastTapPoint;
        private bool fPinchActive;
        private float fPinchStartDistance;

        protected virtual void OnMouseDoubleClick(EventArgs e)
        {
        }

        protected virtual void OnMouseDown(MouseEventArgs e)
        {
        }

        protected virtual void OnMouseUp(MouseEventArgs e)
        {
        }

        protected virtual void OnMouseMove(MouseEventArgs e)
        {
        }

        /// <summary>
        /// Not wired on the touch platform (no wheel events; the wheel scrolls
        /// the base ScrollView natively); kept for the contract parity with
        /// GKv2/GKv3.
        /// </summary>
        protected virtual void OnMouseWheel(MouseEventArgs e)
        {
        }

        private static Point GetTouchPoint(PointF pt)
        {
            return new Point(pt.X, pt.Y);
        }

        private static PointF[] GetTouchPoints(TouchEventArgs e)
        {
            return e.Touches ?? Array.Empty<PointF>();
        }

        private void OnStartInteraction(object sender, TouchEventArgs e)
        {
            var points = GetTouchPoints(e);

            if (points.Length >= 2) {
                // the second finger: the pinch begins
                fPinchActive = true;
                fPinchStartDistance = points[0].Distance(points[1]);
                return;
            }

            fInteractionStartPoint = (points.Length > 0) ? points[0] : PointF.Zero;

            if (!IsFocused) base.Focus();
            OnMouseDown(new MouseEventArgs(GKMouseButton.Left, GetTouchPoint(fInteractionStartPoint)));
        }

        private void OnDragInteraction(object sender, TouchEventArgs e)
        {
            var points = GetTouchPoints(e);

            if (fPinchActive) {
                if (points.Length >= 2 && fPinchStartDistance > 0.001f) {
                    // the cumulative pinch ratio since the gesture start;
                    // the consumer (TreeChartBox) composes it with its own
                    // scale (SetScale(scale * ratio))
                    float ratio = points[0].Distance(points[1]) / fPinchStartDistance;
                    var origin = new Point((points[0].X + points[1].X) / 2f, (points[0].Y + points[1].Y) / 2f);
                    OnZoom(new ZoomEventArgs(ratio, origin));
                }
                return;
            }

            OnMouseMove(new MouseEventArgs(GKMouseButton.Left, GetTouchPoint((points.Length > 0) ? points[0] : PointF.Zero)));
        }

        private void OnEndInteraction(object sender, TouchEventArgs e)
        {
            var points = GetTouchPoints(e);

            if (fPinchActive) {
                // the pinch is over when fewer than two fingers remain
                if (points.Length < 2) fPinchActive = false;
                return;
            }

            var endPoint = (points.Length > 0) ? points[0] : PointF.Zero;
            OnMouseUp(new MouseEventArgs(GKMouseButton.Left, GetTouchPoint(endPoint)));

            // the manual double-tap detection: a tap is a short touch without
            // a significant movement
            if (points.Length > 0 && fInteractionStartPoint.Distance(endPoint) <= DoubleTapSlop) {
                int now = Environment.TickCount;
                if (now - fLastTapTime <= DoubleTapInterval && fLastTapPoint.Distance(endPoint) <= DoubleTapSlop) {
                    fLastTapTime = 0;
                    OnMouseDoubleClick(EventArgs.Empty);
                } else {
                    fLastTapTime = now;
                    fLastTapPoint = endPoint;
                }
            }
        }

        private void OnCancelInteraction(object sender, EventArgs e)
        {
            fPinchActive = false;
            OnMouseUp(new MouseEventArgs(GKMouseButton.Unknown, new Point(-1, -1)));
        }

        internal virtual void OnZoom(ZoomEventArgs e)
        {
        }

        #endregion

        #region Platform glue (MAUI)

        /// <summary>
        /// The inner canvas view; gestures of inherited components can be
        /// attached to it directly (the coordinates of its pointers are
        /// content coordinates).
        /// </summary>
        protected GraphicsView CanvasView
        {
            get { return fCanvas; }
        }

        /// <summary>
        /// Stub for the contract parity: never called by the platform,
        /// see Font.
        /// </summary>
        protected virtual void OnFontChanged(EventArgs e)
        {
        }

        /// <summary>
        /// Stub for the contract parity, returns null: the drawing graphics
        /// capture is not supported on the MAUI canvas (v2 - base
        /// Control.CreateGraphics, v3 - the shim for the SVG export).
        /// </summary>
        public object CreateGraphics()
        {
            return null;
        }

        #endregion
    }
}
