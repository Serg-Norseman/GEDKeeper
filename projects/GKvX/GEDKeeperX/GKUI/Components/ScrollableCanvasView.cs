/*
 *  GEDKeeper, the personal genealogical database editor.
 *  Copyright (C) 2009-2026 by Sergey V. Zhdanovskih.
 *
 *  Licensed under the GNU General Public License (GPL) v3.
 *  See LICENSE file in the project root for full license information.
 */

using System;
using Microsoft.Maui;
using Microsoft.Maui.Controls;
using Microsoft.Maui.Graphics;

namespace GKUI.Components
{
    /// <summary>
    /// A scrollable virtual canvas on the native MAUI drawing stack
    /// (GraphicsView + ICanvas); the replacement for the Skia-based
    /// ScrollablePanel. The scrolling is provided by the base ScrollView,
    /// the drawing - by the inner GraphicsView in content coordinates.
    ///
    /// Subclasses override Draw and define the working area via
    /// SetImageSize. The canvas is never smaller than the viewport,
    /// otherwise a zero-sized platform view never receives draw passes and
    /// a subclass cannot bootstrap its layout from Draw.
    /// </summary>
    public abstract class ScrollableCanvasView : ScrollView, IDrawable
    {
        private readonly GraphicsView fCanvasView;

        protected ScrollableCanvasView()
        {
            Orientation = ScrollOrientation.Both;
            Padding = 0;

            fCanvasView = new GraphicsView() {
                HorizontalOptions = LayoutOptions.Start,
                VerticalOptions = LayoutOptions.Start,
                WidthRequest = 100,
                HeightRequest = 100,
                Drawable = this
            };
            Content = fCanvasView;

            SizeChanged += OnSizeChanged;
        }

        /// <summary>
        /// The inner canvas view; gestures can be attached to it directly.
        /// The coordinates of its pointers are content coordinates.
        /// </summary>
        protected GraphicsView CanvasView
        {
            get { return fCanvasView; }
        }

        /// <summary>
        /// Forces a new draw pass on the canvas.
        /// </summary>
        public void Invalidate()
        {
            fCanvasView.Invalidate();
        }

        /// <summary>
        /// Sets the size of the virtual canvas (in content coordinates);
        /// the values are never less than the viewport, so the canvas view
        /// always keeps a real size and receives draw passes.
        /// </summary>
        protected void SetImageSize(double width, double height)
        {
            double newWidth = Math.Max(width, Width - Padding.HorizontalThickness);
            double newHeight = Math.Max(height, Height - Padding.VerticalThickness);

            if (fCanvasView.WidthRequest != newWidth) fCanvasView.WidthRequest = newWidth;
            if (fCanvasView.HeightRequest != newHeight) fCanvasView.HeightRequest = newHeight;
        }

        protected virtual void OnSizeChanged(object sender, EventArgs e)
        {
            SetImageSize(fCanvasView.WidthRequest, fCanvasView.HeightRequest);
            Invalidate();
        }

        public abstract void Draw(ICanvas canvas, RectF dirtyRect);
    }
}
