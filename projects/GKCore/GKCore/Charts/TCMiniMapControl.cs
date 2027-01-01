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
using GKCore.Design.Graphics;
using GKCore.Locales;
using GKCore.Options;

namespace GKCore.Charts
{
    /// <summary>
    /// Non-windowed mini-map control of the tree chart: a schematic overview of
    /// the whole diagram (person cards as colored rectangles, without text and
    /// portraits) with the indicator of the visible area. A click or drag on the
    /// mini-map centers the viewport on the corresponding point of the diagram.
    /// The control is shown only when the diagram does not fit the viewport and
    /// the `TreeChartOptions.MiniMap` option is enabled; on mobile platforms the
    /// control is always hidden.
    /// </summary>
    public sealed class TCMiniMapControl : ITreeControl
    {
        /* Padding for this control within the owner client area. */
        private const int PADDING_X = 10;
        private const int PADDING_Y = 10;
        /* The overview is fit into this max box. */
        private const int MAX_WIDTH = 400;
        private const int MAX_HEIGHT = 300;
        /* Upper bound of the aspect distortion: when the diagram aspect is
         * more extreme than the box aspect, the shorter side is stretched
         * up to this factor over its proportional size, keeping the
         * overview usable for navigation. */
        private const float DISTORTION_LIMIT = 1.0f;
        /* Translucency of the visible area veil (0 = opaque, 1 = transparent). */
        private const float VEIL_TRANSLUCENT = 0.75f;

        /* Internal switch of the corner for the acceptance period
         * (false = bottom-right); may become an option later. */
        private static bool fBottomLeft = true;

        private readonly Dictionary<int, IBrush> fBrushCache;

        private IPen fBorderPen;
        private IPen fDeadPen;
        private IPen fFramePen;
        private float fScaleX;
        private float fScaleY;

        #region Public properties

        public override bool ExternalHandles
        {
            get { return true; }
        }

        public override string Tip
        {
            get { return LangMan.LS(LSID.MiniMap); }
        }

        public override int Width
        {
            get { return MAX_WIDTH; }
        }

        public override int Height
        {
            get { return MAX_HEIGHT; }
        }

        #endregion

        public TCMiniMapControl(ITreeChart chart) : base(chart)
        {
            fBrushCache = new Dictionary<int, IBrush>();
            fScaleX = 0.0f;
            fScaleY = 0.0f;
        }

        protected override void Dispose(bool disposing)
        {
            if (disposing) {
                foreach (var kvp in fBrushCache) {
                    kvp.Value.Dispose();
                }
                fBrushCache.Clear();

                if (fBorderPen != null) fBorderPen.Dispose();
                if (fDeadPen != null) fDeadPen.Dispose();
                if (fFramePen != null) fFramePen.Dispose();
            }
            base.Dispose(disposing);
        }

        private static void GetContentScales(int imageWidth, int imageHeight, out float scaleX, out float scaleY)
        {
            if (imageWidth < 1 || imageHeight < 1) {
                scaleX = 0.0f;
                scaleY = 0.0f;
                return;
            }

            float mx = (float)MAX_WIDTH / imageWidth;
            float my = (float)MAX_HEIGHT / imageHeight;
            float scale = Math.Min(mx, my);
            scale = Math.Min(scale, 1.0f); // no magnification

            // each axis fits its max box side; the shorter side may stretch
            // up to DISTORTION_LIMIT times over the proportional size
            scaleX = Math.Min(mx, scale * DISTORTION_LIMIT);
            scaleY = Math.Min(my, scale * DISTORTION_LIMIT);
        }

        public override void UpdateState()
        {
            UpdateView();
        }

        public override void UpdateView()
        {
            ExtSize imageSize = fChart.GetImageSize();
            ExtRect cr = fChart.GetClientRect();

            // the mini-map is shown only when enabled by the option, not on
            // mobile platforms, and the diagram does not fit the viewport;
            // this check runs on every UpdateView (resize/scroll included),
            // so the visibility is never stale
            bool visible = (fChart.Options != null) && fChart.Options.MiniMap
                && !AppHost.Instance.HasFeatureSupport(Feature.Mobile)
                && ((imageSize.Width > cr.GetWidth()) || (imageSize.Height > cr.GetHeight()));

            Visible = visible;

            if (!visible) {
                // the empty rect excludes the hidden mini-map from the
                // hit-testing of the chart controls (TreeControlsList.Contains
                // does not check Visible, and the hover machine would reveal it)
                fScaleX = 0.0f;
                fScaleY = 0.0f;
                fDestRect = ExtRect.CreateBounds(0, 0, 0, 0);
                return;
            }

            GetContentScales(imageSize.Width, imageSize.Height, out fScaleX, out fScaleY);

            int width = (int)(imageSize.Width * fScaleX);
            int height = (int)(imageSize.Height * fScaleY);

            int left = fBottomLeft ? cr.Left + PADDING_X : cr.Right - (PADDING_X + width);
            int top = cr.Bottom - (PADDING_Y + height);
            fDestRect = ExtRect.CreateBounds(left, top, width, height);
        }

        private IBrush GetBrush(ChartRenderer gfx, TreeChartPerson person)
        {
            // the common fill color is used even for dead persons: a solid black
            // fill is too heavy for the overview, the dead are marked with the
            // black edge lines instead (see Draw)
            IColor color = person.GetFillColor(false);
            int argb = color.ToArgb();

            IBrush brush;
            if (!fBrushCache.TryGetValue(argb, out brush)) {
                brush = gfx.CreateBrush(color);
                fBrushCache.Add(argb, brush);
            }
            return brush;
        }

        public override void Draw(ChartRenderer gfx)
        {
            if (gfx == null || !fVisible) return;

            float scaleX = fScaleX;
            float scaleY = fScaleY;
            if (scaleX <= 0.0f || scaleY <= 0.0f) return;

            var drawOrigin = fChart.GetDrawOrigin();
            var drawRect = fDestRect;
            drawRect.Offset(drawOrigin.X, drawOrigin.Y);

            TreeChartModel model = fChart.Model;

            var persons = model.Persons;
            int num = persons.Count;
            for (int i = 0; i < num; i++) {
                TreeChartPerson person = persons[i];
                if (!person.IsVisible) continue;

                ExtRect rt = person.Rect;
                int mx = drawRect.Left + (int)(rt.Left * scaleX);
                int my = drawRect.Top + (int)(rt.Top * scaleY);
                int mw = (int)(rt.GetWidth() * scaleX);
                int mh = (int)(rt.GetHeight() * scaleY);
                if (mw < 1) mw = 1;
                if (mh < 1) mh = 1;

                IBrush brush = GetBrush(gfx, person);
                gfx.FillRectangle(brush, mx, my, mw, mh);

                // dead persons are marked with the black left and top edge lines
                if (person.HasFlag(PersonFlag.pfIsDead)) {
                    if (fDeadPen == null) {
                        fDeadPen = gfx.CreatePen(ChartRenderer.GetColor(GKColors.Black), 1.0f);
                    }
                    gfx.DrawLine(fDeadPen, mx, my, mx, my + mh - 1);
                    gfx.DrawLine(fDeadPen, mx, my, mx + mw - 1, my);
                }
            }

            // the satellite fragments of the atlas composition: the same
            // person cards shifted by their placements (the plain mode has
            // no fragments and keeps the old view)
            TreeFragmentSet fragmentSet = fChart.FragmentSet;
            if (fragmentSet != null && fragmentSet.HasFragments) {
                int numF = fragmentSet.Fragments.Count;
                for (int i = 0; i < numF; i++) {
                    FragmentView view = fragmentSet.Fragments[i];

                    var fragPersons = view.Model.Persons;
                    int num2 = fragPersons.Count;
                    for (int j = 0; j < num2; j++) {
                        TreeChartPerson person = fragPersons[j];
                        if (!person.IsVisible) continue;

                        ExtRect rt = person.Rect.GetOffset(view.Placement.Left, view.Placement.Top);
                        int mx = drawRect.Left + (int)(rt.Left * scaleX);
                        int my = drawRect.Top + (int)(rt.Top * scaleY);
                        int mw = (int)(rt.GetWidth() * scaleX);
                        int mh = (int)(rt.GetHeight() * scaleY);
                        if (mw < 1) mw = 1;
                        if (mh < 1) mh = 1;

                        IBrush brush = GetBrush(gfx, person);
                        gfx.FillRectangle(brush, mx, my, mw, mh);
                    }
                }

                // the bridge lines (thin, the frame color of the mini-map)
                if (fBorderPen == null) {
                    fBorderPen = gfx.CreatePen(ChartRenderer.GetColor(GKColors.DarkGray), 1.0f);
                }
                int numB = fragmentSet.Bridges.Count;
                for (int i = 0; i < numB; i++) {
                    FragmentLine line = fragmentSet.Bridges[i];
                    var segments = line.Segments;
                    int num3 = segments.Count;
                    for (int j = 0; j < num3; j++) {
                        LineHandle seg = segments[j];
                        int x1 = drawRect.Left + (int)(seg.X1 * scaleX);
                        int y1 = drawRect.Top + (int)(seg.Y1 * scaleY);
                        int x2 = drawRect.Left + (int)(seg.X2 * scaleX);
                        int y2 = drawRect.Top + (int)(seg.Y2 * scaleY);
                        gfx.DrawLine(fBorderPen, x1, y1, x2, y2);
                    }
                }
            }

            // the indicator of the visible area (VisibleArea is model coordinates,
            // kept current by PrepareDraw of the same paint pass); it is always
            // clamped to the diagram bounds — when the viewport is larger than
            // the diagram (the centered tree), VisibleArea extends beyond it
            ExtSize imageSize = fChart.GetImageSize();
            ExtRect va = model.VisibleArea;
            int vaLeft = Math.Max(va.Left, 0);
            int vaTop = Math.Max(va.Top, 0);
            int vaRight = Math.Min(va.Right, imageSize.Width - 1);
            int vaBottom = Math.Min(va.Bottom, imageSize.Height - 1);

            int vx = drawRect.Left + (int)(vaLeft * scaleX);
            int vy = drawRect.Top + (int)(vaTop * scaleY);
            int vw = (int)((vaRight - vaLeft + 1) * scaleX);
            int vh = (int)((vaBottom - vaTop + 1) * scaleY);

            gfx.SetTranslucent(VEIL_TRANSLUCENT);
            gfx.DrawRectangle(null, ChartRenderer.GetColor(GKColors.White), vx, vy, vw, vh);
            gfx.SetTranslucent(0.0f);

            if (fFramePen == null) {
                fFramePen = gfx.CreatePen(ChartRenderer.GetColor(GKColors.DimGray), 1.0f);
            }
            gfx.DrawRectangle(fFramePen, null, vx, vy, vw, vh);

            // the dim border of the mini-map itself, separating it visually
            // from the diagram
            if (fBorderPen == null) {
                fBorderPen = gfx.CreatePen(ChartRenderer.GetColor(GKColors.DarkGray), 1.0f);
            }
            gfx.DrawRectangle(fBorderPen, null, drawRect.Left, drawRect.Top, drawRect.GetWidth(), drawRect.GetHeight());
        }

        private void MoveViewportCenter(int x, int y)
        {
            if (fScaleX <= 0.0f || fScaleY <= 0.0f || fDestRect.IsEmpty()) return;

            int mx = (int)((x - fDestRect.Left) / fScaleX);
            int my = (int)((y - fDestRect.Top) / fScaleY);
            fChart.SetViewportCenter(mx, my);
        }

        public override void MouseDown(int x, int y)
        {
            fMouseCaptured = Contains(x, y);
            if (fMouseCaptured) {
                MoveViewportCenter(x, y);
            }
        }

        public override void MouseMove(int x, int y)
        {
            if (!fMouseCaptured) return;

            MoveViewportCenter(x, y);
        }

        public override void MouseUp(int x, int y)
        {
            fMouseCaptured = false;
        }
    }
}
