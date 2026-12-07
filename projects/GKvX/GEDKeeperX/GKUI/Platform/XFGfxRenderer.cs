/*
 *  GEDKeeper, the personal genealogical database editor.
 *  Copyright (C) 2009-2026 by Sergey V. Zhdanovskih.
 *
 *  Licensed under the GNU General Public License (GPL) v3.
 *  See LICENSE file in the project root for full license information.
 */

using System;
using System.IO;
using BSLib;
using GKCore;
using GKCore.Charts;
using GKCore.Design.Graphics;
using GKUI.Components;
using Microsoft.Maui.Graphics;
using Microsoft.Maui.Graphics.Platform;
using IFont = GKCore.Design.Graphics.IFont;
using IImage = GKCore.Design.Graphics.IImage;
using mgPathF = Microsoft.Maui.Graphics.PathF;

namespace GKUI.Platform
{
    /// <summary>
    /// The chart renderer on the native MAUI drawing stack (GraphicsView +
    /// ICanvas); since the wave 4.2 it replaces the Skia-based variant.
    /// The canvas becomes available only on the first draw pass
    /// (SetTarget from OnDraw of the components) - the measurement methods
    /// (GetTextSize) and the deferred chart layouts depend on that.
    /// </summary>
    public sealed class XFGfxRenderer : ChartRenderer
    {
        private bool fAntiAlias;
        private ICanvas fCanvas;
        private float fTranslucent;

        public XFGfxRenderer()
        {
        }

        /// <summary>
        /// True when the drawing canvas is already set (the first draw pass
        /// has happened and the measurement methods are usable).
        /// </summary>
        public bool HasTarget
        {
            get { return fCanvas != null; }
        }

        public override void SetTarget(object target)
        {
            var gfx = target as ICanvas;
            if (gfx == null)
                throw new ArgumentException(nameof(target));

            fCanvas = gfx;
        }

        public override void SetSmoothing(bool value)
        {
            fAntiAlias = value;
        }

        private void ApplyStroke(PenHandle handle)
        {
            fCanvas.Antialias = fAntiAlias;
            fCanvas.StrokeColor = handle.Color;
            fCanvas.StrokeSize = handle.Width;
            fCanvas.StrokeDashPattern = handle.DashPattern;
            fCanvas.StrokeDashOffset = 0;
        }

        public override void DrawArc(IPen pen, float x, float y, float width, float height, float startAngle, float sweepAngle)
        {
            if (pen != null) {
                ApplyStroke(((PenHandler)pen).Handle);

                // the ICanvas arc is defined by the end angle (start + sweep);
                // the positive angles sweep clockwise, like in the Skia era
                fCanvas.DrawArc(x, y, width, height, startAngle, startAngle + sweepAngle, true, false);
            }
        }

        public override IImage LoadImage(string fileName)
        {
            if (fileName == null)
                throw new ArgumentNullException(nameof(fileName));

            using (var stream = File.OpenRead(fileName)) {
                var img = PlatformImage.FromStream(stream);
                return (img != null) ? new XFImageHandler(img) : null;
            }
        }

        public override IImage LoadResourceImage(Type baseType, string resName)
        {
            if (string.IsNullOrEmpty(resName))
                return null;

            using (var stream = GKUtils.LoadResourceStream(baseType, resName)) {
                var img = PlatformImage.FromStream(stream);
                return (img != null) ? new XFImageHandler(img) : null;
            }
        }

        public override IImage LoadResourceImage(string resName, bool makeTransp = false)
        {
            return LoadResourceImage(typeof(GKUtils), resName);
        }

        public override void DrawImage(IImage image, float destX, float destY,
                                       float destWidth, float destHeight, string imName)
        {
            if (fCanvas == null || image == null)
                return;

            try {
                var img = ((XFImageHandler)image).Handle;
                fCanvas.DrawImage(img, destX, destY, destWidth, destHeight);
            } catch (Exception ex) {
                Logger.WriteError(string.Format("XFGfxRenderer.DrawImage({0})", imName), ex);
            }
        }

        public override void DrawImage(IImage image, ExtRect destinationRect, ExtRect sourceRect)
        {
            if (fCanvas == null || image == null)
                return;

            int imgWidth = image.Width;
            int imgHeight = image.Height;
            float srcW = sourceRect.GetWidth();
            float srcH = sourceRect.GetHeight();
            if (imgWidth <= 0 || imgHeight <= 0 || srcW <= 0 || srcH <= 0)
                return;

            var img = ((XFImageHandler)image).Handle;

            // ICanvas.DrawImage has no source rectangle; the common trick:
            // clip to the destination and draw the whole image scaled so that
            // the source rectangle lands exactly on the destination rectangle
            float kx = (float)destinationRect.GetWidth() / srcW;
            float ky = (float)destinationRect.GetHeight() / srcH;

            fCanvas.SaveState();
            try {
                fCanvas.ClipRectangle(destinationRect.Left, destinationRect.Top, destinationRect.GetWidth(), destinationRect.GetHeight());
                fCanvas.DrawImage(img,
                    (float)(destinationRect.Left - sourceRect.Left * kx),
                    (float)(destinationRect.Top - sourceRect.Top * ky),
                    imgWidth * kx, imgHeight * ky);
            } finally {
                fCanvas.RestoreState();
            }
        }

        public override ExtSizeF GetTextSize(string text, IFont font)
        {
            if (string.IsNullOrEmpty(text) || font == null || fCanvas == null)
                return ExtSizeF.Empty;

            var fh = ((FontHandler)font).Handle;
            var size = fCanvas.GetStringSize(text, fh.Font, fh.Size);

            // the Skia-era parity: the height = the font size (the SK version
            // returned skPaint.TextSize, not the measured line height)
            return new ExtSizeF(size.Width, fh.Size);
        }

        public override void DrawString(string text, IFont font, IBrush brush, float x, float y)
        {
            if (fCanvas == null || font == null)
                return;

            var fh = ((FontHandler)font).Handle;
            var color = (brush != null) ? ((BrushHandler)brush).Handle : Colors.Black;

            // the callers pass the top y; the height of the text box is assumed
            // to be the font size (see GetTextSize), the baseline offset is the
            // usual approximation of the ascent (~0.85 of the size, the same
            // approach as in the HyperView pipeline, 0.78 of the line height)
            float baseline = y + fh.Size * 0.85f;

            fCanvas.Antialias = fAntiAlias;
            fCanvas.Font = fh.Font;
            fCanvas.FontSize = fh.Size;
            fCanvas.FontColor = color;
            fCanvas.DrawString(text, x, baseline, HorizontalAlignment.Left);
        }

        public override void DrawLine(IPen pen, float x1, float y1, float x2, float y2)
        {
            if (pen != null) {
                ApplyStroke(((PenHandler)pen).Handle);
                fCanvas.DrawLine(x1, y1, x2, y2);
            }
        }

        public override void DrawRectangle(IPen pen, IColor fillColor,
            float x, float y, float width, float height, int cornersRadius = 0)
        {
            if (fillColor != null) {
                fCanvas.FillColor = ((ColorHandler)fillColor).Handle;

                if (cornersRadius == 0) {
                    fCanvas.FillRectangle(x, y, width, height);
                } else {
                    fCanvas.FillRoundedRectangle(x, y, width, height, cornersRadius);
                }
            }

            if (pen != null) {
                ApplyStroke(((PenHandler)pen).Handle);

                if (cornersRadius == 0) {
                    fCanvas.DrawRectangle(x, y, width, height);
                } else {
                    fCanvas.DrawRoundedRectangle(x, y, width, height, cornersRadius);
                }
            }
        }

        public override void FillRectangle(IBrush brush,
                                           float x, float y, float width, float height)
        {
            if (brush != null) {
                fCanvas.FillColor = ((BrushHandler)brush).Handle;
                fCanvas.FillRectangle(x, y, width, height);
            }
        }

        public override void DrawPath(IPen pen, IBrush brush, IGfxPath path)
        {
            var pathF = ((GfxPathHandler)path).Handle;

            if (brush != null) {
                fCanvas.FillColor = ((BrushHandler)brush).Handle;
                fCanvas.FillPath(pathF, WindingMode.NonZero);
            }

            if (pen != null) {
                ApplyStroke(((PenHandler)pen).Handle);
                fCanvas.DrawPath(pathF);
            }
        }

        /*private Color PrepareColor(Color color)
        {
            float alpha = (1 - fTranslucent);
            return color.WithAlpha(alpha);
        }*/

        public override IPen CreatePen(IColor color, float width, float[] dashPattern = null)
        {
            var handle = new PenHandle() {
                Color = ((ColorHandler)color).Handle,
                Width = width,
                DashPattern = dashPattern
            };
            return new PenHandler(handle);
        }

        public override IBrush CreateBrush(IColor color)
        {
            return new BrushHandler(((ColorHandler)color).Handle);
        }

        public override IGfxPath CreateCirclePath(float x, float y, float width, float height)
        {
            var path = new mgPathF();

            var result = new GfxCirclePathHandler(path);
            result.X = x;
            result.Y = y;
            result.Width = width;
            result.Height = height;

            path.AppendEllipse(x, y, width, height);
            path.Close();

            return result;
        }

        public override IGfxPath CreateCircleSegmentPath(int ctX, int ctY, float inRad, float extRad, float wedgeAngle, float ang1, float ang2)
        {
            float rad1 = (float)(ang1 * Math.PI / 180.0);
            float startX = ctX + extRad * (float)Math.Cos(rad1);
            float startY = ctY + extRad * (float)Math.Sin(rad1);

            var path = new PathF();
            path.MoveTo(startX, startY);

            // Outer arc from ang1 to ang2
            AppendArcBezier(path, ctX, ctY, extRad, ang1, ang2);

            // Inner arc in the reverse direction: from ang2 to ang1
            if (inRad > 0) {
                float rad2 = (float)(ang2 * Math.PI / 180.0);
                float inStartX = ctX + inRad * (float)Math.Cos(rad2);
                float inStartY = ctY + inRad * (float)Math.Sin(rad2);

                path.LineTo(inStartX, inStartY);
                AppendArcBezier(path, ctX, ctY, inRad, ang2, ang1);
            } else {
                path.LineTo(ctX, ctY);
            }

            path.Close();

            var result = new GfxCircleSegmentPathHandler(path);
            result.InRad = inRad;
            result.ExtRad = extRad;
            result.WedgeAngle = wedgeAngle;
            result.Ang1 = ang1;
            result.Ang2 = ang2;
            return result;
        }

        private static void AppendArcBezier(PathF path, float cx, float cy, float r, float startDeg, float endDeg)
        {
            float totalSweep = endDeg - startDeg;
            if (Math.Abs(totalSweep) < 0.001f)
                return;

            // Break the arc into segments of no more than 90 degrees for perfect precision.
            int segments = Math.Max(1, (int)Math.Ceiling(Math.Abs(totalSweep) / 90.0));
            double stepRad = (totalSweep / segments) * (Math.PI / 180.0);
            double currentRad = startDeg * (Math.PI / 180.0);

            // Control vector length coefficient for a Bézier arc
            double k = (4.0 / 3.0) * Math.Tan(stepRad / 4.0);

            for (int i = 0; i < segments; i++) {
                double nextRad = currentRad + stepRad;

                double cos1 = Math.Cos(currentRad);
                double sin1 = Math.Sin(currentRad);
                double cos2 = Math.Cos(nextRad);
                double sin2 = Math.Sin(nextRad);

                // Control point 1 (tangential to the start of the arc)
                float cp1x = (float)(cx + r * (cos1 - k * sin1));
                float cp1y = (float)(cy + r * (sin1 + k * cos1));

                // Control point 2 (tangent to the end of the arc)
                float cp2x = (float)(cx + r * (cos2 + k * sin2));
                float cp2y = (float)(cy + r * (sin2 - k * cos2));

                // End point of an arc segment
                float endX = (float)(cx + r * cos2);
                float endY = (float)(cy + r * sin2);

                path.CurveTo(cp1x, cp1y, cp2x, cp2y, endX, endY);

                currentRad = nextRad;
            }
        }

        public override void SetTranslucent(float value)
        {
            fTranslucent = Algorithms.CheckBounds(value, 0.0f, 1.0f);
        }

        public override void ScaleTransform(float sx, float sy)
        {
            fCanvas.Scale(sx, sy);
        }

        public override void TranslateTransform(float dx, float dy)
        {
            fCanvas.Translate(dx, dy);
        }

        public override void RotateTransform(float angle)
        {
            fCanvas.Rotate(angle);
        }

        public override void RestoreTransform()
        {
            fCanvas.RestoreState();
        }

        public override void SaveTransform()
        {
            fCanvas.SaveState();
        }
    }
}
