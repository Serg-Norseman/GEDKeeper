/*
 *  GEDKeeper, the personal genealogical database editor.
 *  Copyright (C) 2009-2026 by Sergey V. Zhdanovskih.
 *
 *  Licensed under the GNU General Public License (GPL) v3.
 *  See LICENSE file in the project root for full license information.
 */

#if !TERM

#if NETCOREAPP || NETSTANDARD2_0
#define UNOFF_ITS
#endif

using System;
using System.Collections.Generic;
using System.IO;
using BSLib;
using GKCore.Charts;
using GKCore.Design.Graphics;
using iTextSharp.text;
using iTextSharp.text.pdf;

namespace GKCore.Export.Formats
{
    using itImage = iTextSharp.text.Image;

    /// <summary>
    /// 
    /// </summary>
    public sealed class PDFRenderer : ChartRenderer
    {
        private PdfContentByte fCanvas;
        private float fPageHeight;
        private float fPageWidth;

        public PDFRenderer(float pageWidth, float pageHeight)
        {
            fPageHeight = pageHeight;
            fPageWidth = pageWidth;
        }

        public override void SetPageSize(ExtSize size)
        {
            fPageHeight = size.Height;
            fPageWidth = size.Width;
        }

        public override object CreateTemplate(float width, float height)
        {
            return fCanvas.CreateTemplate(width, height);
        }

        public override void DrawTemplate(object template, float x, float y, float width, float height)
        {
            if (!(template is PdfTemplate tpl)) return;

            x = CheckVal(x, false);
            y = CheckVal(y, true, height);

            fCanvas.AddTemplate(tpl, x, y);
        }

        public override void SetTarget(object target)
        {
            PdfContentByte gfx = target as PdfContentByte;
            if (gfx == null)
                throw new ArgumentNullException(nameof(target));

            fCanvas = gfx;
        }

        public override void SetSmoothing(bool value)
        {
            // dummy
        }

        public override IPen CreatePen(IColor color, float width, float[] dashPattern = null)
        {
            return new FakePen(color, width);
        }

        public override IBrush CreateBrush(IColor color)
        {
            return new FakeBrush(color);
        }

        private const string DefFont = "FreeSans.ttf";

        public static BaseFont GetResourceFont()
        {
            string fontFile = DefFont;
            Stream fontStream = typeof(PDFRenderer).Assembly.GetManifestResourceStream($"Resources.fonts.{fontFile}");
            var fontBytes = FileHelper.ReadByteArray(fontStream);
            var baseFont = BaseFont.CreateFont(fontFile, BaseFont.IDENTITY_H, BaseFont.EMBEDDED, BaseFont.CACHED, fontBytes, null);
            return baseFont;
        }

        #region Private methods

        private static readonly Dictionary<string, BaseFont> fFontsCache = new Dictionary<string, BaseFont>();

        private static BaseFont GetBaseFont(IFont font)
        {
            if (font is PDFWriter.FontHandler fntHndler) {
                return fntHndler.BaseFont;
            }

            BaseFont result;
            if (fFontsCache.TryGetValue(font.FontFamilyName, out result)) {
                return result;
            }

#if OS_MSWIN
            try {
                string name = Environment.ExpandEnvironmentVariables(@"%systemroot%\fonts\" + font.FontFamilyName + ".ttf");
                BaseFont baseFont = BaseFont.CreateFont(name, BaseFont.IDENTITY_H, BaseFont.EMBEDDED);
                result = baseFont;
            } catch (Exception ex) {
                Logger.WriteError("PDFRenderer.GetBaseFont()", ex);
                result = GetResourceFont();
            }
#else
            result = GetResourceFont();
#endif

            fFontsCache.Add(font.FontFamilyName, result);

            return result;
        }

        private void SetPen(IPen pen)
        {
            if (pen != null) {
                IColor color = pen.Color;

#if !UNOFF_ITS
                fCanvas.SetRGBColorStroke(color.GetR(), color.GetG(), color.GetB());
#else
                fCanvas.SetRgbColorStroke(color.GetR(), color.GetG(), color.GetB());
#endif

                fCanvas.SetLineWidth(pen.Width);
            }
        }

        private void SetFillColor(IColor color)
        {
            if (color != null) {
                fCanvas.SetColorFill(new BaseColor(color.GetR(), color.GetG(), color.GetB()));
            }
        }

        private float CheckVal(float value, bool yAxis = false, float yOffset = 0)
        {
            float newVal = value;

            // the Y-axis of this canvas starts from the bottom left corner
            if (yAxis) newVal = fPageHeight - newVal - yOffset;

            return newVal;
        }

        #endregion

        public static itImage ConvertImage(IImage image, string imName)
        {
            try {
                byte[] bytes = image.GetBytes("png");
                return itImage.GetInstance(bytes);
            } catch (Exception ex) {
                Logger.WriteError(string.Format("PDFRenderer.ConvertImage({0})", imName), ex);
                return null;
            }
        }

        public override void DrawImage(IImage image, float x, float y, float width, float height, string imName)
        {
            try {
                if (fCanvas == null || image == null) return;

                x = CheckVal(x, false);
                y = CheckVal(y, true, height);
                width = CheckVal(width);
                height = CheckVal(height);

                var img = ConvertImage(image, imName);
                if (img == null) return;

                fCanvas.AddImage(img, width, 0, 0, height, x, y);
            } catch (Exception ex) {
                Logger.WriteError(string.Format("PDFRenderer.DrawImage({0})", imName), ex);
            }
        }

        public override void DrawImage(IImage image, ExtRect destinationRect, ExtRect sourceRect)
        {
            // dont implemented yet
        }

        public override ExtSizeF GetTextSize(string text, IFont font)
        {
            BaseFont baseFont = GetBaseFont(font);
            var width = PDFWriter.FontHandler.GetTextWidth(text, baseFont, font.Size);
            return new ExtSizeF(width, font.Height);
        }

        public override void DrawString(string text, IFont font, IBrush brush, float x, float y)
        {
            if (brush != null) {
                SetFillColor(brush.Color);
            }

            var h = font.Height;
            x = CheckVal(x, false);
            y = CheckVal(y, true, h);

            try {
                BaseFont baseFont = GetBaseFont(font);
                fCanvas.SetFontAndSize(baseFont, font.Size);

                fCanvas.BeginText();
                fCanvas.SetTextMatrix(x, y);
                fCanvas.ShowText(text);
            } finally {
                fCanvas.EndText();
            }
        }

        // (x, y) is the top-left corner of the text; the anchor is bound to its top edge
        private void DrawLabel(string text, string anchor, IFont font, IBrush brush, float x, float y, bool link)
        {
            if (brush != null) {
                SetFillColor(brush.Color);
            } else if (font is PDFWriter.FontHandler fntHndler) {
                BaseColor fntColor = fntHndler.Handle.Color;
                if (fntColor != null) {
                    fCanvas.SetColorFill(fntColor);
                }
            }

            BaseFont baseFont = GetBaseFont(font);
            float size = font.Size;
            float width = baseFont.GetWidthPoint(text, size);
            float ascent = baseFont.GetAscentPoint(text, size);
            float descent = baseFont.GetDescentPoint(text, size);

            x = CheckVal(x, false);
            y = CheckVal(y, true, ascent);

            try {
                fCanvas.SetFontAndSize(baseFont, size);
                fCanvas.BeginText();
                fCanvas.SetTextMatrix(x, y);
                fCanvas.ShowText(text);
            } finally {
                fCanvas.EndText();
            }

            if (link) {
                fCanvas.LocalGoto(anchor, x, y + descent, x + width, y + ascent);
            } else {
                fCanvas.LocalDestination(anchor, new PdfDestination(PdfDestination.XYZ, x, y + ascent, 0f));
            }
        }

        public override void DrawAnchor(string text, string anchor, IFont font, IBrush brush, float x, float y)
        {
            DrawLabel(text, anchor, font, brush, x, y, false);
        }

        public override void DrawHyperlink(string text, string anchor, IFont font, IBrush brush, float x, float y)
        {
            DrawLabel(text, anchor, font, brush, x, y, true);
        }

        public override void DrawLine(IPen pen, float x1, float y1, float x2, float y2)
        {
            if (pen == null) return;

            x1 = CheckVal(x1, false);
            y1 = CheckVal(y1, true);

            x2 = CheckVal(x2, false);
            y2 = CheckVal(y2, true);

            SetPen(pen);
            fCanvas.MoveTo(x1, y1);
            fCanvas.LineTo(x2, y2);
            fCanvas.Stroke();
        }

        public override void DrawRectangle(IPen pen, IColor fillColor, float x, float y, float width, float height, int cornersRadius = 0)
        {
            x = CheckVal(x, false);
            y = CheckVal(y, true, height);
            width = CheckVal(width);
            height = CheckVal(height);

            if (cornersRadius == 0) {
                fCanvas.Rectangle(x, y, width, height);
            } else {
                fCanvas.RoundRectangle(x, y, width, height, cornersRadius);
            }

            if (pen != null && (fillColor != null && !fillColor.IsTransparent())) {
                SetPen(pen);
                SetFillColor(fillColor);
                fCanvas.ClosePathFillStroke();
            } else if (pen != null) {
                SetPen(pen);
                fCanvas.ClosePathStroke();
            } else if (fillColor != null && !fillColor.IsTransparent()) {
                SetFillColor(fillColor);
                fCanvas.Fill();
            }
        }

        public override void DrawArc(IPen pen, float x, float y, float width, float height, float startAngle, float sweepAngle)
        {
            if (pen == null) return;

            // the screen Y-axis is directed down, the PDF Y-axis - up: the angles
            // measured clockwise on the screen go counterclockwise in the PDF space
            float y1 = CheckVal(y, true, height);
            float x2 = x + width;
            float y2 = y1 + height;

            SetPen(pen);
            fCanvas.Arc(x, y1, x2, y2, -startAngle, -sweepAngle);
            fCanvas.Stroke();
        }

        public override void FillRectangle(IBrush brush, float x, float y, float width, float height)
        {
            // not in demand
        }

        public override void DrawPath(IPen pen, IBrush brush, IGfxPath path)
        {
        }

        public override IGfxPath CreateCirclePath(float x, float y, float width, float height)
        {
            return null;
        }

        public override IGfxPath CreateCircleSegmentPath(int ctX, int ctY, float inRad, float extRad, float wedgeAngle, float ang1, float ang2)
        {
            return null;
        }

        public override void ScaleTransform(float sx, float sy)
        {
        }

        public override void TranslateTransform(float dx, float dy)
        {
            // the screen Y-axis is directed down, the PDF Y-axis - up
#if UNOFF_ITS
            fCanvas.ConcatCtm(1f, 0f, 0f, 1f, dx, -dy);
#else
            fCanvas.ConcatCTM(1f, 0f, 0f, 1f, dx, -dy);
#endif
        }

        public override void RotateTransform(float angle)
        {
        }

        public override void RestoreTransform()
        {
            fCanvas.RestoreState();
        }

        public override void SaveTransform()
        {
            fCanvas.SaveState();
        }

        public override void SetTranslucent(float value)
        {
        }
    }
}

#endif
