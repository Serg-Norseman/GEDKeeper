/*
 *  GEDKeeper, the personal genealogical database editor.
 *  Copyright (C) 2009-2026 by Sergey V. Zhdanovskih.
 *
 *  Licensed under the GNU General Public License (GPL) v3.
 *  See LICENSE file in the project root for full license information.
 */

using System;
using System.Collections.Generic;
using System.Linq;
using BSLib;
using GKCore;
using GKCore.BBText;
using GKCore.Design;
using GKCore.Design.Controls;
using Microsoft.Maui.Controls;
using Microsoft.Maui.Graphics;
using Font = Microsoft.Maui.Graphics.Font;

namespace GKUI.Components
{
    public delegate void LinkEventHandler(object sender, string linkName);

    /// <summary>
    /// Scrolling hypertext view on the native MAUI canvas (the unified
    /// ScrollablePanel on GraphicsView/ICanvas); the drawing logic is ported
    /// from the GKv3 component: BB-markup text with links and simple
    /// formatting, word wrap, link hit-testing. The layout is measured and
    /// built on the first draw pass, when the viewport width is known.
    /// </summary>
    public partial class HyperView : ScrollablePanel, IHyperView, ITextDrawer
    {
        private const float DefFontSize = 14.0f;
        private const float TapSlop = 12.0f;

        private readonly List<BBTextChunk> fChunks;
        private readonly List<int> fHeights;
        private readonly StringList fLines;

        private int fBorderWidth;
        private Color fLinkColor;
        private ExtSize fTextSize;
        private bool fWordWrap;
        private bool fLayoutDirty;
        private PointF? fPressedLocation;

        public event LinkEventHandler OnLink;

        public int BorderWidth
        {
            get { return fBorderWidth; }
            set {
                if (fBorderWidth != value) {
                    fBorderWidth = value;
                    MarkLayoutDirty();
                }
            }
        }

        public bool Enabled
        {
            get { return base.IsEnabled; }
            set { base.IsEnabled = value; }
        }

        public StringList Lines
        {
            get { return fLines; }
        }

        public Color LinkColor
        {
            get { return fLinkColor; }
            set {
                if (fLinkColor != value) {
                    fLinkColor = value;
                    MarkLayoutDirty();
                }
            }
        }

        public bool Visible
        {
            get { return base.IsVisible; }
            set { base.IsVisible = value; }
        }

        public bool WordWrap
        {
            get { return fWordWrap; }
            set {
                if (fWordWrap != value) {
                    fWordWrap = value;
                    MarkLayoutDirty();
                }
            }
        }


        public HyperView()
        {
            fChunks = new List<BBTextChunk>();
            fHeights = new List<int>();
            fLines = new StringList();
            fLines.OnChange += new NotifyEventHandler(LinesChanged);
            fLinkColor = Colors.Blue;
            fTextSize = ExtSize.Empty;
            fWordWrap = true;

            fLayoutDirty = true;
            fPressedLocation = null;

            CanvasView.StartInteraction += OnStartInteraction;
            CanvasView.EndInteraction += OnEndInteraction;

            SizeChanged += OnOwnSizeChanged;
        }

        public void Activate()
        {
            Focus();
        }

        private void LinesChanged(object sender)
        {
            try {
                _ = ScrollToAsync(0, 0, false);
            } catch (Exception) {
            }

            MarkLayoutDirty();
        }

        private class FakeFont : IDisposable
        {
            public Font Font { get; private set; }
            public float Size { get; private set; }

            public FakeFont(Font font, float size)
            {
                Font = font;
                Size = size;
            }

            public void Dispose()
            {
            }
        }

        List<BBTextChunk> ITextDrawer.Chunks { get { return fChunks; } }
        List<int> ITextDrawer.Heights { get { return fHeights; } }

        IDisposable ITextDrawer.CreateFont(BBTextChunk chunk)
        {
            var font = GetFont(chunk.Style);
            FakeFont fakeFont = new FakeFont(font, chunk.Size);
            return fakeFont;
        }

        private ICanvas _canvas;

        ExtSizeF ITextDrawer.MeasureString(string chunkStr, IDisposable font)
        {
            FakeFont fakeFont = font as FakeFont;
            var size = _canvas.GetStringSize(chunkStr, fakeFont.Font, fakeFont.Size);
            return new ExtSizeF(MathF.Ceiling(size.Width), MathF.Ceiling(MathF.Max(size.Height, fakeFont.Size * 1.35f)));
        }

        private bool ArrangeText(ICanvas canvas)
        {
            if (fLines.Count == 0) {
                SetImageSize(ExtSize.Empty);
                return true;
            }

            float maxWidth = (fWordWrap) ? (float)(Width - Padding.HorizontalThickness) : float.MaxValue;
            if (maxWidth < 8) {
                // the viewport is not laid out yet; keep the layout pending
                // until the next draw pass
                return false;
            }

            _canvas = canvas;
            fTextSize = ExtSize.Empty;
            try {
                try {
                    var textSize = HyperHelper.ArrangeText(
                        fLines.Text, maxWidth, AppHost.GfxProvider, DefFontSize,
                        new ColorHandler(fLinkColor), new ColorHandler(Colors.Black), this);
                    fTextSize = textSize;
                    return true;
                } finally {
                    SetImageSize(fTextSize);
                }
            } catch (Exception ex) {
                Logger.WriteError("HyperView.ArrangeText()", ex);
                return false;
            }
        }

        protected override void OnDraw(ICanvas canvas, RectF dirtyRect)
        {
            try {
                if (fLayoutDirty && ArrangeText(canvas)) {
                    fLayoutDirty = false;
                }

                if (fHeights.Count == 0) return;

                float yOffset = 0;
                float xOffset = 0;
                float lineHeight = 0;
                int line = -1;

                int chunksCount = fChunks.Count;
                for (int k = 0; k < chunksCount; k++) {
                    BBTextChunk chunk = fChunks[k];

                    if (line != chunk.Line) {
                        line = chunk.Line;

                        yOffset += lineHeight;
                        lineHeight = (line >= 0 && line < fHeights.Count) ? fHeights[line] : lineHeight;
                        xOffset = 0;
                    }

                    string ct = chunk.Text;
                    if (!string.IsNullOrEmpty(ct)) {
                        DrawChunk(canvas, chunk, xOffset, yOffset);
                        xOffset += chunk.Width;
                    }
                }
            } catch (Exception ex) {
                Logger.WriteError("HyperView.Draw()", ex);
            }
        }

        private void DrawChunk(ICanvas canvas, BBTextChunk chunk, float x, float y)
        {
            Color chunkColor = (chunk.Color == null) ? Colors.Black : ((ColorHandler)chunk.Color).Handle;

            canvas.Font = GetFont(chunk.Style);
            canvas.FontSize = chunk.Size;
            canvas.FontColor = chunkColor;
            // HyperHelper already wraps the text. Allow for glyph overhang without
            // letting the platform wrap a chunk onto the following link.
            canvas.SaveState();
            try {
                canvas.ClipRectangle(x, y, chunk.Width + 2, chunk.Height);
                canvas.DrawString(chunk.Text, x, y, chunk.Width + chunk.Size, chunk.Height,
                    HorizontalAlignment.Left, VerticalAlignment.Center, TextFlow.ClipBounds);
            } finally {
                canvas.RestoreState();
            }

            if ((chunk.Style & GKFontStyle.Underline) == GKFontStyle.Underline) {
                canvas.StrokeColor = chunkColor;
                canvas.StrokeSize = 1;
                // Underline — a line slightly below the text's baseline
                float underlineY = y + chunk.Height - 2;
                canvas.DrawLine(x, underlineY, x + chunk.Width, underlineY);
            }

            if ((chunk.Style & GKFontStyle.Strikeout) == GKFontStyle.Strikeout) {
                canvas.StrokeColor = chunkColor;
                canvas.StrokeSize = 1;
                // Strikeout — a line approximately at the middle of the height of lowercase letters
                float strikeoutY = y + (chunk.Height * 0.55f);
                canvas.DrawLine(x, strikeoutY, x + chunk.Width, strikeoutY);
            }
        }

        private void MarkLayoutDirty()
        {
            fLayoutDirty = true;
            InvalidateContent();
        }

        private void OnOwnSizeChanged(object sender, EventArgs e)
        {
            MarkLayoutDirty();
        }

        private static Font GetFont(GKFontStyle style)
        {
            bool bold = (style & GKFontStyle.Bold) == GKFontStyle.Bold;
            bool italic = (style & GKFontStyle.Italic) == GKFontStyle.Italic;

            if (bold && italic) {
                return new Font("", FontWeights.Bold, FontStyleType.Italic);
            } else if (bold) {
                return Font.DefaultBold;
            } else if (italic) {
                return new Font("", FontWeights.Regular, FontStyleType.Italic);
            }

            return Font.Default;
        }

        private void OnStartInteraction(object sender, TouchEventArgs e)
        {
            fPressedLocation = e.Touches.FirstOrDefault();
        }

        private void OnEndInteraction(object sender, TouchEventArgs e)
        {
            var pressed = fPressedLocation;
            fPressedLocation = null;
            if (pressed == null) return;

            PointF? pos = e.Touches.FirstOrDefault();
            if (pos == null) return;

            var mpt = pos.Value;
            float dx = (float)(mpt.X - pressed.Value.X);
            float dy = (float)(mpt.Y - pressed.Value.Y);
            if (dx * dx + dy * dy > TapSlop * TapSlop) return; // scroll gesture

            for (int i = 0, num = fChunks.Count; i < num; i++) {
                BBTextChunk chunk = fChunks[i];
                if (!string.IsNullOrEmpty(chunk.URL) && chunk.HasCoord((int)mpt.X, (int)mpt.Y)) {
                    var eventHandler = OnLink;
                    eventHandler?.Invoke(this, chunk.URL);
                    break;
                }
            }
        }
    }
}
