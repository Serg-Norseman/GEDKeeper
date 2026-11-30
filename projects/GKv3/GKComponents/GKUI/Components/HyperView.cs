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
using Eto.Drawing;
using Eto.Forms;
using GKCore;
using GKCore.BBText;
using GKCore.Design;
using GKCore.Design.Controls;
using GKUI.Platform.Handlers;

namespace GKUI.Components
{
    public delegate void LinkEventHandler(object sender, string linkName);

    /// <summary>
    ///
    /// </summary>
    public class HyperView : ScrollablePanel, IHyperView, IContextMenuHost, ITextDrawer
    {
        private readonly List<BBTextChunk> fChunks;
        private readonly List<int> fHeights;
        private readonly StringList fLines;

        private bool fAcceptFontChange;
        private int fBorderWidth;
        private BBTextChunk fCurrentLink;
        private Color fLinkColor;
        private ExtSize fTextSize;
        private bool fWordWrap;

        public event LinkEventHandler OnLink;

        public int BorderWidth
        {
            get { return fBorderWidth; }
            set {
                if (fBorderWidth != value) {
                    fBorderWidth = value;
                    Invalidate();
                }
            }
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
                    Invalidate();
                }
            }
        }

        public bool WordWrap
        {
            get { return fWordWrap; }
            set { fWordWrap = value; }
        }


        public HyperView()
        {
            UIHelper.FixControlBackground(this);

            CenteredImage = false;

            fAcceptFontChange = true;
            fChunks = new List<BBTextChunk>();
            fCurrentLink = null;
            fHeights = new List<int>();
            fLines = new StringList();
            fLines.OnChange += new NotifyEventHandler(LinesChanged);
            fLinkColor = SystemColors.LinkText;
            fTextSize = ExtSize.Empty;
            fWordWrap = true;
        }

        protected override void Dispose(bool disposing)
        {
            if (disposing) {
                fChunks.Clear();
                fHeights.Clear();
                fLines.Dispose();
            }
            base.Dispose(disposing);
        }

        public void Activate()
        {
            Focus();
        }

        private void LinesChanged(object sender)
        {
            UpdateScrollPosition(0, 0);
            ArrangeText();
        }

        List<BBTextChunk> ITextDrawer.Chunks { get { return fChunks; } }
        List<int> ITextDrawer.Heights { get { return fHeights; } }

        IDisposable ITextDrawer.CreateFont(BBTextChunk chunk)
        {
            Font defFont = this.Font;
            return new Font(defFont.FamilyName, chunk.Size, GetFontStyle(chunk.Style), GetFontDecoration(chunk.Style));
        }

        ExtSizeF ITextDrawer.MeasureString(string chunkStr, IDisposable font)
        {
            SizeF strSize = ((Font)font).MeasureString(chunkStr);
            return new ExtSizeF(strSize.Width, strSize.Height);
        }

        private void ArrangeText()
        {
            if (fLines.Count == 0)
                return;

            //float maxWidth = this.ClientSize.Width - (2 * fBorderWidth);
            float maxWidth = (fWordWrap) ? this.ClientSize.Width - (2 * fBorderWidth) : float.MaxValue;
            if (maxWidth < 8) {
                // the viewport is not laid out yet;
                // keep the layout pending until the next draw pass
                return;
            }

            try {
                fAcceptFontChange = false;
                try {
                    var textSize = HyperHelper.ArrangeText(
                        fLines.Text, maxWidth, AppHost.GfxProvider, this.Font.Size,
                        new ColorHandler(fLinkColor), new ColorHandler(TextColor), this);
                    fTextSize = textSize;
                } finally {
                    fAcceptFontChange = true;
                    SetImageSize(fTextSize);
                    InvalidateContent();
                }
            } catch (Exception ex) {
                Logger.WriteError("HyperView.ArrangeText()", ex);
            }
        }

        private void DoPaint(Graphics gfx)
        {
            try {
                fAcceptFontChange = false;
                SolidBrush brush = new SolidBrush(this.TextColor);
                Font font = null;
                try {
                    gfx.FillRectangle(BackgroundColor, UIHelper.Rt2Rt(Viewport));

                    var scrollPos = ImageViewport;
                    int xOffset = fBorderWidth + scrollPos.Left;
                    int yOffset = fBorderWidth + scrollPos.Top;
                    int lineHeight = 0;

                    int line = -1;
                    int chunksCount = fChunks.Count;
                    for (int k = 0; k < chunksCount; k++) {
                        BBTextChunk chunk = fChunks[k];

                        if (line != chunk.Line) {
                            line = chunk.Line;

                            xOffset = fBorderWidth + scrollPos.Left;
                            yOffset += lineHeight;

                            // this condition is dirty hack
                            if (line >= 0 && line < fHeights.Count) {
                                lineHeight = fHeights[line];
                            }
                        }

                        string ct = chunk.Text;
                        if (!string.IsNullOrEmpty(ct)) {
                            Color chunkColor = (chunk.Color == null) ? TextColor : ((ColorHandler)chunk.Color).Handle;
                            if (brush != null) brush.Dispose();
                            brush = new SolidBrush(chunkColor);
                            font = ProcessFont(font, chunk.Size, chunk.Style);
                            gfx.DrawText(font, brush, xOffset, yOffset, ct);

                            xOffset += (int)chunk.Width;
                        }
                    }
                } finally {
                    fAcceptFontChange = true;
                    if (font != null && !font.IsDisposed) font.Dispose();
                    if (brush != null) brush.Dispose();
                }
            } catch (Exception ex) {
                Logger.WriteError("HyperView.DoPaint()", ex);
            }
        }

        private Font ProcessFont(Font prevFont, float emSize, GKFontStyle fStyle)
        {
            var style = GetFontStyle(fStyle);
            var decoration = GetFontDecoration(fStyle);

            Font result;
            if (prevFont == null) {
                var defFont = this.Font;
                result = new Font(defFont.FamilyName, emSize, style, decoration);
            } else {
                if (prevFont.Size == emSize && prevFont.FontStyle == style && prevFont.FontDecoration == decoration) {
                    result = prevFont;
                } else {
                    result = new Font(prevFont.FamilyName, emSize, style, decoration);
                }
            }

            return result;
        }

        private static FontDecoration GetFontDecoration(GKFontStyle style)
        {
            if ((style & GKFontStyle.Underline) == GKFontStyle.Underline) {
                return FontDecoration.Underline;
            }

            if ((style & GKFontStyle.Strikeout) == GKFontStyle.Strikeout) {
                return FontDecoration.Strikethrough;
            }

            return FontDecoration.None;
        }

        private static FontStyle GetFontStyle(GKFontStyle style)
        {
            if ((style & GKFontStyle.Bold) == GKFontStyle.Bold) {
                return FontStyle.Bold;
            }

            if ((style & GKFontStyle.Italic) == GKFontStyle.Italic) {
                return FontStyle.Italic;
            }

            return FontStyle.None;
        }

        private void DoLink(string linkName)
        {
            OnLink?.Invoke(this, linkName);
        }

        #region Protected methods

        protected override void OnFontChanged(EventArgs e)
        {
            if (fAcceptFontChange) {
                ArrangeText();
            }

            base.OnFontChanged(e);
        }

        protected override void OnSizeChanged(EventArgs e)
        {
            if (fAcceptFontChange) {
                ArrangeText();
            }

            base.OnSizeChanged(e);
        }

        // FIXME: move call to fCanvas handler
        protected override void OnKeyDown(KeyEventArgs e)
        {
            switch (e.Key) {
                case Keys.PageUp:
                    AdjustScroll(0, -LargeChange);
                    break;

                case Keys.PageDown:
                    AdjustScroll(0, LargeChange);
                    break;

                case Keys.Home:
                    AdjustScroll(-fTextSize.Width, -fTextSize.Height);
                    break;

                case Keys.End:
                    AdjustScroll(-fTextSize.Width, fTextSize.Height);
                    break;

                case Keys.Left:
                    AdjustScroll(-(e.Modifiers == Keys.None ? SmallChange : LargeChange), 0);
                    break;

                case Keys.Right:
                    AdjustScroll(e.Modifiers == Keys.None ? SmallChange : LargeChange, 0);
                    break;

                case Keys.Up:
                    AdjustScroll(0, -(e.Modifiers == Keys.None ? SmallChange : LargeChange));
                    break;

                case Keys.Down:
                    AdjustScroll(0, e.Modifiers == Keys.None ? SmallChange : LargeChange);
                    break;
            }

            e.Handled = true;
            base.OnKeyDown(e);
        }

        protected override void OnMouseDown(MouseEventArgs e)
        {
            if (fCurrentLink != null) DoLink(fCurrentLink.URL);

            e.Handled = true;
            base.OnMouseDown(e);
        }

        protected override void OnMouseMove(MouseEventArgs e)
        {
            Point mpt = GetImageRelativeLocation(e.Location, e.Buttons != MouseButtons.None);
            mpt.Offset(-fBorderWidth, -fBorderWidth);
            fCurrentLink = null;

            int num = fChunks.Count;
            for (int i = 0; i < num; i++) {
                BBTextChunk chunk = fChunks[i];
                if (string.IsNullOrEmpty(chunk.URL)) continue;

                if (chunk.HasCoord(mpt.X, mpt.Y)) {
                    fCurrentLink = chunk;
                    break;
                }
            }

            Cursor = (fCurrentLink == null) ? Cursors.Default : Cursors.Pointer;

            e.Handled = true;
            base.OnMouseMove(e);
        }

        protected override void OnPaint(PaintEventArgs e)
        {
            DoPaint(e.Graphics);
        }

        #endregion
    }
}
