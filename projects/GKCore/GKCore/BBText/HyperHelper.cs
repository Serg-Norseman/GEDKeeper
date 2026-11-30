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
using GKCore.Utilities;

namespace GKCore.BBText
{
    public interface ITextDrawer
    {
        int BorderWidth { get; }
        List<BBTextChunk> Chunks { get; }
        List<int> Heights { get; }

        IDisposable CreateFont(BBTextChunk chunk);
        ExtSizeF MeasureString(string chunkStr, IDisposable font);
    }


    public class HyperHelper
    {
        public static ExtSize ArrangeText(
            string text, float maxWidth,
            IGraphicsProvider gfxProvider, float defaultFontSize,
            IColor linkColor, IColor textColor, ITextDrawer textDrawer)
        {
            textDrawer.Heights.Clear();
            int xPos = 0;
            int yPos = 0;
            int xMax = 0;
            int lineHeight = 0;

            var parser = new BBTextParser(AppHost.GfxProvider, defaultFontSize, linkColor, textColor);
            text = SysUtils.StripHTML(text);
            parser.ParseText(textDrawer.Chunks, text);

            int line = -1;
            int chunksCount = textDrawer.Chunks.Count;
            int k = 0;
            while (k < chunksCount) {
                BBTextChunk chunk = textDrawer.Chunks[k];
                bool recalcChunk = false;

                if (line != chunk.Line) {
                    line = chunk.Line;

                    if (line > 0) {
                        yPos += lineHeight;
                        textDrawer.Heights.Add(lineHeight);
                    }

                    xPos = 0;
                    lineHeight = 0;
                }

                int prevX = xPos;
                int prevY = yPos;

                string chunkStr = chunk.Text;
                if (!string.IsNullOrEmpty(chunkStr)) {
                    using (var font = textDrawer.CreateFont(chunk)) {
                        var strSize = textDrawer.MeasureString(chunkStr, font);

                        if (xPos + strSize.Width > maxWidth) {
                            int lastPos = 0, prevPos = 0;
                            string tempStr, prevStr = string.Empty;
                            int sliceType = -1;
                            while (true) {
                                tempStr = GetSlice(chunkStr, ref lastPos, ref sliceType);
                                strSize = textDrawer.MeasureString(tempStr, font);
                                if (xPos + strSize.Width <= maxWidth) {
                                    prevStr = tempStr;
                                    prevPos = lastPos;
                                } else {
                                    if (sliceType == 0) {
                                        // first word
                                        if (xPos == 0) {
                                            string tail = chunkStr.Substring(lastPos);
                                            SplitChunk(textDrawer.Chunks, chunk, k, tempStr, tail, ref chunksCount);
                                        } else {
                                            ShiftChunks(textDrawer.Chunks, k, chunksCount);
                                            recalcChunk = true;
                                        }
                                        break;
                                    } else if (sliceType == 1 || sliceType == 2) {
                                        // middle or tail word
                                        string tail = chunkStr.Substring(prevPos);
                                        SplitChunk(textDrawer.Chunks, chunk, k, prevStr, tail, ref chunksCount);
                                        break;
                                    } else if (sliceType == 3) {
                                        // one first and last word, nothing to do
                                        break;
                                    }
                                }
                            }
                        }
                        strSize = textDrawer.MeasureString(chunk.Text, font);
                        chunk.Width = strSize.Width;
                        chunk.Height = strSize.Height;

                        xPos += (int)chunk.Width;
                        if (xMax < xPos) xMax = xPos;

                        int h = (int)chunk.Height;
                        if (lineHeight < h) lineHeight = h;
                    }

                    if (!string.IsNullOrEmpty(chunk.URL)) {
                        chunk.LinkRect = ExtRect.CreateBounds(prevX, prevY, xPos - prevX, lineHeight);
                    }
                }

                if (!recalcChunk) {
                    k++;
                }
            }

            return new ExtSize(xMax + 2 * textDrawer.BorderWidth, yPos + 2 * textDrawer.BorderWidth);
        }

        private static string GetSlice(string str, ref int lastPos, ref int type)
        {
            // type: -1 initial none, 0 first word, 1 any middle, 2 last word, 3 only one word in str
            int pos = str.IndexOf(' ', lastPos);
            string result;
            if (pos >= 0) {
                result = str.Substring(0, pos);
                lastPos = pos + 1;
                type = (type == -1) ? 0 : 1;
            } else {
                result = str;
                if (lastPos > 0) {
                    lastPos = -1;
                    type = 2;
                } else {
                    lastPos = -1;
                    type = 3;
                }
            }
            return result;
        }

        private static void SplitChunk(List<BBTextChunk> chunks, BBTextChunk chunk, int index, string head, string tail, ref int chunksCount)
        {
            chunk.Text = head;

            if (!string.IsNullOrEmpty(tail)) {
                var newChunk = chunk.Clone();
                newChunk.Text = tail;
                chunks.Insert(index + 1, newChunk);
                chunksCount += 1;

                ShiftChunks(chunks, index + 1, chunksCount);
            }
        }

        private static void ShiftChunks(List<BBTextChunk> chunks, int startIndex, int chunksCount)
        {
            for (int m = startIndex; m < chunksCount; m++) {
                chunks[m].Line += 1;
            }
        }
    }
}
