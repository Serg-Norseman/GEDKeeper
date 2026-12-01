/*
 *  GEDKeeper, the personal genealogical database editor.
 *  Copyright (C) 2009-2026 by Sergey V. Zhdanovskih.
 *
 *  Licensed under the GNU General Public License (GPL) v3.
 *  See LICENSE file in the project root for full license information.
 */

using System;
using System.Collections.Generic;
using GKCore;
using Microsoft.Maui.Controls;
using Microsoft.Maui.Graphics;

namespace GKUI.Components
{
    public class HintRequestEventArgs : EventArgs
    {
        public int FragmentNumber { get; private set; }
        public int Size { get; private set; }
        public string Hint { get; set; }

        public HintRequestEventArgs(int fragmentNumber, int size)
        {
            FragmentNumber = fragmentNumber;
            Size = size;
        }
    }

    public delegate void HintRequestEventHandler(object sender, HintRequestEventArgs args);

    /// <summary>
    /// Logarithmic graph of fragmented data (native MAUI drawing stack,
    /// GraphicsView + ICanvas).
    /// </summary>
    public class LogChart : ContentView, IDrawable
    {
        private class Fragment
        {
            public int SrcVal;

            public double Val;
            public double Log;
            public double Percent;

            public int X;
            public int Width;

            public Rect Rect;
        }

        private readonly GraphicsView fCanvas;
        private readonly List<Fragment> fList;

        public event HintRequestEventHandler OnHintRequest;

        public LogChart()
        {
            fCanvas = new GraphicsView {
                Drawable = this
            };
            fCanvas.SizeChanged += OnCanvasSizeChanged;
            Content = fCanvas;

            fList = new List<Fragment>();
        }

        private void OnCanvasSizeChanged(object sender, EventArgs e)
        {
            UpdateContents();
        }

        public void Clear()
        {
            fList.Clear();
            UpdateContents();
        }

        public void AddFragment(int val)
        {
            if (val < 1) return;

            Fragment frag = new Fragment();

            frag.SrcVal = val;
            if (val == 1) val++;
            frag.Val = val;

            fList.Add(frag);

            UpdateContents();
        }

        private void UpdateContents()
        {
            int count = fList.Count;
            if (count == 0) {
                fCanvas.Invalidate();
                return;
            }

            int wid = (int)Width - (count - 1);
            if (wid <= 0) return;

            Fragment frag;

            // this is a calculation of the simple sum of fragments
            double sum = 0.0;
            for (int i = 0; i < count; i++) {
                frag = fList[i];
                sum = sum + frag.Val;
            }

            // the calculation of the logarithm of the fragment and the sum of the logarithms
            double logSum = 0.0;
            for (int i = 0; i < count; i++) {
                frag = fList[i];
                frag.Log = Math.Log(frag.Val, sum);

                logSum = logSum + frag.Log;
            }

            // calculate visual width of the fragments and their sum
            int resWidth = 0;
            for (int i = 0; i < count; i++) {
                frag = fList[i];
                frag.Percent = frag.Log / logSum;
                frag.Width = (int)(wid * frag.Percent);

                resWidth = resWidth + frag.Width;
            }

            // to distribute the difference between the actual width of the component and the sum of the width of the fragments
            int d = wid - resWidth;
            if (d > 0) {
                // the difference distribute between the highest allocated fragments
                List<Fragment> ordList = new List<Fragment>(fList);
                ordList.Sort(new FragmentComparer());

                int idx = 0;
                while (d > 0) {
                    frag = ordList[idx];
                    frag.Width = frag.Width + 1;

                    if (idx == count - 1) {
                        idx = 0;
                    } else idx++;

                    d--;
                }
            }

            // prepare the regions of rendering fragments
            int x = 0;
            for (int i = 0; i < count; i++) {
                frag = fList[i];

                frag.X = x;
                frag.Rect = new Rect(x, 0, frag.Width, Height);
                x = x + (frag.Width + 1);
            }

            fCanvas.Invalidate();
        }

        private class FragmentComparer: IComparer<Fragment>
        {
            public int Compare(Fragment x, Fragment y)
            {
                return -x.Width.CompareTo(y.Width);
            }
        }

        public void Draw(ICanvas canvas, RectF dirtyRect)
        {
            try {
                if (dirtyRect.Width <= 0 || dirtyRect.Height <= 0) return;

                int count = fList.Count;
                if (count > 0) {
                    canvas.FillColor = Colors.Green;
                    for (int i = 0; i < count; i++) {
                        Fragment frag = fList[i];
                        DrawRect(canvas, frag.X, frag.Width, dirtyRect.Height);
                    }
                } else {
                    canvas.FillColor = Colors.Gray;
                    DrawRect(canvas, 0, dirtyRect.Width, dirtyRect.Height);
                }
            } catch (Exception ex) {
                Logger.WriteError("LogChart.Draw()", ex);
            }
        }

        private void DrawRect(ICanvas gfx, float x, float width, float height)
        {
            if (width > 0) {
                gfx.FillRectangle(x, 0, width, height);
            }
        }
    }
}
