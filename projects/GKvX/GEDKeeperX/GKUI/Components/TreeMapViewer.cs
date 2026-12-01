/*
 *  GEDKeeper, the personal genealogical database editor.
 *  Copyright (C) 2009-2026 by Sergey V. Zhdanovskih.
 *
 *  Licensed under the GNU General Public License (GPL) v3.
 *  See LICENSE file in the project root for full license information.
 */

using System;
using System.Collections.Generic;
using BSLib.DataViz.TreeMap;
using GKCore;
using Microsoft.Maui.Controls;
using Microsoft.Maui.Graphics;
using Font = Microsoft.Maui.Graphics.Font;

namespace GKUI.Components
{
    public class PaintItemEventArgs : EventArgs
    {
        private readonly ICanvas canvas;
        private readonly MapItem item;

        public ICanvas Canvas
        {
            get { return canvas; }
        }

        public MapItem Item
        {
            get { return item; }
        }

        public PaintItemEventArgs(ICanvas canvas, MapItem item)
        {
            if (canvas == null) {
                throw new ArgumentNullException(nameof(canvas));
            }

            this.canvas = canvas;
            this.item = item;
        }
    }

    public delegate void PaintItemEventHandler(object sender, PaintItemEventArgs args);

    /// <summary>
    /// TreeMap Viewer's control (native MAUI drawing stack, GraphicsView + ICanvas).
    /// </summary>
    public class TreeMapViewer : ContentView, IDrawable
    {
        public const float NameFontSize = 9.0f;

        private readonly GraphicsView fCanvas;
        private MapItem fCurrentItem;
        private int fItemsPadding;
        private TreemapModel fModel;
        private MapItem fRootItem;
        private bool fShowNames;
        private MapItem fUpperItem;

        public MapItem CurrentItem
        {
            get {
                return fCurrentItem;
            }
        }

        public int ItemsPadding
        {
            get {
                return fItemsPadding;
            }
            set {
                if (fItemsPadding != value) {
                    fItemsPadding = value;
                    UpdateView();
                }
            }
        }

        public TreemapModel Model
        {
            get {
                return fModel;
            }
            set {
                fModel = value;
                UpdateView();
            }
        }

        public MapItem RootItem
        {
            get { return fRootItem; }
            set {
                if (fRootItem != value) {
                    fRootItem = value;
                    UpdateView();
                }
            }
        }

        public bool ShowNames
        {
            get {
                return fShowNames;
            }
            set {
                if (fShowNames != value) {
                    fShowNames = value;
                    UpdateView();
                }
            }
        }

        public MapItem UpperItem
        {
            get {
                return fUpperItem;
            }
        }

        public event PaintItemEventHandler PaintItem;

        public event EventHandler MouseDoubleClick;


        public TreeMapViewer()
        {
            fCanvas = new GraphicsView {
                Drawable = this
            };
            Content = fCanvas;

            fItemsPadding = 4;
            fModel = new TreemapModel();
            fModel.CreatingItem += CreateSimpleItem;
        }

        private MapItem CreateSimpleItem(MapItem parent, string name, double size)
        {
            return new MapItem(parent, name, size);
        }

        private List<MapItem> GetRootList()
        {
            return (fRootItem == null) ? fModel.Items : fRootItem.Items;
        }

        public void UpdateView()
        {
            try {
                double width = fCanvas.Width;
                double height = fCanvas.Height;
                if (width > 0 && height > 0) {
                    List<MapItem> itemsList = GetRootList();
                    int headerHeight = /*(fShowNames) ? Font.Height :*/ fItemsPadding;

                    fModel.CalcLayout(itemsList, new MapRect(0, 0f, (float)width, (float)height), headerHeight, fItemsPadding);

                    fCanvas.Invalidate();
                }
            } catch {
            }
        }

        protected override void OnSizeAllocated(double width, double height)
        {
            base.OnSizeAllocated(width, height);
            UpdateView();
        }

        public void Draw(ICanvas canvas, RectF dirtyRect)
        {
            try {
                if (dirtyRect.Width <= 0 || dirtyRect.Height <= 0) return;

                var itemsList = GetRootList();
                if (itemsList.Count > 0) {
                    PaintItems(canvas, itemsList);
                } else {
                    canvas.FillColor = Colors.Silver;
                    canvas.FillRectangle(0, 0, dirtyRect.Width, dirtyRect.Height);
                }
            } catch (Exception ex) {
                Logger.WriteError("TreeMapViewer.Draw()", ex);
            }
        }

        protected virtual void PaintItems(ICanvas gfx, IList<MapItem> items)
        {
            int num = items.Count;
            for (int i = 0; i < num; i++) {
                MapItem item = items[i];
                OnPaintItem(gfx, item);
            }
        }

        protected virtual void OnPaintItem(ICanvas gfx, MapItem item)
        {
            var handler = PaintItem;
            if (handler != null) {
                handler(this, new PaintItemEventArgs(gfx, item));
            } else {
                var rect = item.Bounds;
                if (rect.W > 2 && rect.H > 2) {
                    gfx.FillColor = Colors.Silver;
                    gfx.FillRectangle(rect.X, rect.Y, rect.W, rect.H);

                    gfx.StrokeColor = Colors.Black;
                    gfx.StrokeSize = 1;
                    gfx.DrawRectangle(rect.X, rect.Y, rect.W, rect.H);

                    gfx.Font = Font.Default;
                    gfx.FontSize = NameFontSize;
                    gfx.FontColor = Colors.Black;

                    var textSize = gfx.GetStringSize(item.Name, Font.Default, NameFontSize);
                    float baseline = rect.Y + textSize.Height * 0.78f;
                    gfx.DrawString(item.Name, rect.X, baseline, HorizontalAlignment.Left);
                }
            }
            PaintItems(gfx, item.Items);
        }
    }
}
