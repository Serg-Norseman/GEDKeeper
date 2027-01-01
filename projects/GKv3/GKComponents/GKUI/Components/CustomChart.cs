/*
 *  GEDKeeper, the personal genealogical database editor.
 *  Copyright (C) 2009-2026 by Sergey V. Zhdanovskih.
 *
 *  Licensed under the GNU General Public License (GPL) v3.
 *  See LICENSE file in the project root for full license information.
 */

using System;
using BSLib;
using Eto.Drawing;
using Eto.Forms;
using GKCore;
using GKCore.Charts;
using GKCore.Design.Graphics;
using GKCore.Export.Formats;
using GKCore.Locales;
using GKUI.Platform.Handlers;

namespace GKUI.Components
{
    public abstract class CustomChart : ScrollablePanel, IPrintable, IContextMenuHost
    {
        private readonly NavigationStack<object> fNavman;
        protected IChartLayout fLayout;
        protected bool fPaintLock;
        protected ChartRenderer fRenderer;


        public Image BackgroundImage { get; set; }

        public event EventHandler NavRefresh;

        public virtual float Scale
        {
            get { return 0; }
        }


        protected CustomChart()
        {
            CenteredImage = true;

            fNavman = new NavigationStack<object>();
        }

        public virtual void SetScale(float value)
        {
        }

        protected override void OnKeyDown(KeyEventArgs e)
        {
            switch (e.Key) {
                case Keys.Keypad4:
                case Keys.Left:
                    AdjustScroll(-SmallChange, 0);
                    e.Handled = true;
                    break;

                case Keys.Keypad6:
                case Keys.Right:
                    AdjustScroll(+SmallChange, 0);
                    e.Handled = true;
                    break;

                case Keys.Keypad8:
                case Keys.Up:
                    AdjustScroll(0, -SmallChange);
                    e.Handled = true;
                    break;

                case Keys.Keypad2:
                case Keys.Down:
                    AdjustScroll(0, +SmallChange);
                    e.Handled = true;
                    break;

                case Keys.Keypad9:
                case Keys.PageUp:
                    if (Keys.None == e.Modifiers) {
                        AdjustScroll(0, -LargeChange);
                    } else if (Keys.Shift == e.Modifiers) {
                        AdjustScroll(-LargeChange, 0);
                    }
                    e.Handled = true;
                    break;

                case Keys.Keypad3:
                case Keys.PageDown:
                    if (Keys.None == e.Modifiers) {
                        AdjustScroll(0, +LargeChange);
                    } else if (Keys.Shift == e.Modifiers) {
                        AdjustScroll(+LargeChange, 0);
                    }
                    e.Handled = true;
                    break;

                case Keys.Keypad7:
                case Keys.Home:
                    if (Keys.None == e.Modifiers) {
                        AdjustScroll(0, -Viewport.Height);
                    } else if (Keys.Shift == e.Modifiers) {
                        AdjustScroll(-Viewport.Width, 0);
                    }
                    e.Handled = true;
                    break;

                case Keys.Keypad1:
                case Keys.End:
                    if (Keys.None == e.Modifiers) {
                        AdjustScroll(0, Viewport.Height);
                    } else if (Keys.Shift == e.Modifiers) {
                        AdjustScroll(+Viewport.Width, 0);
                    }
                    e.Handled = true;
                    break;

                case Keys.Backspace:
                    NavPrev();
                    e.Handled = true;
                    break;

                default:
                    base.OnKeyDown(e);
                    break;
            }
        }

        #region Print and snaphots support

        public abstract ExtSize GetImageSize();
        public abstract void RenderImage(RenderTarget target, bool forciblyCentered = false);

        /// <summary>
        ///   The size of the exported image: the derived box can add the
        ///   page margins over the interactive canvas size (the mosaic
        ///   composition carries the placement gap as the margins).
        /// </summary>
        public virtual ExtSize GetSnapshotSize()
        {
            return GetImageSize();
        }

        public bool IsLandscape()
        {
            ExtSize imageSize = GetSnapshotSize();
            return (imageSize.Height < imageSize.Width);
        }

        public IImage GetPrintableImage()
        {
            ExtSize imageSize = GetSnapshotSize();

            var image = new Bitmap(imageSize.Width, imageSize.Height, PixelFormat.Format24bppRgb);
            using (Graphics gfx = new Graphics(image)) {
#if OS_LINUX
                gfx.FillRectangle(Colors.White, 0, 0, imageSize.Width, imageSize.Height);
#endif

                fRenderer.SetTarget(gfx);
                RenderImage(RenderTarget.Printer);
            }

            return new ImageHandler(image);
        }

        public void CopySnapshot()
        {
            ExtSize imageSize = GetSnapshotSize();

            Bitmap pic;
            try {
                pic = new Bitmap(imageSize.Width, imageSize.Height, PixelFormat.Format24bppRgb);
            } catch {
                AppHost.StdDialogs.ShowError(LangMan.LS(LSID.TooMuchWidth));
                return;
            }

            try {
                using (Graphics gfx = new Graphics(pic)) {
                    fRenderer.SetTarget(gfx);
                    RenderImage(RenderTarget.Screen);
                }

                AppHost.Instance.SetClipboardImage(pic);
            } finally {
                pic.Dispose();
            }
        }

        public void SaveSnapshot(string fileName)
        {
            string ext = FileHelper.GetFileExtension(fileName);

            ExtSize imageSize = GetSnapshotSize();

            if (ext == ".svg") {
                RenderSVG(fileName);
                return;
            } else if (ext == ".pdf") {
                RenderPDF(fileName);
                return;
            }

            if ((ext == ".bmp" || ext == ".jpg") && imageSize.Width >= 65535) {
                AppHost.StdDialogs.ShowError(LangMan.LS(LSID.TooMuchWidth));
            } else {
                ImageFormat imFmt = UIHelper.DetermineImageFormat(ext, ImageFormat.Png);

                Bitmap pic;
                try {
                    pic = new Bitmap(imageSize.Width, imageSize.Height, PixelFormat.Format24bppRgb);
                } catch {
                    AppHost.StdDialogs.ShowError(LangMan.LS(LSID.TooMuchWidth));
                    return;
                }

                try {
                    using (Graphics gfx = new Graphics(pic)) {
                        fRenderer.SetTarget(gfx);
                        RenderImage(RenderTarget.RasterFile);
                    }

                    pic.Save(fileName, imFmt);
                } finally {
                    pic.Dispose();
                }
            }
        }

        private void RenderSVG(string fileName)
        {
            var prevRenderer = fRenderer;
            var prevScale = this.Scale;

            using (var gfx = CreateGraphics()) {
                var svgRenderer = new SVGRenderer(fileName);
                SetRenderer(svgRenderer);

                fRenderer.SetTarget(gfx);
                this.SetScale(1.0f);

                ExtSize imageSize = GetSnapshotSize();
                svgRenderer.SetViewBox(imageSize.Width, imageSize.Height);

                fRenderer.BeginDrawing();
                try {
                    RenderImage(RenderTarget.SVG);
                } finally {
                    fRenderer.EndDrawing();

                    SetRenderer(prevRenderer);
                    this.SetScale(prevScale);
                }
            }
        }

        private void RenderPDF(string fileName)
        {
            fPaintLock = true;

            var prevRenderer = fRenderer;
            var prevScale = this.Scale;

            var pdfWriter = new PDFWriter(PDFPageSize.A4, true);
            pdfWriter.SetFileName(fileName);
            pdfWriter.BeginWrite();

            var renderer = pdfWriter.GetPageRenderer();
            SetRenderer(renderer);

            this.SetScale(1.0f);
            var imageSize = GetSnapshotSize();
            pdfWriter.SetPageSize(imageSize);
            ((PDFRenderer)renderer).SetPageSize(imageSize);

            // It is necessary to recreate the document with new page parameters
            // (the first one will not be saved by default, because it is empty).
            pdfWriter.NewPage();

            renderer.BeginDrawing();
            try {
                RenderImage(RenderTarget.Printer);
            } finally {
                renderer.EndDrawing();
                pdfWriter.EndWrite();

                SetRenderer(prevRenderer);
                this.SetScale(prevScale);

                fPaintLock = false;
            }
        }

        public virtual void SetLayout(IChartLayout layout)
        {
            fLayout = layout;
        }

        public virtual void SetRenderer(ChartRenderer renderer)
        {
            fRenderer = renderer;
        }

        #endregion

        #region Navigation support

        private void DoNavRefresh()
        {
            NavRefresh?.Invoke(this, null);
        }

        protected abstract void SetNavObject(object obj);

        public bool NavAdd(object obj)
        {
            if (obj != null) {
                fNavman.Current = obj;
                return true;
            }
            return false;
        }

        public bool NavCanBackward()
        {
            return fNavman.CanBackward();
        }

        public bool NavCanForward()
        {
            return fNavman.CanForward();
        }

        public void NavNext()
        {
            if (!fNavman.CanForward()) return;

            SetNavObject(fNavman.Next());
            DoNavRefresh();
        }

        public void NavPrev()
        {
            if (!fNavman.CanBackward()) return;

            SetNavObject(fNavman.Back());
            DoNavRefresh();
        }

        #endregion
    }
}
