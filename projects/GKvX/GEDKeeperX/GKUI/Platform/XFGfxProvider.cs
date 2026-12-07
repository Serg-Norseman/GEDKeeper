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
using GKCore.Design.Graphics;
using GKUI.Components;
using Microsoft.Maui.Graphics;
using Microsoft.Maui.Graphics.Platform;
using IFont = GKCore.Design.Graphics.IFont;
using IImage = GKCore.Design.Graphics.IImage;

namespace GKUI.Platform
{
    /// <summary>
    /// The main implementation of the platform-specific graphics provider on
    /// the native MAUI drawing stack (PlatformImage/Font); since the wave 4.2
    /// it replaces the Skia-based variant.
    /// </summary>
    public class XFGfxProvider : IGraphicsProvider
    {
        public XFGfxProvider()
        {
        }

        public void FreeImage(ref IImage image)
        {
            try {
                // the MAUI IImage implementations hold no public unmanaged
                // handle, the disposal is up to the GC
                image = null;
            } catch (Exception ex) {
                Logger.WriteError("XFGfxProvider.FreeImage()", ex);
            }
        }

        public Stream CheckOrientation(Stream inputStream)
        {
            return inputStream;
        }

        public IImage LoadImage(Stream stream, int thumbWidth, int thumbHeight, ExtRect cutoutArea, bool reduce)
        {
            if (stream == null)
                throw new ArgumentNullException(nameof(stream));

            try {
                var img = PlatformImage.FromStream(stream);
                return (img != null) ? new XFImageHandler(img) : null;
            } finally {
                stream.Close();
            }
        }

        public IImage LoadImage(string fileName)
        {
            if (fileName == null)
                throw new ArgumentNullException(nameof(fileName));

            using (var stream = File.OpenRead(fileName)) {
                var img = PlatformImage.FromStream(stream);
                return (img != null) ? new XFImageHandler(img) : null;
            }
        }

        public IImage LoadResourceImage(Type baseType, string resName, ImageTarget target)
        {
            if (string.IsNullOrEmpty(resName))
                return null;

            using (var stream = GKUtils.LoadResourceStream(baseType, resName)) {
                var img = PlatformImage.FromStream(stream);
                return (img != null) ? new XFImageHandler(img) : null;
            }
        }

        public IImage LoadResourceImage(string resName, ImageTarget target, bool makeTransp = false)
        {
            return LoadResourceImage(typeof(GKUtils), resName, target);
        }

        public void SaveImage(IImage image, string fileName)
        {
            // TODO: fix it!

            /*if (image == null)
                throw new ArgumentNullException(nameof(image));

            if (fileName == null)
                throw new ArgumentNullException(nameof(fileName));

            ((ImageHandler)image).Handle.Save(fileName, ImageFormat.Bmp);*/
        }

        public IFont CreateFont(string fontName, float size, bool bold)
        {
            // the MAUI Graphics font is a name/weight/style descriptor; the
            // size is kept separately in the FontHandle (the synthetic bold
            // emboldening of the Skia era is lost - only the weight of the
            // family is set)
            var font = new Font(fontName, bold ? FontWeights.Bold : FontWeights.Regular, FontStyleType.Normal);
            var handle = new FontHandle() {
                Font = font,
                Size = size
            };
            return new FontHandler(handle);
        }

        public IColor CreateColor(int argb)
        {
            byte alpha, red, green, blue;
            GfxHelper.DecomposeARGB(argb, out alpha, out red, out green, out blue);

            Color color = Color.FromRgba(red, green, blue, (byte)255);
            return new ColorHandler(color);
        }

        public IColor CreateColor(string signature)
        {
            Color color = Color.FromArgb(signature);
            return new ColorHandler(color);
        }

        public ExtSizeF GetTextSize(string text, IFont font, object target)
        {
            // the measurement goes through the renderer (XFGfxRenderer.GetTextSize,
            // on the live ICanvas), not through the provider
            var canvas = target as ICanvas;
            if (canvas == null) {
                return new ExtSizeF();
            } else {
                var fh = ((FontHandler)font).Handle;
                var size = canvas.GetStringSize(text, fh.Font, fh.Size);
                return new ExtSizeF(size.Width, fh.Size);
            }
        }

        public string GetDefaultFontName()
        {
            string fontName;
#if __MonoCS__
            fontName = "Noto Sans";
#else
            fontName = "Verdana";
#endif
            return fontName;
        }

        public float GetDefaultFontSize()
        {
            return 14.0f;
        }
    }
}
