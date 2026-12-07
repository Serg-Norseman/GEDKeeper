/*
 *  GEDKeeper, the personal genealogical database editor.
 *  Copyright (C) 2009-2026 by Sergey V. Zhdanovskih.
 *
 *  Licensed under the GNU General Public License (GPL) v3.
 *  See LICENSE file in the project root for full license information.
 */

using System.IO;
using BSLib;
using IImage = GKCore.Design.Graphics.IImage;
using mgImage = Microsoft.Maui.Graphics.IImage;
using mgImageFormat = Microsoft.Maui.Graphics.ImageFormat;

namespace GKUI.Components
{
    /// <summary>
    /// The GKCore IImage wrapper over the platform image of the native MAUI
    /// drawing stack (Microsoft.Maui.Graphics.IImage, e.g. PlatformImage).
    /// </summary>
    public sealed class XFImageHandler : TypeHandler<mgImage>, IImage
    {
        public int Height
        {
            get { return (int)Handle.Height; }
        }

        public int Width
        {
            get { return (int)Handle.Width; }
        }

        public XFImageHandler(mgImage handle) : base(handle)
        {
        }

        public byte[] GetBytes()
        {
            return GetBytes("png");
        }

        public byte[] GetBytes(string format)
        {
            using (var stream = GetStream(format)) {
                return stream.ToArray();
            }
        }

        public MemoryStream GetStream(string format)
        {
            // the platform images support only png/jpeg (Android); the rest
            // of the formats falls back to png
            var imgFormat = (format == "jpeg") ? mgImageFormat.Jpeg : mgImageFormat.Png;

            var stream = new MemoryStream();
            Handle.Save(stream, imgFormat, 1.0f);
            // the stream is returned positioned at the beginning (the
            // consumers pass it to ImageSource.FromStream and the like)
            return new MemoryStream(stream.ToArray());
        }

        public IImage Resize(int newWidth, int newHeight)
        {
            var resized = Handle.Resize(newWidth, newHeight);
            return (resized != null) ? new XFImageHandler(resized) : this;
        }
    }
}
