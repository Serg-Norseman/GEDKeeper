/*
 *  GEDKeeper, the personal genealogical database editor.
 *  Copyright (C) 2009-2026 by Sergey V. Zhdanovskih.
 *
 *  Licensed under the GNU General Public License (GPL) v3.
 *  See LICENSE file in the project root for full license information.
 */

using System;
using System.IO;
using GKCore;
using ImageMagick;

namespace GKUI.Platform
{
    public static class ImageProcess
    {
        /// <summary>
        /// To avoid having to perform additional checks for bad files in GfxProvider.LoadImage(),
        /// this method should always load the stream, check the orientation, and return the prepared result.
        /// For fast loading of cached files, only BMP format is used.
        /// </summary>
        public static Stream PrepareImage(Stream inputStream)
        {
            using (var image = new MagickImage(inputStream)) {
                if (image.ColorSpace != ColorSpace.sRGB) {
                    // IM7 performs a real colorspace conversion here (CMYK/Gray → sRGB)
                    image.ColorSpace = ColorSpace.sRGB;
                }
                image.ColorType = ColorType.TrueColor;
                image.Alpha(AlphaAction.Off);
                image.AutoOrient();
                return WriteBmp16(image);
            }
        }

        private static Stream WriteBmp16(MagickImage image)
        {
            int width = (int)image.Width;
            int height = (int)image.Height;
            int rowStride = (width * 2 + 3) & ~3;   // 16bpp rows padded to 4 bytes
            int dataSize = rowStride * height;

            var outputStream = new MemoryStream(54 + dataSize);

            WriteFileHeader(outputStream, 54 + dataSize);
            WriteInfoHeader(outputStream, width, height, rowStride, image.Density);

            var data = new byte[dataSize];
            using (var pixels = image.GetPixels()) {
                for (int y = 0; y < height; y++) {
                    // BMP rows are bottom-up; Q8 quantum gives one byte per channel,
                    // "RGB" mapping drops alpha exactly like the previous Bgr565 buffer
                    byte[] row = pixels.ToByteArray(0, height - 1 - y, (uint)width, 1, PixelMapping.RGB.ToString());
                    int o = y * rowStride;
                    for (int x = 0; x < width; x++) {
                        int i = x * 3;
                        ushort rgb555 = (ushort)(0x8000 | ((row[i] >> 3) << 10) | ((row[i + 1] >> 3) << 5) | (row[i + 2] >> 3));
                        data[o + x * 2] = (byte)(rgb555 & 0xFF);
                        data[o + x * 2 + 1] = (byte)((rgb555 >> 8) & 0xFF);
                    }
                }
            }
            outputStream.Write(data, 0, dataSize);

            outputStream.Seek(0, SeekOrigin.Begin);
            return outputStream;
        }

        private static void WriteFileHeader(Stream stream, int fileSize)
        {
            stream.WriteByte((byte)'B');
            stream.WriteByte((byte)'M');
            WriteInt32(stream, fileSize);   // bfSize
            WriteInt32(stream, 0);          // bfReserved1/2
            WriteInt32(stream, 54);         // bfOffBits
        }

        private static void WriteInfoHeader(Stream stream, int width, int height, int rowStride, Density density)
        {
            GetPixelsPerMeter(density, out int xppm, out int yppm);
            WriteInt32(stream, 40);                 // biSize
            WriteInt32(stream, width);              // biWidth
            WriteInt32(stream, height);             // biHeight (positive = bottom-up)
            stream.WriteByte(1); stream.WriteByte(0);   // biPlanes
            stream.WriteByte(16); stream.WriteByte(0);  // biBitCount
            WriteInt32(stream, 0);                  // biCompression = BI_RGB
            WriteInt32(stream, rowStride * height); // biSizeImage
            WriteInt32(stream, xppm);               // biXPelsPerMeter
            WriteInt32(stream, yppm);               // biYPelsPerMeter
            WriteInt32(stream, 0);                  // biClrUsed
            WriteInt32(stream, 0);                  // biClrImportant
        }

        private static void GetPixelsPerMeter(Density density, out int xppm, out int yppm)
        {
            xppm = 0;
            yppm = 0;
            switch (density.Units) {
                case DensityUnit.PixelsPerInch:
                    if (density.X > 0) xppm = (int)Math.Round(density.X * 39.3701);
                    if (density.Y > 0) yppm = (int)Math.Round(density.Y * 39.3701);
                    break;
                case DensityUnit.PixelsPerCentimeter:
                    if (density.X > 0) xppm = (int)Math.Round(density.X * 100.0);
                    if (density.Y > 0) yppm = (int)Math.Round(density.Y * 100.0);
                    break;
            }
        }

        private static void WriteInt32(Stream stream, int value)
        {
            stream.WriteByte((byte)(value & 0xFF));
            stream.WriteByte((byte)((value >> 8) & 0xFF));
            stream.WriteByte((byte)((value >> 16) & 0xFF));
            stream.WriteByte((byte)((value >> 24) & 0xFF));
        }

        /// <summary>
        /// Fast and lightweight extracts DPI values ​​from the BMP file header.
        /// To avoid using other classes and libraries.
        /// </summary>
        public static int GetBitmapDPI(Stream stream)
        {
            try {
                stream.Seek(0, SeekOrigin.Begin);

                var signature = new byte[2];
                if (stream.Read(signature, 0, 2) != 2 || signature[0] != 'B' || signature[1] != 'M')
                    throw new ArgumentException("The file is not a BMP file");

                stream.Seek(36, SeekOrigin.Current);

                int horizontalDpi = ReadInt32(stream);  // X pixels per meter
                int verticalDpi = ReadInt32(stream);    // Y pixels per meter

                // Convert metadata of the resolution unit to pixel per inch to match the conversion below of 1 meter = 39.3701 inches
                horizontalDpi = (int)Math.Ceiling(horizontalDpi / 39.3701);
                verticalDpi = (int)Math.Ceiling(verticalDpi / 39.3701);

                stream.Seek(0, SeekOrigin.Begin);

                return Math.Max(horizontalDpi, verticalDpi);
            } catch (Exception ex) {
                Logger.WriteError("ImageProcess.GetBitmapDPI()", ex);
                return 0;
            }
        }

        private static int ReadInt32(Stream stream)
        {
            var bytes = new byte[4];
            int readBytes = stream.Read(bytes, 0, 4);
            if (readBytes != 4)
                throw new ArgumentException("Incorrect BMP file format");
            return BitConverter.ToInt32(bytes, 0);
        }
    }
}
