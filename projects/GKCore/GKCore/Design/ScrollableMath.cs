/*
 *  GEDKeeper, the personal genealogical database editor.
 *  Copyright (C) 2009-2026 by Sergey V. Zhdanovskih.
 *
 *  Licensed under the GNU General Public License (GPL) v3.
 *  See LICENSE file in the project root for full license information.
 */

using System;
using BSLib;

namespace GKCore.Design
{
    /// <summary>
    /// The computed placement of the virtual image inside a scrollable
    /// container's viewport (see ScrollableMath.ComputePlacement).
    /// </summary>
    public struct ImagePlacement
    {
        /// <summary>
        /// The virtual image is wider than the viewport.
        /// </summary>
        public bool HasHScroll;

        /// <summary>
        /// The virtual image is taller than the viewport.
        /// </summary>
        public bool HasVScroll;

        /// <summary>
        /// The display rectangle of the virtual image inside the control
        /// (0 when scrolled, negative offset when centered).
        /// </summary>
        public ExtRect ImageRect;

        /// <summary>
        /// The visible part of the virtual image, in image (content) coordinates.
        /// </summary>
        public ExtRect ImageViewport;

        /// <summary>
        /// The scroll offset compensation for mouse coordinate mapping
        /// (see ScrollablePanel.GetImageRelativeLocation).
        /// </summary>
        public int MouseOffsetX;
        public int MouseOffsetY;
    }

    /// <summary>
    /// Pure (platform-independent) math of the viewport/image geometry of
    /// scrollable canvas containers. Shared by the ScrollablePanel
    /// implementations of all variants (GKv2/GKv3/GKvX) to keep their
    /// behavior identical; operates only on int/ExtRect values, so it is
    /// safe for every build (including TERM).
    /// </summary>
    public static class ScrollableMath
    {
        /// <summary>
        /// Computes the placement of the virtual image for the given viewport:
        /// scroll flags, the display rectangle of the image (with centering
        /// when it fits and centeredImage is set), its visible part and the
        /// mouse offset compensation.
        /// </summary>
        public static ImagePlacement ComputePlacement(ExtRect viewport, int imageWidth, int imageHeight, bool centeredImage)
        {
            bool hasHScroll = (viewport.Width < imageWidth);
            bool hasVScroll = (viewport.Height < imageHeight);

            int destX, destY;
            int mouseOffsetX, mouseOffsetY;

            if (hasHScroll) {
                destX = 0;
                mouseOffsetX = viewport.Left;
            } else {
                if (centeredImage) {
                    destX = (viewport.Width - imageWidth) / 2;
                    mouseOffsetX = -destX;
                } else {
                    destX = 0;
                    mouseOffsetX = 0;
                }
            }

            if (hasVScroll) {
                destY = 0;
                mouseOffsetY = viewport.Top;
            } else {
                if (centeredImage) {
                    destY = (viewport.Height - imageHeight) / 2;
                    mouseOffsetY = -destY;
                } else {
                    destY = 0;
                    mouseOffsetY = 0;
                }
            }

            var result = new ImagePlacement();
            result.HasHScroll = hasHScroll;
            result.HasVScroll = hasVScroll;
            result.ImageRect = ExtRect.CreateBounds(destX, destY, imageWidth, imageHeight);
            result.ImageViewport = ExtRect.CreateBounds(destX, destY,
                Math.Min(imageWidth, viewport.Width), Math.Min(imageHeight, viewport.Height));
            result.MouseOffsetX = mouseOffsetX;
            result.MouseOffsetY = mouseOffsetY;
            return result;
        }
    }
}
