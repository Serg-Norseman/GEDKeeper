/*
 *  GEDKeeper, the personal genealogical database editor.
 *  Copyright (C) 2009-2026 by Sergey V. Zhdanovskih.
 *
 *  Licensed under the GNU General Public License (GPL) v3.
 *  See LICENSE file in the project root for full license information.
 */

using System.Collections.Generic;

namespace GKCore.Charts
{
    /// <summary>
    /// The kinds of the auxiliary polylines of the tree chart, routed around
    /// the cards by the LineRouter.
    /// </summary>
    public enum RoutedLineKind
    {
        /// <summary>The lines of the person associations.</summary>
        Association,

        /// <summary>The lines connecting the reduction duplicates to the original persons.</summary>
        Reduction,

        /// <summary>Reserved: the bridges between the tree fragments.</summary>
        Fragment
    }

    /// <summary>
    /// The auxiliary polyline of the tree chart: the ordered segments from
    /// the source to the destination, with the selection state.
    /// </summary>
    public sealed class RoutedLine
    {
        public readonly RoutedLineKind Kind;
        public readonly List<LineHandle> Segments;
        public bool Selected;

        public RoutedLine(RoutedLineKind kind)
        {
            Kind = kind;
            Segments = new List<LineHandle>();
            Selected = false;
        }
    }
}
