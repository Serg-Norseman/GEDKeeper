/*
 *  GEDKeeper, the personal genealogical database editor.
 *  Copyright (C) 2009-2026 by Sergey V. Zhdanovskih.
 *
 *  Licensed under the GNU General Public License (GPL) v3.
 *  See LICENSE file in the project root for full license information.
 */

using BSLib;
using GKCore.Design.Graphics;
using Microsoft.Maui.Graphics;

namespace GKUI.Components
{
    /// <summary>
    /// Mutable stroke settings. ICanvas keeps the stroke state on the canvas
    /// itself (StrokeColor/StrokeSize/StrokeDashPattern), not in a pen object,
    /// so the renderer applies this handle to the canvas state before every
    /// stroke operation.
    /// </summary>
    public class PenHandle
    {
        public Color Color;
        public float Width;
        public float[] DashPattern;
    }


    /// <summary>
    /// 
    /// </summary>
    public sealed class PenHandler : TypeHandler<PenHandle>, IPen
    {
        public IColor Color
        {
            get { return UIHelper.ConvertColor(Handle.Color); }
            set { Handle.Color = ((ColorHandler)value).Handle; }
        }

        public float DashOffset { get; set; }

        public float Width
        {
            get { return Handle.Width; }
        }

        public PenHandler(PenHandle handle) : base(handle)
        {
        }
    }
}
