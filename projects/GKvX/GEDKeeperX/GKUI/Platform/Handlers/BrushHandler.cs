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
    public sealed class BrushHandler : TypeHandler<Color>, IBrush
    {
        public IColor Color
        {
            get { return UIHelper.ConvertColor(Handle); }
        }

        public BrushHandler(Color handle) : base(handle)
        {
        }
    }
}
