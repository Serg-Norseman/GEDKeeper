/*
 *  GEDKeeper, the personal genealogical database editor.
 *  Copyright (C) 2009-2026 by Sergey V. Zhdanovskih.
 *
 *  Licensed under the GNU General Public License (GPL) v3.
 *  See LICENSE file in the project root for full license information.
 */

using BSLib;
using mgFont = Microsoft.Maui.Graphics.Font;
using IFont = GKCore.Design.Graphics.IFont;

namespace GKUI.Components
{
    /// <summary>
    /// The MAUI Graphics font descriptor (IFont/Font is a name/weight/style
    /// descriptor without a size) + the separately kept font size.
    /// </summary>
    public class FontHandle
    {
        public mgFont Font;
        public float Size;
    }


    /// <summary>
    /// 
    /// </summary>
    public sealed class FontHandler : TypeHandler<FontHandle>, IFont
    {
        public string FontFamilyName
        {
            get { return Handle.Font.Name; }
        }

        public string Name
        {
            get { return Handle.Font.Name; }
        }

        public float Size
        {
            get { return Handle.Size; }
        }

        public float Height
        {
            get { return Handle.Size /* pixels! */; }
        }

        public FontHandler(FontHandle handle) : base(handle)
        {
        }
    }
}
