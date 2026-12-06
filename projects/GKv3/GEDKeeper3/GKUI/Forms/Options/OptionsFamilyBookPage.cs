/*
 *  GEDKeeper, the personal genealogical database editor.
 *  Copyright (C) 2009-2026 by Sergey V. Zhdanovskih.
 *
 *  Licensed under the GNU General Public License (GPL) v3.
 *  See LICENSE file in the project root for full license information.
 */

using Eto.Serialization.Xaml;

namespace GKUI.Forms.Options
{
    /// <summary>
    /// The self-contained page component of the options dialog (family book).
    /// The page exists only in GKv3.
    /// </summary>
    public sealed class OptionsFamilyBookPage : OptionsBasePage
    {
        public OptionsFamilyBookPage()
        {
            XamlReader.Load(this);
        }
    }
}
