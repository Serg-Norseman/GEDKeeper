/*
 *  GEDKeeper, the personal genealogical database editor.
 *  Copyright (C) 2009-2026 by Sergey V. Zhdanovskih.
 *
 *  Licensed under the GNU General Public License (GPL) v3.
 *  See LICENSE file in the project root for full license information.
 */

using GKCore.Locales;

namespace GKUI.Forms.Options
{
    /// <summary>
    /// The self-contained page component of the options dialog (family book).
    /// </summary>
    public sealed partial class OptionsFamilyBookPage : OptionsBasePage
    {
        public OptionsFamilyBookPage()
        {
            InitializeComponent();

            PageName = "pageFamilyBook";
            HeaderText = LangMan.LS(LSID.FamilyBook);
        }
    }
}
