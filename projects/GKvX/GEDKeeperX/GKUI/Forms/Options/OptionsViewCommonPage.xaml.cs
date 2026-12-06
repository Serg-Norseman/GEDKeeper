/*
 *  GEDKeeper, the personal genealogical database editor.
 *  Copyright (C) 2009-2026 by Sergey V. Zhdanovskih.
 *
 *  Licensed under the GNU General Public License (GPL) v3.
 *  See LICENSE file in the project root for full license information.
 */

namespace GKUI.Forms.Options
{
    /// <summary>
    /// The self-contained page component of the options dialog (common view).
    /// The UI font selection is not supported in the mobile version.
    /// </summary>
    public sealed partial class OptionsViewCommonPage : OptionsBasePage
    {
        public OptionsViewCommonPage()
        {
            InitializeComponent();

            PageName = "pageViewCommon";
        }
    }
}
