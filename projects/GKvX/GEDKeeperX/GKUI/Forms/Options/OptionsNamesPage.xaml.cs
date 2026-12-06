/*
 *  GEDKeeper, the personal genealogical database editor.
 *  Copyright (C) 2009-2026 by Sergey V. Zhdanovskih.
 *
 *  Licensed under the GNU General Public License (GPL) v3.
 *  See LICENSE file in the project root for full license information.
 */

using System;
using GKCore.Controllers;
using GKCore.Locales;

namespace GKUI.Forms.Options
{
    /// <summary>
    /// The self-contained page component of the options dialog (names).
    /// </summary>
    public sealed partial class OptionsNamesPage : OptionsBasePage
    {
        public OptionsNamesPage()
        {
            InitializeComponent();

            PageName = "pageNames";
            HeaderText = LangMan.LS(LSID.Names);
        }

        private void rgFNPFormat_CheckedChanged(object sender, EventArgs e)
        {
            GetPageController<NamesPageController>()?.ChangeFNPFormat();
        }

        private void chkExtendWomanSurnames_CheckedChanged(object sender, EventArgs e)
        {
            GetPageController<NamesPageController>()?.ChangeExtendWomanSurnames();
        }
    }
}
