/*
 *  GEDKeeper, the personal genealogical database editor.
 *  Copyright (C) 2009-2026 by Sergey V. Zhdanovskih.
 *
 *  Licensed under the GNU General Public License (GPL) v3.
 *  See LICENSE file in the project root for full license information.
 */

using System;
using GKCore.Controllers;

namespace GKUI.Forms.Options
{
    /// <summary>
    /// The self-contained page component of the options dialog (common).
    /// </summary>
    public sealed partial class OptionsCommonPage : OptionsBasePage
    {
        public OptionsCommonPage()
        {
            InitializeComponent();
        }

        private void chkOtherOption_CheckedChanged(object sender, EventArgs e)
        {
            GetPageController<CommonPageController>()?.ChangeOtherOption();
        }
    }
}
