/*
 *  GEDKeeper, the personal genealogical database editor.
 *  Copyright (C) 2009-2026 by Sergey V. Zhdanovskih.
 *
 *  Licensed under the GNU General Public License (GPL) v3.
 *  See LICENSE file in the project root for full license information.
 */

using System;
using Eto.Serialization.Xaml;
using GKCore.Controllers;

namespace GKUI.Forms.Options
{
    /// <summary>
    /// The self-contained page component of the options dialog (individuals, columns editor).
    /// </summary>
    public sealed class OptionsColumnsPage : OptionsBasePage
    {
        public OptionsColumnsPage()
        {
            XamlReader.Load(this);
        }

        private void btnColumnUp_Click(object sender, EventArgs e)
        {
            GetPageController<ColumnsPageController>()?.MoveColumnUp();
        }

        private void btnColumnDown_Click(object sender, EventArgs e)
        {
            GetPageController<ColumnsPageController>()?.MoveColumnDown();
        }
    }
}
