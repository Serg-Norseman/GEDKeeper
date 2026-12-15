/*
 *  GEDKeeper, the personal genealogical database editor.
 *  Copyright (C) 2009-2026 by Sergey V. Zhdanovskih.
 *
 *  Licensed under the GNU General Public License (GPL) v3.
 *  See LICENSE file in the project root for full license information.
 */

using System;
using Eto.Forms;
using Eto.Serialization.Xaml;
using GKCore.Controllers;
using GKCore.Design;
using GKCore.Design.Views;

namespace GKUI.Forms
{
    public partial class ChronicleWin : CommonDialog<IChronicleWin, ChronicleController>, IChronicleWin
    {
        public ChronicleWin(IBaseWindow baseWin)
        {
            XamlReader.Load(this);

            fController = new ChronicleController(this);
            fController.InitView(baseWin);
        }

        private void WidgetForm_Load(object sender, EventArgs e)
        {
            fController.UpdateView();
        }

        private void Form_KeyDown(object sender, KeyEventArgs e)
        {
            if (e.Key == Keys.Escape) Close();
        }
    }
}
