/*
 *  GEDKeeper, the personal genealogical database editor.
 *  Copyright (C) 2009-2026 by Sergey V. Zhdanovskih.
 *
 *  Licensed under the GNU General Public License (GPL) v3.
 *  See LICENSE file in the project root for full license information.
 */

using System;
using GKCore;
using GKCore.Controllers;
using GKCore.Design;
using GKCore.Design.Views;

namespace GKUI.Forms
{
    public sealed partial class TTPatSearchDlg : CommonDialog<IPatriarchsSearchDlg, PatriarchsSearchController>, IPatriarchsSearchDlg
    {
        public TTPatSearchDlg(IBaseWindow baseWin)
        {
            InitializeComponent();

            fController = new PatriarchsSearchController(this);
            fController.InitView(baseWin);
        }

        private void ListPatriarchs_DblClick(object sender, EventArgs e)
        {
            fController.SelectPatriarch();
        }

        private void btnPatSearch_Click(object sender, EventArgs e)
        {
            fController.Search();
        }

        private void btnSetPatriarch_Click(object sender, EventArgs e)
        {
            fController.SetPatriarch();
        }

        private async void btnPatriarchsDiagram_Click(object sender, EventArgs e)
        {
            try {
                // a non-modal window pushed while this modal dialog is on top
                // stays invisible beneath it; close the dialog first
                await Close(DialogResult.Cancel);
                fController.ShowPatriarchsDiagram();
            } catch (Exception ex) {
                Logger.WriteError("TTPatSearchDlg.btnPatriarchsDiagram_Click()", ex);
            }
        }
    }
}
