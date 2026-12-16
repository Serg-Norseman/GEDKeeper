/*
 *  GEDKeeper, the personal genealogical database editor.
 *  Copyright (C) 2009-2026 by Sergey V. Zhdanovskih.
 *
 *  Licensed under the GNU General Public License (GPL) v3.
 *  See LICENSE file in the project root for full license information.
 */

using System;
using GKCore.Charts;
using GKCore.Controllers;
using GKCore.Design;
using GKCore.Design.Views;
using GKCore.Lists;
using GKUI.Components;

namespace GKUI.Forms
{
    public sealed partial class TreeFilterDlg : CommonDialog<ITreeFilterDlg, TreeFilterDlgController>, ITreeFilterDlg
    {
        private readonly GKSheetList fPersonsList;

        public ChartFilter Filter
        {
            get { return fController.Filter; }
            set { fController.Filter = value; }
        }

        public TreeFilterDlg(IBaseWindow baseWin)
        {
            InitializeComponent();

            fPersonsList = new GKSheetList(Panel1);

            fController = new TreeFilterDlgController(this);
            fController.InitView(baseWin);
        }

        private void rbCutNoneClick(object sender, EventArgs e)
        {
            fController.ChangeCutMode();
        }

        private void chkHideDatesAfterBoundary_CheckedChanged(object sender, EventArgs e)
        {
            txtDateBoundary.Enabled = chkHideDatesAfterBoundary.Checked;
        }

        private void TreeFilterDlg_Load(object sender, EventArgs e)
        {
            fController.UpdateView();
        }
    }
}
