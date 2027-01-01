/*
 *  GEDKeeper, the personal genealogical database editor.
 *  Copyright (C) 2009-2026 by Sergey V. Zhdanovskih.
 *
 *  Licensed under the GNU General Public License (GPL) v3.
 *  See LICENSE file in the project root for full license information.
 */

using System;
using GKCore.Controllers;
using Microsoft.Maui.Controls;

namespace GKUI.Forms.Options
{
    /// <summary>
    /// The self-contained page component of the options dialog (tree design).
    /// The font selection is not supported in the mobile version.
    /// </summary>
    public sealed partial class OptionsTreeDesignPage : OptionsBasePage
    {
        public OptionsTreeDesignPage()
        {
            InitializeComponent();

            PageName = "pageTreeDesign";

            SetLabelClickEvent(lblMaleColor);
            SetLabelClickEvent(lblFemaleColor);
            SetLabelClickEvent(lblUnkSexColor);
            SetLabelClickEvent(lblUnHusbandColor);
            SetLabelClickEvent(lblUnWifeColor);
            SetLabelClickEvent(lblFragmentColor);
            // lblChartFont <- font selection is not supported on mobile
        }

        private void SetLabelClickEvent(Label label)
        {
            var tapRecognizer = new TapGestureRecognizer();
            tapRecognizer.Tapped += (s, e) => {
                PanColor_Click(s, e);
            };
            label.GestureRecognizers.Add(tapRecognizer);
        }

        private void PanColor_Click(object sender, EventArgs e)
        {
            //fController.TreeDesignPage.SelectLabColor(GetControlHandler<ILabel>(sender as Label));
        }

        private void chkSeparateDepth_CheckedChanged(object sender, EventArgs e)
        {
            GetPageController<TreeDesignPageController>()?.ChangeSeparateDepth();
        }
    }
}
