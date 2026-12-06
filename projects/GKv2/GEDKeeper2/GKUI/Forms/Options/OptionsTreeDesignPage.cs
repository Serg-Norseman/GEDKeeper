/*
 *  GEDKeeper, the personal genealogical database editor.
 *  Copyright (C) 2009-2026 by Sergey V. Zhdanovskih.
 *
 *  Licensed under the GNU General Public License (GPL) v3.
 *  See LICENSE file in the project root for full license information.
 */

using System;
using System.Threading.Tasks;
using System.Windows.Forms;
using GKCore;
using GKCore.Controllers;
using GKCore.Design.Controls;
using GKCore.Design.Graphics;
using GKCore.Options;
using GKUI.Platform.Handlers;

namespace GKUI.Forms.Options
{
    /// <summary>
    /// The self-contained page component of the options dialog (tree design).
    /// </summary>
    public sealed partial class OptionsTreeDesignPage : OptionsBasePage
    {
        public OptionsTreeDesignPage()
        {
            InitializeComponent();
            numDefaultDepth.Minimum = -1;
            numDefaultDepthAncestors.Minimum = -1;
            numDefaultDepthDescendants.Minimum = -1;
        }

        private void PanColor_Click(object sender, EventArgs e)
        {
            var controller = GetPageController<TreeDesignPageController>();
            if (controller != null) {
                controller.SelectLabColor(controller.GetControlHandler<ILabel>(sender as Label));
            }
        }

        private async void panChartFont_Click(object sender, EventArgs e)
        {
            await ChangeFont(GlobalOptions.Instance.TreeChartOptions);
            GetPageController<TreeDesignPageController>()?.UpdateTreeChartFont();
        }

        private static async Task ChangeFont(IFontOptions opts)
        {
            var sdFont = new System.Drawing.Font(opts.DefFontName, opts.DefFontSize);
            IFont font = new FontHandler(sdFont);
            font = await AppHost.StdDialogs.SelectFont(font);
            if (font != null) {
                opts.DefFontName = font.Name;
                opts.DefFontSize = (int)(Math.Round(font.Size));
            }
        }

        private void chkSeparateDepth_CheckedChanged(object sender, EventArgs e)
        {
            GetPageController<TreeDesignPageController>()?.ChangeSeparateDepth();
        }
    }
}
