/*
 *  GEDKeeper, the personal genealogical database editor.
 *  Copyright (C) 2009-2026 by Sergey V. Zhdanovskih.
 *
 *  Licensed under the GNU General Public License (GPL) v3.
 *  See LICENSE file in the project root for full license information.
 */

using System;
using System.Threading.Tasks;
using Eto.Drawing;
using Eto.Forms;
using Eto.Serialization.Xaml;
using GKCore;
using GKCore.Controllers;
using GKCore.Design.Graphics;
using GKCore.Options;
using GKUI.Components;
using GKUI.Platform.Handlers;

namespace GKUI.Forms.Options
{
    /// <summary>
    /// The self-contained page component of the options dialog (common view).
    /// </summary>
    public sealed class OptionsViewCommonPage : OptionsBasePage
    {
#pragma warning disable CS0649
        private GroupBox grpDateFormat;
#pragma warning restore CS0649

        public OptionsViewCommonPage()
        {
            XamlReader.Load(this);
            UIHelper.FixRadioButtons(this, grpDateFormat);
        }

        private async void panUIFont_Click(object sender, EventArgs e)
        {
            await ChangeFont(GlobalOptions.Instance);
            GetPageController<ViewCommonPageController>()?.UpdateUIFont();
        }

        private static async Task ChangeFont(IFontOptions opts)
        {
            var sdFont = new Font(opts.DefFontName, opts.DefFontSize);
            IFont font = new FontHandler(sdFont);
            font = await AppHost.StdDialogs.SelectFont(font);
            if (font != null) {
                opts.DefFontName = font.Name;
                opts.DefFontSize = (int)(Math.Round(font.Size));
            }
        }
    }
}
