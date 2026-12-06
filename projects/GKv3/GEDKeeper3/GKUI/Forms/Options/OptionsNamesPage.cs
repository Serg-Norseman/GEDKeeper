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
using GKUI.Components;

namespace GKUI.Forms.Options
{
    /// <summary>
    /// The self-contained page component of the options dialog (names).
    /// </summary>
    public sealed class OptionsNamesPage : OptionsBasePage
    {
#pragma warning disable CS0649
        private GroupBox rgFNPFormat;
        private GroupBox grpAdvancedNames;
#pragma warning restore CS0649

        public OptionsNamesPage()
        {
            XamlReader.Load(this);
            UIHelper.FixRadioButtons(this, rgFNPFormat);
            UIHelper.FixRadioButtons(this, grpAdvancedNames);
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
