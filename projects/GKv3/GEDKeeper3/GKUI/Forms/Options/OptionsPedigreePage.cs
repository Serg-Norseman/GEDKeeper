/*
 *  GEDKeeper, the personal genealogical database editor.
 *  Copyright (C) 2009-2026 by Sergey V. Zhdanovskih.
 *
 *  Licensed under the GNU General Public License (GPL) v3.
 *  See LICENSE file in the project root for full license information.
 */

using Eto.Forms;
using Eto.Serialization.Xaml;
using GKUI.Components;

namespace GKUI.Forms.Options
{
    /// <summary>
    /// The self-contained page component of the options dialog (pedigrees).
    /// </summary>
    public sealed class OptionsPedigreePage : OptionsBasePage
    {
#pragma warning disable CS0649
        private GroupBox grpPedigreeFormat;
#pragma warning restore CS0649

        public OptionsPedigreePage()
        {
            XamlReader.Load(this);
            UIHelper.FixRadioButtons(this, grpPedigreeFormat);
        }
    }
}
