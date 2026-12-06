/*
 *  GEDKeeper, the personal genealogical database editor.
 *  Copyright (C) 2009-2026 by Sergey V. Zhdanovskih.
 *
 *  Licensed under the GNU General Public License (GPL) v3.
 *  See LICENSE file in the project root for full license information.
 */

using GKCore.Locales;

namespace GKUI.Forms.Options
{
    /// <summary>
    /// The self-contained page component of the options dialog (file backup).
    /// The controls of the extended backup are absent in the mobile version.
    /// </summary>
    public sealed partial class OptionsBackupPage : OptionsBasePage
    {
        public OptionsBackupPage()
        {
            InitializeComponent();

            PageName = "pageComBackup";
            HeaderText = LangMan.LS(LSID.FileBackup);
        }
    }
}
