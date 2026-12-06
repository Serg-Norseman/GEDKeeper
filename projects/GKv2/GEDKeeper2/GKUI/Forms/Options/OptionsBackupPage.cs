/*
 *  GEDKeeper, the personal genealogical database editor.
 *  Copyright (C) 2009-2026 by Sergey V. Zhdanovskih.
 *
 *  Licensed under the GNU General Public License (GPL) v3.
 *  See LICENSE file in the project root for full license information.
 */

using System;
using GKCore.Controllers;

namespace GKUI.Forms.Options
{
    /// <summary>
    /// The self-contained page component of the options dialog (file backup).
    /// </summary>
    public sealed partial class OptionsBackupPage : OptionsBasePage
    {
        public OptionsBackupPage()
        {
            InitializeComponent();
        }

        private void chkExtBackupEnabled_CheckedChanged(object sender, EventArgs e)
        {
            GetPageController<BackupPageController>()?.CheckExtBackup();
        }

        private void btnExtBackupFolderChoose_Click(object sender, EventArgs e)
        {
            GetPageController<BackupPageController>()?.SelectExtBackupFolder();
        }
    }
}
