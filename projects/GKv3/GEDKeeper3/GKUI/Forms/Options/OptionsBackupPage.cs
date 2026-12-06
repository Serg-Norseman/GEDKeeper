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
    /// The self-contained page component of the options dialog (backup).
    /// </summary>
    public sealed class OptionsBackupPage : OptionsBasePage
    {
#pragma warning disable CS0649
        private GroupBox grpFileBackup;
#pragma warning restore CS0649

        public OptionsBackupPage()
        {
            XamlReader.Load(this);
            UIHelper.FixRadioButtons(this, grpFileBackup);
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
