/*
 *  GEDKeeper, the personal genealogical database editor.
 *  Copyright (C) 2009-2026 by Sergey V. Zhdanovskih.
 *
 *  Licensed under the GNU General Public License (GPL) v3.
 *  See LICENSE file in the project root for full license information.
 */

using System;
using Eto.Drawing;
using Eto.Forms;
using Eto.Serialization.Xaml;
using GKCore;
using GKCore.Controllers;
using GKCore.Design.Views;
using GKUI.Platform;
using GKUI.Themes;

namespace GKUI.Forms
{
    public sealed partial class AboutDlg : CommonDialog<IAboutDlg, AboutDlgController>, IAboutDlg
    {
        #region Design components
#pragma warning disable CS0169, CS0649, IDE0044, IDE0051

        private Label lblVersion;
        private Label lblCopyright;
        private LinkButton lblMail;
        private Button btnClose;
        private LinkButton lblProjSite;
        private LinkButton lblForum;
        private LinkButton lblChannel;

#pragma warning restore CS0169, CS0649, IDE0044, IDE0051
        #endregion

        public AboutDlg()
        {
            XamlReader.Load(this);

            fController = new AboutDlgController(this);
            fController.InitView(null);
            fController.SetLocale();
            fController.UpdateView();
        }

        public override void ApplyTheme()
        {
            base.ApplyTheme();
            fController.ApplyTheme();

            // the accent headings: the theme defines AccentText, otherwise
            // the labels keep their current colors (old themes are untouched)
            Color accent = EtoThemeManager.GetThemeColor(ThemeElement.AccentText, Colors.Transparent);
            if (accent.A > 0) {
                lblVersion.TextColor = accent;
                lblCopyright.TextColor = accent;
            }
        }

        private void LabelMail_Click(object sender, EventArgs e)
        {
            if (sender is LinkButton lbl)
                GKUtils.LoadExtFile(lbl.Text);
        }

        public override bool SkipTheme(IDisposable component)
        {
            if (component == lblVersion || component == lblCopyright ||
                component == lblMail || component == lblProjSite || component == lblForum || component == lblChannel) {
                return true;
            }
            return false;
        }
    }
}
