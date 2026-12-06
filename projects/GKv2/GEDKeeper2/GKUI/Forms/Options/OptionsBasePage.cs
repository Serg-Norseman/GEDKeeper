/*
 *  GEDKeeper, the personal genealogical database editor.
 *  Copyright (C) 2009-2026 by Sergey V. Zhdanovskih.
 *
 *  Licensed under the GNU General Public License (GPL) v3.
 *  See LICENSE file in the project root for full license information.
 */

using System.Reflection;
using System.Windows.Forms;
using GKCore.Controllers;
using GKCore.Design;

namespace GKUI.Forms.Options
{
    /// <summary>
    /// Base class of the self-contained page components of the options dialog.
    /// The named look-up includes the page itself (its caption controller),
    /// declared fields and the child controls.
    /// </summary>
    public abstract class OptionsBasePage : TabPage, IOptionsPage
    {
        private OptionsPageController fPageController;

        protected T GetPageController<T>() where T : OptionsPageController
        {
            return fPageController as T;
        }

        public object GetControl(string controlName)
        {
            object result;
            if (controlName == this.Name) {
                result = this;
            } else {
                var field = this.GetType().GetField(controlName, BindingFlags.NonPublic | BindingFlags.Instance);
                result = (field == null) ? null : field.GetValue(this);
                if (result == null) {
                    Control[] controls = this.Controls.Find(controlName, true);
                    result = (controls != null && controls.Length > 0) ? controls[0] : null;
                }
            }
            return result;
        }

        OptionsPageController IOptionsPage.Controller
        {
            set { fPageController = value; }
        }
    }
}
