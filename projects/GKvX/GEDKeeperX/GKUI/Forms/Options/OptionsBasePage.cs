/*
 *  GEDKeeper, the personal genealogical database editor.
 *  Copyright (C) 2009-2026 by Sergey V. Zhdanovskih.
 *
 *  Licensed under the GNU General Public License (GPL) v3.
 *  See LICENSE file in the project root for full license information.
 */

using GKCore.Controllers;
using GKCore.Design;
using GKUI.Components;

namespace GKUI.Forms.Options
{
    /// <summary>
    /// Base class of the self-contained page components of the options dialog.
    /// The named look-up includes the page itself (its caption controller)
    /// and the named child controls.
    /// </summary>
    public abstract class OptionsBasePage : TabPage, IOptionsPage
    {
        /// <summary>
        /// The name of the page for the self-look-up of the caption controller
        /// (`x:Name` is only registered in the namescope of the owner form).
        /// </summary>
        public string PageName { get; set; }

        private OptionsPageController fPageController;

        protected T GetPageController<T>() where T : OptionsPageController
        {
            return fPageController as T;
        }

        public object GetControl(string controlName)
        {
            if (controlName == PageName) {
                return this;
            }
            return FindByName(controlName);
        }

        public string Text
        {
            get { return HeaderText; }
            set { HeaderText = value; }
        }

        OptionsPageController IOptionsPage.Controller
        {
            set { fPageController = value; }
        }
    }
}
