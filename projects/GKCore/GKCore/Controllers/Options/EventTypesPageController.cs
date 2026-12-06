/*
 *  GEDKeeper, the personal genealogical database editor.
 *  Copyright (C) 2009-2026 by Sergey V. Zhdanovskih.
 *
 *  Licensed under the GNU General Public License (GPL) v3.
 *  See LICENSE file in the project root for full license information.
 */

using GKCore.Design;
using GKCore.Design.Controls;
using GKCore.Locales;
using GKCore.Lists;
using GKCore.Options;

namespace GKCore.Controllers
{
    /// <summary>
    /// Page controller of the options dialog (pageEventTypes).
    /// The list `EventTypesList` is a domain member of `IOptionsDlg`, managed
    /// through the sheet-list model.
    /// </summary>
    public sealed class EventTypesPageController : OptionsPageController
    {
        public override bool AllowReset
        {
            get { return false; }
        }

        public EventTypesPageController(IControlHost view, GlobalOptions options) : base(view, options)
        {
        }

        protected override void OnInitialize()
        {
            // the sheet-list model requires IView; in the bridge mode the page view is the dialog form
            GetControl<ISheetList>("slEventTypes").ListModel = new EventDefsListModel(fView as IView, null, null);
        }

        public override void SetLocale()
        {
            GetControl<ITabPage>("pageEventTypes").Text = LangMan.LS(LSID.EventTypes);
        }

        public override void UpdateView()
        {
            // the catalog may be re-created after a language change,
            // so the list must be re-bound to the current instance
            GetControl<ISheetList>("slEventTypes").ListModel.DataOwner = AppHost.EventDefinitions;
        }

        public override void AcceptChanges()
        {
            // edits are committed through the sheet-list model
        }
    }
}
