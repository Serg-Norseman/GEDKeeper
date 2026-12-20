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
    /// Page controller of the options dialog (pageNamesTable; the Other section).
    /// Editor of the auto-collected names table. The page exists in all the variants (GKv3/GKv2/GKvX).
    /// </summary>
    public sealed class NamesTablePageController : OptionsPageController
    {
        #region Design components
#pragma warning disable CS0649, IDE0044, CS0169
        private ISheetList _slNames;
        private ITextBox _txtSearch;
        private ILabel _lblSearch;
#pragma warning restore CS0649, IDE0044, CS0169
        #endregion

        public NamesTablePageController(IControlHost view, GlobalOptions options) : base(view, options)
        {
        }

        public override bool AllowReset
        {
            get { return false; }
        }

        protected override void OnInitialize()
        {
            // the sheet-list model requires IView; in the bridge mode the page view is the dialog form
            _slNames.ListModel = new NamesTableListModel(fView as IView, null, null);
        }

        public override void SetLocale()
        {
            GetControl<ITabPage>("pageNamesTable").Text = LangMan.LS(LSID.CollectedNames);
            _lblSearch.Text = LangMan.LS(LSID.Search);
        }

        public override void UpdateView()
        {
            // the names table is a singleton, but the model must be bound to it
            _slNames.ListModel.DataOwner = AppHost.NamesTable;
        }

        public override void AcceptChanges()
        {
            // edits are committed through the sheet-list model;
            // persistence of the names file is in AppHost (DoneSettings, ShowOptions)
        }

        public void SearchChanged()
        {
            var listModel = _slNames.ListModel as NamesTableListModel;
            if (listModel != null) {
                listModel.SearchText = _txtSearch.Text;
                _slNames.UpdateSheet();
            }
        }
    }
}
