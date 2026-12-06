/*
 *  GEDKeeper, the personal genealogical database editor.
 *  Copyright (C) 2009-2026 by Sergey V. Zhdanovskih.
 *
 *  Licensed under the GNU General Public License (GPL) v3.
 *  See LICENSE file in the project root for full license information.
 */

using GDModel;
using GKCore.Design;
using GKCore.Design.Controls;
using GKCore.Lists;
using GKCore.Locales;
using GKCore.Options;
using GKUI.Themes;

namespace GKCore.Controllers
{
    /// <summary>
    /// Page controller of the options dialog (pageViewPersons, columns editor).
    /// </summary>
    public sealed class ColumnsPageController : OptionsPageController
    {
        #region Design components
#pragma warning disable CS0649, IDE0044

        private IListView _lstPersonColumns;
        private IButton _btnColumnUp;
        private IButton _btnColumnDown;

#pragma warning restore CS0649, IDE0044
        #endregion

        private readonly ListColumns fTempColumns;

        public ColumnsPageController(IControlHost view, GlobalOptions options) : base(view, options)
        {
            fTempColumns = IndividualListModel.CreateListColumns();
        }

        protected override void OnInitialize()
        {
            var columnsModel = new ColumnsListModel();
            _lstPersonColumns.ListMan = columnsModel;
            columnsModel.DataSource = fTempColumns.OrderedColumns;
        }

        public override void SetLocale()
        {
            GetControl<ITabPage>("pageViewPersons").Text = LangMan.LS(LSID.ListPersons);
        }

        public void UpdateColumnsList()
        {
            _lstPersonColumns.SortColumn = 1;
            _lstPersonColumns.SortOrder = GKSortOrder.Ascending;
            _lstPersonColumns.UpdateContents();
        }

        public void MoveColumnUp()
        {
            if (fTempColumns.MoveColumn(_lstPersonColumns.SelectedIndex, true)) {
                UpdateColumnsList();
            }
        }

        public void MoveColumnDown()
        {
            if (fTempColumns.MoveColumn(_lstPersonColumns.SelectedIndex, false)) {
                UpdateColumnsList();
            }
        }

        public override void UpdateView()
        {
            fOptions.ListOptions[GDMRecordType.rtIndividual].Columns.CopyTo(fTempColumns);
            UpdateColumnsList();
        }

        public override void AcceptChanges()
        {
            fTempColumns.CopyTo(fOptions.ListOptions[GDMRecordType.rtIndividual].Columns);
        }

        public override void ResetDefaults()
        {
            fTempColumns.ResetDefaults();
            UpdateView();
        }

        public override void ApplyTheme()
        {
            if (!AppHost.Instance.HasFeatureSupport(Feature.Themes)) return;

            _btnColumnUp.Glyph = AppHost.ThemeManager.GetThemeImage(ThemeElement.Glyph_MoveUp, true);
            _btnColumnDown.Glyph = AppHost.ThemeManager.GetThemeImage(ThemeElement.Glyph_MoveDown, true);
        }
    }
}
