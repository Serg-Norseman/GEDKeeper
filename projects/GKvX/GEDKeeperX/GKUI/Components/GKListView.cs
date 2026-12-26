/*
 *  GEDKeeper, the personal genealogical database editor.
 *  Copyright (C) 2009-2026 by Sergey V. Zhdanovskih.
 *
 *  Licensed under the GNU General Public License (GPL) v3.
 *  See LICENSE file in the project root for full license information.
 */

using System;
using System.Collections.Generic;
using System.Reflection;
using GKCore;
using GKCore.Design;
using GKCore.Design.Controls;
using GKCore.Lists;
using Maui.DataGrid;
using Microsoft.Maui.Controls;
using Microsoft.Maui.Graphics;

namespace GKUI.Components
{
    internal class RowBgProvider : IColorProvider
    {
        private readonly GKListView fListView;

        public RowBgProvider(GKListView listView)
        {
            fListView = listView;
        }

        public Color GetColor(int rowIndex, object item)
        {
            return fListView.GetRowColor(rowIndex, item);
        }
    }


    /// <summary>
    ///
    /// </summary>
    public sealed partial class GKListView : DataGrid, IListView
    {
        // Maui.DataGrid 4.0.6 internals: the sortable data type is resolved by
        // reflection from PropertyName; the "Values[N]" binding paths used here
        // are not resolvable for it, so its native sorting silently discards
        // header taps. These fields allow enabling the native tap handling and
        // clearing the stale sorted column on rebuilds (see below).
        private static readonly FieldInfo fIsSortableField;
        private static readonly FieldInfo fSortedColumnField;

        static GKListView()
        {
            fIsSortableField = typeof(DataGridColumn).GetField("_isSortable", BindingFlags.NonPublic | BindingFlags.Instance);
            fSortedColumnField = typeof(DataGrid).GetField("_sortedColumn", BindingFlags.NonPublic | BindingFlags.Instance);

            if (fIsSortableField == null || fSortedColumnField == null) {
                Logger.WriteError("GKListView: Maui.DataGrid internals changed, column sorting is not available");
            }
        }

        private bool fCheckBoxes;
        private IListSource fListMan;
        private DataGridColumn fSpacerColumn;
        private bool fSyncingSortedIndex;


        public event EventHandler MouseDoubleClick;

        public bool AllowMultipleSelection
        {
            get { return base.SelectionMode == SelectionMode.Multiple; }
            set { base.SelectionMode = (value) ? SelectionMode.Multiple : SelectionMode.Single; }
        }

        public bool Enabled
        {
            get { return base.IsEnabled; }
            set { base.IsEnabled = value; }
        }

        public bool Visible
        {
            get { return base.IsVisible; }
            set { base.IsVisible = value; }
        }

        public IListSource ListMan
        {
            get {
                return fListMan;
            }
            set {
                if (fListMan != value) {
                    fListMan = value;

                    if (fListMan != null) {
                        ItemsSource = fListMan.ContentList;
                    } else {
                        ItemsSource = null;
                    }
                }
            }
        }

        public int SelectedIndex
        {
            get {
                return (fListMan == null) ? -1 : fListMan.ContentList.IndexOf(SelectedItem as ContentItem);
            }
            set {
                SelectItem(value);
            }
        }

        public int SortColumn
        {
            get { return (fListMan != null) ? fListMan.SortColumn : 0; }
            set { if (fListMan != null) fListMan.SortColumn = value; }
        }

        public GKSortOrder SortOrder
        {
            get { return (fListMan != null) ? fListMan.SortOrder : GKSortOrder.None; }
            set { if (fListMan != null) fListMan.SortOrder = value; }
        }


        public GKListView()
        {
            //InitializeComponent();
            SortingEnabled = true;
            RowsBackgroundColorPalette = new RowBgProvider(this);
            RowHeight = 26;

            // Maui.DataGrid uses BorderColor as the fill of the whole grid (the
            // "grid lines" are the BorderColor ring of each cell), so any space
            // not covered by the fixed-width columns shows it. Keep the light
            // grid color for the lines and cover the free space right of the
            // columns with the star-width spacer column (see AddSpacerColumn).
            BorderColor = Colors.LightGray;
            BackgroundColor = Colors.Transparent;

            fCheckBoxes = false;
            fListMan = null;
            fSpacerColumn = null;
            fSyncingSortedIndex = false;

            // The native sorting of Maui.DataGrid sorts its internal display
            // copy only; the list model must remain the single sorting source
            // (filters, exports and indices rely on its order). Header taps are
            // watched here and redirected to the list model.
            PropertyChanged += SortedColumnIndexChanged;
        }

        private void SortedColumnIndexChanged(object sender, System.ComponentModel.PropertyChangedEventArgs e)
        {
            if (e.PropertyName != nameof(SortedColumnIndex) || fListMan == null || fSyncingSortedIndex) {
                return;
            }

            var sortData = SortedColumnIndex;
            if (sortData == null) return;

            ApplySortToModel(sortData);
        }

        private void ApplySortToModel(SortData sortData)
        {
            int col = sortData.Index;
            int dataColumns = Columns.Count - ((fSpacerColumn != null) ? 1 : 0);
            // the spacer column is not a data column and cannot be a sort target
            if (col < 0 || col >= dataColumns) return;

            try {
                object rec = GetSelectedData();

                fListMan.SortColumn = col;
                fListMan.SortOrder = (sortData.Order == SortingOrder.Descendant)
                    ? GKSortOrder.Descending : GKSortOrder.Ascending;
                fListMan.SortContents(true);

                if (rec != null) SelectItem(rec);
            } catch (Exception ex) {
                Logger.WriteError("GKListView.ApplySortToModel()", ex);
            }
        }

        private void SyncSortedIndexFromModel()
        {
            // the DataGrid validator discards sort data while its internal
            // items collection is empty; skip until the list has content
            if (fListMan == null || Columns.Count == 0 || fListMan.ContentList.Count == 0) return;

            int dataColumns = Columns.Count - ((fSpacerColumn != null) ? 1 : 0);

            int col = fListMan.SortColumn;
            if (col < 0 || col >= dataColumns) col = 0;

            var order = (fListMan.SortOrder == GKSortOrder.Descending)
                ? SortingOrder.Descendant : SortingOrder.Ascendant;

            fSyncingSortedIndex = true;
            try {
                // no-op when the value is equal; fires the redirect otherwise
                SortedColumnIndex = new SortData(col, order);
            } finally {
                fSyncingSortedIndex = false;
            }
        }

        public void Activate()
        {
            Focus();
        }

        public void SetSortColumn(int sortColumn, bool checkOrder = true)
        {
            if (fListMan == null) return;

            object rec = GetSelectedData();

            fListMan.SetSortColumn(sortColumn, checkOrder);

            if (rec != null) SelectItem(rec);
            SyncSortedIndexFromModel();
        }

        public void SortModelColumn(int columnId)
        {
            if (fListMan == null) return;

            int sortColumn = fListMan.GetColumnIndex(columnId);
            if (sortColumn != -1) {
                SetSortColumn(sortColumn, false);
            }
        }

        private int fRowFormatting = -1;
        private Color fRowBackColor = Colors.White;

        internal Color GetRowColor(int rowIndex, object eItem)
        {
            if (!AppHost.Instance.HasFeatureSupport(Feature.GridCellFormat)) {
                return Colors.White;
            }

            if (fListMan != null) {
                var item = eItem as ContentItem;
                if (item != null && fRowFormatting != rowIndex) {
                    var backColor = fListMan.GetBackgroundColor(rowIndex, item.Record);
                    fRowBackColor = (backColor != null) ? ((ColorHandler)backColor).Handle : Colors.White;
                    fRowFormatting = rowIndex;
                }
                return fRowBackColor;
            }

            return Colors.White;
        }

        public void UpdateContents(bool columnsChanged = false)
        {
            if (fListMan == null) return;

            try {
                object tempRec = GetSelectedData();
                fListMan.ContentList.BeginUpdate();
                try {
                    if (columnsChanged || Columns.Count == 0 || fListMan.ColumnsMap.Count == 0) {
                        fListMan.UpdateColumns(this);
                    }

                    fListMan.UpdateContents();
                    fListMan.SortContents(false);

                    ResizeColumns();
                } finally {
                    fListMan.ContentList.EndUpdate();
                    SyncSortedIndexFromModel();
                    if (tempRec != null) SelectItem(tempRec);
                }
            } catch (Exception ex) {
                Logger.WriteError("GKListView.UpdateContents()", ex);
            }
        }

        public void DeleteRecord(object data)
        {
        }

        public void Clear()
        {
            ClearColumns();
        }

        public void ClearColumns()
        {
            // Maui.DataGrid caches the sorted column object; keeping it during
            // a column rebuild makes its SortedColumnIndex regeneration set a
            // rejected null and throw while the grid is loaded
            if (fSortedColumnField != null) {
                fSortedColumnField.SetValue(this, null);
            }

            Columns.Clear();
            fSpacerColumn = null;
        }

        public void AddColumn(string caption, int width, bool autoSize = false)
        {
            AddColumn(caption, width, autoSize, GKHorizontalAlignment.Left);
        }

        public void AddCheckedColumn(string caption, int width, bool autoSize = false)
        {
            fCheckBoxes = true;
            AddColumn(caption, width, autoSize, GKHorizontalAlignment.Center);
        }

        public void AddColumn(string caption, int width, bool autoSize, GKHorizontalAlignment textAlign)
        {
            int index = Columns.Count - ((fSpacerColumn != null) ? 1 : 0);
            var binding = string.Format("Values[{0}]", index);

            LayoutOptions hca = LayoutOptions.Start;
            switch (textAlign) {
                case GKHorizontalAlignment.Left:
                    hca = LayoutOptions.Start;
                    break;
                case GKHorizontalAlignment.Right:
                    hca = LayoutOptions.End;
                    break;
                case GKHorizontalAlignment.Center:
                    hca = LayoutOptions.Center;
                    break;
            }

            var column = new DataGridColumn() {
                Title = caption,
                Width = width,
                PropertyName = binding,
                LineBreakMode = Microsoft.Maui.LineBreakMode.TailTruncation,
                HorizontalContentAlignment = hca
            };

            // Maui.DataGrid decides "sortable" by reflecting the PropertyName
            // against the item type; the "Values[N]" binding path is not
            // resolvable that way and header taps get discarded. Enable
            // sorting per column; the real sorting is redirected to the list
            // model in SortedColumnIndexChanged.
            if (fIsSortableField != null) {
                fIsSortableField.SetValue(column, true);
            }

            if (fSpacerColumn == null) {
                Columns.Add(column);
                AddSpacerColumn();
            } else {
                Columns.Insert(Columns.Count - 1, column);
            }
        }

        private void AddSpacerColumn()
        {
            // Empty column without data binding at the very end with star width:
            // it takes all the space not occupied by the data columns and shows
            // the regular cell background there instead of the BorderColor fill
            // of the row (which is the only thing Maui.DataGrid draws there).
            fSpacerColumn = new DataGridColumn() {
                Width = Microsoft.Maui.GridLength.Star,
                SortingEnabled = false,
                FilteringEnabled = false
            };
            Columns.Add(fSpacerColumn);
        }

        public void SetColumnCaption(int index, string caption)
        {
            Columns[index].Title = caption;
        }

        public void ResizeColumn(int columnIndex)
        {
            // not supported
        }

        public void ResizeColumns()
        {
            // not supported
        }

        public IList<object> GetSelectedItems()
        {
            try {
                var result = new List<object>();

                if (fListMan != null) {
                    foreach (var item in base.SelectedItems) {
                        if (item is ContentItem contentItem)
                            result.Add(contentItem.Record);
                    }
                }

                return result;
            } catch (Exception ex) {
                Logger.WriteError("GKListView.GetSelectedItems()", ex);
                return null;
            }
        }

        public object GetSelectedData()
        {
            try {
                return (fListMan != null && SelectedItem is ContentItem item) ? item.Record : null;
            } catch (Exception ex) {
                Logger.WriteError("GKListView.GetSelectedData()", ex);
                return null;
            }
        }

        public void SelectItem(int index)
        {
            if (fListMan == null) return;

            if (index >= 0 && index < fListMan.ContentList.Count) {
                var item = fListMan.ContentList[index];
                SelectedItem = item;
                ScrollTo(item, ScrollToPosition.MakeVisible, false);
            }
        }

        public void SelectItem(object rowData)
        {
            if (fListMan == null || rowData == null) return;

            try {
                // "virtual" mode
                int idx = fListMan.IndexOfItem(rowData);
                SelectItem(idx);
            } catch (Exception ex) {
                Logger.WriteError("GKListView.SelectItem()", ex);
            }
        }
    }
}
