/*
 *  GEDKeeper, the personal genealogical database editor.
 *  Copyright (C) 2009-2026 by Sergey V. Zhdanovskih.
 *
 *  Licensed under the GNU General Public License (GPL) v3.
 *  See LICENSE file in the project root for full license information.
 */

using System;
using System.Threading.Tasks;
using BSLib;
using GKCore.Controllers;
using GKCore.Design;
using GKCore.Locales;
using GKCore.Names;
using GKCore.Operations;
using GKCore.Options;

namespace GKCore.Lists
{
    /// <summary>
    /// List model for the editor of the auto-collected names table (options dialog).
    /// </summary>
    public sealed class NamesTableListModel : SheetModel<NameEntry>
    {
        private string fSearchText;

        public string SearchText
        {
            get { return fSearchText; }
            set { fSearchText = value; }
        }

        public NamesTableListModel(IView owner, IBaseWindow baseWin, ChangeTracker undoman) : base(owner, baseWin, undoman, CreateListColumns())
        {
            fSearchText = "";
            AllowedActions = EnumSet<RecordAction>.Create(RecordAction.raAdd, RecordAction.raEdit, RecordAction.raDelete);
        }

        public static ListColumns CreateListColumns()
        {
            var result = new ListColumns(GKListType.stNamesTable);
            result.AddColumn(LSID.GivenName, 140, false);
            result.AddColumn(LSID.Sex, 90, false);
            result.AddColumn(LSID.PatronymicDaughter, 200, false);
            result.AddColumn(LSID.PatronymicSon, 200, false);
            return result;
        }

        private static bool CheckSearch(NameEntry entry, string searchText)
        {
            bool result = string.IsNullOrEmpty(searchText)
                || entry.Name.IndexOf(searchText, StringComparison.OrdinalIgnoreCase) >= 0
                || entry.F_Patronymic.IndexOf(searchText, StringComparison.OrdinalIgnoreCase) >= 0
                || entry.M_Patronymic.IndexOf(searchText, StringComparison.OrdinalIgnoreCase) >= 0;

            return result;
        }

        protected override object GetColumnValueEx(int colType, int colSubtype, bool isVisible)
        {
            object result = null;
            switch (colType) {
                case 0:
                    result = fFetchedRec.Name;
                    break;
                case 1:
                    result = GKUtils.SexStr(fFetchedRec.Sex);
                    break;
                case 2:
                    result = fFetchedRec.F_Patronymic;
                    break;
                case 3:
                    result = fFetchedRec.M_Patronymic;
                    break;
            }
            return result;
        }

        public override void UpdateContents()
        {
            var dataOwner = fDataOwner as NamesTable;
            if (dataOwner == null) return;

            try {
                var entries = dataOwner.GetEntries();
                int contentSize = entries.Count;

                InitContent(contentSize);

                for (int i = 0; i < contentSize; i++) {
                    if (CheckSearch(entries[i], fSearchText)) {
                        AddFilteredContent(entries[i]);
                    }
                }

                DoneContent();
            } catch (Exception ex) {
                Logger.WriteError("NamesTableListModel.UpdateContents()", ex);
            }
        }

        private static bool ValidateAndAdd(NamesTable dataOwner, NameEntry nameEntry)
        {
            if (string.IsNullOrEmpty(nameEntry.Name)) {
                AppHost.StdDialogs.ShowError(LangMan.LS(LSID.EmptyNameWarning));
                return false;
            }

            if (dataOwner.FindName(nameEntry.Name) != null) {
                AppHost.StdDialogs.ShowError(LangMan.LS(LSID.DuplicateNameWarning));
                return false;
            }

            dataOwner.Add(nameEntry);
            return true;
        }

        private static bool ValidateAndRename(NamesTable dataOwner, NameEntry nameEntry, string oldName)
        {
            string newName = nameEntry.Name;
            if (newName == oldName) return true;

            if (string.IsNullOrEmpty(newName) || !dataOwner.Rename(oldName, newName)) {
                nameEntry.Name = oldName;
                AppHost.StdDialogs.ShowError(string.IsNullOrEmpty(newName)
                    ? LangMan.LS(LSID.EmptyNameWarning)
                    : LangMan.LS(LSID.DuplicateNameWarning));
                return false;
            }

            return true;
        }

        public override async Task Modify(object sender, ModifyEventArgs eArgs)
        {
            var dataOwner = fDataOwner as NamesTable;
            if (dataOwner == null) return;

            var nameEntry = eArgs.ItemData as NameEntry;
            bool result = false;

            switch (eArgs.Action) {
                case RecordAction.raAdd:
                case RecordAction.raEdit: {
                        if (nameEntry == null && eArgs.Action == RecordAction.raEdit) break;

                        var entry = (nameEntry == null) ? new NameEntry() : nameEntry;
                        string oldName = entry.Name;

                        if (await BaseController.ModifyNameEntry(fOwner, entry)) {
                            result = (eArgs.Action == RecordAction.raAdd)
                                ? ValidateAndAdd(dataOwner, entry)
                                : ValidateAndRename(dataOwner, entry, oldName);

                            if (result && eArgs.Action == RecordAction.raAdd) {
                                nameEntry = entry;
                            }
                        }
                    }
                    break;

                case RecordAction.raDelete:
                    if (nameEntry != null && await AppHost.StdDialogs.ShowQuestion(LangMan.LS(LSID.DeleteNameQuery))) {
                        result = dataOwner.Remove(nameEntry.Name);
                    }
                    break;
            }

            if (result) {
                if (eArgs.Action == RecordAction.raAdd) {
                    eArgs.ItemData = nameEntry;
                }
                eArgs.IsChanged = true;
            }
        }
    }
}
