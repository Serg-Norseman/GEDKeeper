/*
 *  GEDKeeper, the personal genealogical database editor.
 *  Copyright (C) 2009-2026 by Sergey V. Zhdanovskih.
 *
 *  Licensed under the GNU General Public License (GPL) v3.
 *  See LICENSE file in the project root for full license information.
 */

using System;
using System.Collections.Generic;
using System.IO;
using System.Linq;
using System.Text.RegularExpressions;
using System.Threading.Tasks;
using BSLib;
using GDModel;
using GKCore.Charts;
using GKCore.Design;
using GKCore.Design.Controls;
using GKCore.Design.Graphics;
using GKCore.Design.Views;
using GKCore.Export;
using GKCore.Filters;
using GKCore.Lists;
using GKCore.Locales;
using GKCore.Media;
using GKCore.Options;
using GKCore.Plugins;
using GKCore.Search;
using GKCore.Utilities;
using GKUI.Themes;

namespace GKCore.Controllers
{
    public sealed class TabParts
    {
        public readonly GDMRecordType RecType;
        public readonly IListView ListView;
        public readonly string SplitterName;
        public readonly IHyperView Summary;

        public TabParts(GDMRecordType recType, IListView listView, string splitterName, IHyperView summary)
        {
            RecType = recType;
            ListView = listView;
            SplitterName = splitterName;
            Summary = summary;
        }
    }

    /// <summary>
    ///
    /// </summary>
    public sealed class BaseWinController : FormController<IBaseWindowView>
    {
        // Note (special case): fields of toolbar/menu controls (mi*/tb*) are not created -
        // this set of controls is absent in the GKvX form (BindControls would break it),
        // they are accessed by string names. Dynamic names ("tab{N}", splitters) are also string-based.
        #region Design components
#pragma warning disable CS0649, IDE0044

        private ITabControl _tabsRecords;

#pragma warning restore CS0649, IDE0044
        #endregion

        private readonly List<GDMRecord> fChangedRecords;
        private readonly BaseContext fContext;
        private readonly bool fOwnsContext;
        private GDMRecord fDelayedTransitionRecord;
        private bool fHasToolbar;
        private readonly NavigationStack<GDMRecord> fNavman;
        private readonly TabParts[] fTabParts;

        public BaseContext Context
        {
            get { return fContext; }
        }

        public bool HasToolbar
        {
            get { return fHasToolbar; }
            set { fHasToolbar = value; }
        }

        public NavigationStack<GDMRecord> Navman
        {
            get { return fNavman; }
        }


        public BaseWinController(IBaseWindowView view, bool hasToolbar, BaseContext externalContext = null) : base(view)
        {
            fContext = externalContext ?? new BaseContext(view);
            fOwnsContext = (externalContext == null);
            fChangedRecords = new List<GDMRecord>();
            fNavman = new NavigationStack<GDMRecord>();
            fTabParts = new TabParts[(int)GDMRecordType.rtLast + 1];
            fHasToolbar = hasToolbar;
        }

        protected override void Dispose(bool disposing)
        {
            if (disposing) {
                //fNavman.Dispose();

                if (fOwnsContext) {
                    fContext.Dispose();
                }
            }
            base.Dispose(disposing);
        }

        #region Context

        public void Clear()
        {
            fNavman.Clear();
            fChangedRecords.Clear();

            fContext.Clear();
            fContext.SetFileName(string.Empty);
            fContext.Modified = false;
        }

        // FIXME: Identify and test the need for this method
        public void CreateNewFile()
        {
            Clear();
            fContext.SetFileName(LangMan.LS(LSID.Unknown));
            fContext.Tree.Header.Language = GlobalOptions.Instance.GetCurrentItfLang();

            RefreshLists(false);
            ClearSummaries();
        }

        public async Task NewFile()
        {
            if (!AppHost.Instance.HasFeatureSupport(Feature.Mobile)) {
                await AppHost.Instance.CreateBase("");
            } else {
                CreateNewFile();
            }
        }

        public async Task LoadFile(string fileName, bool readOnly = false, string restoreFile = null)
        {
            Clear();

            string loadFileName = !string.IsNullOrEmpty(restoreFile) ? restoreFile : fileName;
            if (await fContext.FileLoad(loadFileName, true, readOnly)) {
                if (!string.IsNullOrEmpty(restoreFile)) {
                    // the recovery snapshot is loaded, but the working file of
                    // the context remains the base file itself
                    fContext.SetFileName(fileName);
                    fContext.SetRestorePending(true);
                }

                if (!readOnly) {
                    fContext.AcquireBaseFileLock();
                }

                fContext.Modified = false;
                ChangeFileName();
                RefreshLists(false);
                fView.Activate();
            }
        }

        /// <summary>
        /// Common file selection dialog for loading a base; available even without
        /// a work window (used by the controller and the mobile launch page).
        /// </summary>
        public static async Task<string> SelectFileToLoad()
        {
            string homePath = AppHost.Instance.GetUserFilesPath("");
            string filters = string.Join("|", new string[] {
                LangMan.LS(LSID.GEDCOMFilter),
                LangMan.LS(LSID.GedMLFilter),
                LangMan.LS(LSID.FamilyShowFilter),
                LangMan.LS(LSID.GEDZIPFilter)
            });

            return await AppHost.StdDialogs.GetOpenFile("", homePath, filters, 1, GKData.GEDCOM_EXT);
        }

        public async Task LoadFileEx()
        {
            string fileName = await SelectFileToLoad();
            if (!string.IsNullOrEmpty(fileName)) {
                await AppHost.Instance.LoadBase(fView, fileName);
            }
        }

        public async Task ReloadFile()
        {
            if (fContext.IsUnknown()) return;

            if (!fView.CheckModified()) return;

            await LoadFile(fContext.FileName, fContext.ReadOnly);
        }

        public async Task SaveFile(string fileName)
        {
            if (await fContext.FileSave(fileName)) {
                fContext.Modified = false;
                ChangeFileName();
                AppHost.Instance.BaseSaved(fView, fileName);
            }
        }

        public async Task SaveFileEx(bool saveAs)
        {
            string oldFileName = fContext.FileName;
            bool isUnknown = fContext.IsUnknown();

            if (!isUnknown && !saveAs) {
                await SaveFile(oldFileName);
            } else {
                string homePath = AppHost.Instance.GetUserFilesPath(Path.GetDirectoryName(oldFileName));
                string filters = string.Join("|", new string[] {
                    LangMan.LS(LSID.GEDCOMFilter),
                    LangMan.LS(LSID.GEDZIPFilter)
                });

                // bug fix for save dialog filters
                filters = filters.Replace(",*.zip", "");

                string proposedFileName = Path.GetFileName(oldFileName);
                string newFileName = await AppHost.StdDialogs.GetSaveFile("", homePath, filters, 1, GKData.GEDCOM_EXT, proposedFileName, GlobalOptions.Instance.FilesOverwriteWarn);
                if (!string.IsNullOrEmpty(newFileName)) {
                    await SaveFile(newFileName);
                    if (!isUnknown && !string.Equals(oldFileName, newFileName)) {
                        AppHost.Instance.BaseRenamed(fView, oldFileName, newFileName);
                    }
                }
            }
        }

        public void CheckAutosave()
        {
            // file is modified, isn't updated now, and isn't now created (exists)
            if (!fContext.ReadOnly && fContext.Modified && !fContext.IsUpdated() && !fContext.IsUnknown()) {
                // TODO: if file is new and not exists - don't save it, but hint to user
                SaveFile(fContext.FileName).SafeFireAndForget();
            }
        }

        public async void ExportToStrictGEDCOM()
        {
            string oldFileName = fContext.FileName;
            string homePath = AppHost.Instance.GetUserFilesPath(Path.GetDirectoryName(oldFileName));
            string proposedFileName = Path.GetFileName(oldFileName);
            string newFileName = await AppHost.StdDialogs.GetSaveFile("", homePath, LangMan.LS(LSID.StrictGEDCOMFilter), 1, GKData.GEDCOM_EXT, proposedFileName, GlobalOptions.Instance.FilesOverwriteWarn);
            if (!string.IsNullOrEmpty(newFileName)) {
                await fContext.FileSave(newFileName, true);
            }
        }

        private void ApplyFilter(GDMRecordType rt, IRecordsListModel listMan)
        {
            AppHost.Instance.NotifyFilter(fView, rt, listMan, listMan.Filter);
            ApplyFilter(rt);
        }

        public void ApplyFilter(GDMRecordType recType = GDMRecordType.rtNone)
        {
            if (fContext.Tree.RecordsCount > 0) {
                if (recType == GDMRecordType.rtNone) {
                    RefreshLists(false);
                } else {
                    RefreshRecordsView(recType);
                }
            }
        }

        public void SetExternalFilter(ExternalFilterHandler filterHandler,
                                      GDMRecordType recType = GDMRecordType.rtNone)
        {
            for (var rt = GDMRecordType.rtIndividual; rt <= GDMRecordType.rtLocation; rt++) {
                if (recType != GDMRecordType.rtNone && recType != rt) continue;

                IListView listview = fTabParts[(int)rt].ListView;
                if (listview != null) {
                    listview.ListMan.ExternalFilter = filterHandler;
                }
            }
        }

        public void NotifyRecord(GDMRecord record, RecordAction action)
        {
            if (record == null) return;

            switch (action) {
                case RecordAction.raAdd:
                case RecordAction.raEdit:
                    CheckChangedRecord(record, true);
                    break;

                case RecordAction.raDelete: {
                        CheckChangedRecord(record, false);

                        IListView rView = GetRecordsViewByType(record.RecordType);
                        if (rView != null) {
                            rView.DeleteRecord(record);

                            IHyperView hView = GetHyperViewByType(record.RecordType);
                            if ((hView != null) && (rView.ListMan.FilteredCount == 0)) {
                                hView.Lines.Clear();
                            }
                        }
                    }
                    break;

                case RecordAction.raJump:
                    break;

                case RecordAction.raMoveUp:
                case RecordAction.raMoveDown:
                    break;
            }

            BaseController.NotifyRecord(fView, record, action);
        }

        public void MoveMediaFiles(IList<object> items, MediaStoreType storeType)
        {
            try {
                fContext.BeginUpdate();

                for (int i = 0; i < items.Count; i++) {
                    var mmRec = items[i] as GDMMultimediaRecord;
                    if (mmRec == null) continue;

                    bool res = fContext.MoveMediaFile(mmRec, storeType);
                    if (res) NotifyRecord(mmRec, RecordAction.raEdit);
                }
            } finally {
                fContext.EndUpdate();

                RefreshRecordsView(GDMRecordType.rtMultimedia);
            }
        }

        public void DuplicateRecord()
        {
            try {
                GDMRecord original = GetSelectedRecordEx();
                GDMRecord target = BaseController.DuplicateRecord(fContext, original);
                if (target != null) {
                    NotifyRecord(target, RecordAction.raAdd);
                    RefreshLists(false);
                    SelectRecordByXRef(target.XRef);
                }
            } catch (Exception ex) {
                Logger.WriteError("BaseWinController.DuplicateRecord()", ex);
            }
        }

        public async void AddRecord()
        {
            try {
                GDMRecordType rt = GetSelectedRecordType();

                GDMRecord record = await BaseController.AddRecord(fView, fView, rt, null);

                // Unconditionally: see EditRecord (deferred transition record).
                UpdateChangedRecords(record);
            } catch (Exception ex) {
                Logger.WriteError("BaseWinController.AddRecord()", ex);
            }
        }

        public async void EditRecord()
        {
            try {
                GDMRecord record = GetSelectedRecordEx();
                if (record != null) {
                    await BaseController.EditRecord(fView, fView, record);
                }

                // Must be unconditional: UpdateChangedRecords also applies a
                // deferred transition from JumpToRecord, whose dialog closes
                // with a 'false' result (so `edited` is not a valid filter here).
                UpdateChangedRecords(record);
            } catch (Exception ex) {
                Logger.WriteError("BaseWinController.EditRecord()", ex);
            }
        }

        public async void DeleteRecord()
        {
            try {
                GDMRecordType rt = GetSelectedRecordType();
                GDMRecord record = GetSelectedRecordEx();
                if (record != null && await BaseController.DeleteRecord(fView, record, true)) {
                    RefreshRecordsView(rt);
                }
            } catch (Exception ex) {
                Logger.WriteError("BaseWinController.DeleteRecord()", ex);
            }
        }

        public void ChangeListItem(IListView sender)
        {
            GDMRecord record = sender.GetSelectedData() as GDMRecord;
            if (record == null) return;

            try {
                NavAdd(record);

                var hyperView = GetHyperViewByType(record.RecordType);
                if (hyperView != null) {
                    GKInfoPanel.GetRecordContent(fContext, record, hyperView.Lines, RecordContentType.Full);
                }
            } catch (Exception ex) {
                Logger.WriteError("BaseWinController.ChangeListItem()", ex);
            }
        }

        public void SelectSummaryLink(IHyperView sender, string linkName)
        {
            if (linkName.StartsWith(GKData.INFO_HTTP_PREFIX)) {
                GKUtils.LoadExtFile(linkName);
                return;
            }

            if (linkName.StartsWith(GKData.INFO_HREF_VIEW)) {
                fView.ShowMedia(linkName, false);
            } else if (linkName.StartsWith(GKData.INFO_HREF_FILTER_INDI)) {
                string xref = linkName.Remove(0, GKData.INFO_HREF_FILTER_INDI.Length);
                var rec = fContext.Tree.FindXRef<GDMRecord>(xref);
                if (rec is GDMSourceRecord) {
                    var listMan = GetRecordsListManByType(GDMRecordType.rtIndividual);
                    IndividualListFilter iFilter = (IndividualListFilter)listMan.Filter;
                    iFilter.SourceMode = FilterGroupMode.Selected;
                    iFilter.SourceRef = rec.XRef;
                    ApplyFilter(GDMRecordType.rtIndividual, listMan);
                    fView.ShowRecordsTab(GDMRecordType.rtIndividual);
                }
            } else if (linkName.StartsWith(GKData.INFO_HREF_LOC_SUB)) {
                string xref = linkName.Remove(0, GKData.INFO_HREF_LOC_SUB.Length);
                var locRec = fContext.Tree.FindXRef<GDMLocationRecord>(xref);
                if (locRec != null) BaseController.ShowMap_Sub(fView, locRec);
            } else if (linkName.StartsWith(GKData.INFO_HREF_LOC_INDI)) {
                string xref = linkName.Remove(0, GKData.INFO_HREF_LOC_INDI.Length);
                var locRec = fContext.Tree.FindXRef<GDMLocationRecord>(xref);
                if (locRec != null) BaseController.ShowMap_Indi(fView, locRec);
            } else if (linkName.StartsWith(GKData.INFO_HREF_EXPAND_ASSO)) {
                GKInfoPanel.ExpandExtInfo(fContext, sender, linkName);
            } else {
                SelectRecordByXRef(linkName);
            }
        }

        public void SelectByRec(GDMRecord record)
        {
            if (record == null)
                throw new ArgumentNullException(nameof(record));

            fView.Activate();
            SelectRecordByXRef(record.XRef);
        }

        public void SelectRecordByXRef(string xref, bool delayedTransition = false)
        {
            GDMRecord record = fContext.Tree.FindXRef<GDMRecord>(xref);

            if (delayedTransition) {
                fDelayedTransitionRecord = record;
                return;
            }

            if (fDelayedTransitionRecord != null) {
                record = fDelayedTransitionRecord;
                fDelayedTransitionRecord = null;
            }

            IListView rView = (record == null) ? null : GetRecordsViewByType(record.RecordType);
            if (rView != null) {
                fView.ShowRecordsTab(record.RecordType);
                rView.Activate();
                rView.SelectItem(record);
            }
        }

        public StringList GetRecordContent(GDMRecord record, RecordContentType contentType)
        {
            StringList ctx = new StringList();
            GKInfoPanel.GetRecordContent(fContext, record, ctx, contentType);
            return ctx;
        }

        public bool RecordIsFiltered(GDMRecord record)
        {
            bool result = false;
            if (record != null) {
                IListView rView = GetRecordsViewByType(record.RecordType);
                result = (rView != null && rView.ListMan.IndexOfItem(record) >= 0);
            }
            return result;
        }

        public void Undo()
        {
            fContext.DoUndo();
        }

        public void Redo()
        {
            fContext.DoRedo();
        }

        public void CopyContent()
        {
            var hyperView = GetHyperViewByType(GetSelectedRecordType());
            CopyContent(hyperView);
        }

        public void CopyContent(IHyperView hyperView)
        {
            if (hyperView == null) return;

            var text = Regex.Replace(hyperView.Lines.Text, @"\[.*?\]", string.Empty, RegexOptions.Compiled);
            AppHost.Instance.SetClipboardText(text);
        }

        #endregion

        #region UI

        public void SetTabPart(GDMRecordType recType, IListView listView, string splitterName, IHyperView summary)
        {
            fTabParts[(int)recType] = new TabParts(recType, listView, splitterName, summary);
        }

        public void SetTabVisible(GDMRecordType recType, bool visible)
        {
            var strRecType = ((int)recType).ToString();

            var tabLocs = GetControl<ITabPage>("tab" + strRecType);
            _tabsRecords.SetTabVisible(tabLocs, visible);
        }

        /// <summary>
        /// Sets tab splitter positions in response to UI events.
        /// </summary>
        /// <param name="userChange">true - if user change event (SplitterMoved), false - settings change event</param>
        public void SetSummaryWidth(bool userChange)
        {
            if (!AppHost.Instance.HasFeatureSupport(Feature.Graphics) || AppHost.Instance.HasFeatureSupport(Feature.Mobile))
                return;

            try {
                GlobalOptions globOpts = GlobalOptions.Instance;
                int currentTab;

                if (userChange) {
                    currentTab = _tabsRecords.SelectedIndex + 1;
                    int splitterPos = GetControl<ISplitter>(fTabParts[currentTab].SplitterName).Position;

                    if (globOpts.KeepInfoPansOverallSize) {
                        globOpts.InfoPansOverallSize = splitterPos;
                    } else {
                        GDMRecordType rt = (GDMRecordType)currentTab;
                        globOpts.ListOptions[rt].SplitterPosition = splitterPos;
                    }
                } else {
                    currentTab = 0;
                }

                for (int i = 0; i < fTabParts.Length; i++) {
                    var tab = fTabParts[i];
                    if (tab == null) continue;
                    if (globOpts.DisableNonStdFeatures && tab.RecType >= GDMRecordType.rtGroup) continue;

                    if (globOpts.KeepInfoPansOverallSize) {
                        if (i != currentTab) {
                            SetSplitterPos(tab, globOpts.InfoPansOverallSize);
                        }
                    } else {
                        if (!userChange) {
                            GDMRecordType rt = (GDMRecordType)i;
                            SetSplitterPos(tab, globOpts.ListOptions[rt].SplitterPosition);
                        }
                    }
                }
            } catch (Exception ex) {
                Logger.WriteError("BaseWinController.SetSummaryWidth()", ex);
            }
        }

        private void SetSplitterPos(TabParts tab, int splitterPos)
        {
            var splName = tab.SplitterName;

            try {
                if (splitterPos <= 0) splitterPos = 300;

                var splitterHandler = GetControl<ISplitter>(splName);
                fView.EnableSplitterEvent(splitterHandler, false);
                splitterHandler.Position = splitterPos;
                fView.EnableSplitterEvent(splitterHandler, true);
            } catch (Exception) {
                Logger.WriteError(string.Format("BaseWinController.SetSplitterPos(): Field `{0}` not found", splName));
            }
        }

        public GDMRecordType GetSelectedRecordType()
        {
            return (GDMRecordType)(_tabsRecords.SelectedIndex + 1);
        }

        public IListView GetRecordsViewByType(GDMRecordType recType)
        {
            if (recType == GDMRecordType.rtNone)
                return null;

            int rt = (int)recType;
            TabParts tabPart = (rt < 0 || rt >= fTabParts.Length) ? null : fTabParts[rt];
            return (tabPart == null) ? null : tabPart.ListView;
        }

        /// <summary>
        /// Gets a hyper-view control for the specified record type.
        /// </summary>
        /// <param name="recType">Record type for which a hyper view control is
        /// required.</param>
        /// <returns>Hyper view control.</returns>
        public IHyperView GetHyperViewByType(GDMRecordType recType)
        {
            IHyperView view = fTabParts[(int)recType].Summary;
            return view;
        }

        public IRecordsListModel GetRecordsListManByType(GDMRecordType recType)
        {
            IListView rView = GetRecordsViewByType(recType);
            return (rView == null) ? null : (IRecordsListModel)rView.ListMan;
        }

        public GDMRecord GetSelectedRecordEx()
        {
            GDMRecordType recType = GetSelectedRecordType();
            IListView rView = GetRecordsViewByType(recType);
            return (rView == null) ? null : (rView.GetSelectedData() as GDMRecord);
        }

        public GDMIndividualRecord GetSelectedPerson()
        {
            return GetSelectedRecordEx() as GDMIndividualRecord;
        }

        public void ClearSummaries()
        {
            for (var rt = GDMRecordType.rtIndividual; rt <= GDMRecordType.rtLocation; rt++) {
                IHyperView summary = fTabParts[(int)rt].Summary;
                if (summary != null) {
                    summary.Lines.Clear();
                }
            }
        }

        public void RefreshLists(bool columnsChanged)
        {
            for (var rt = GDMRecordType.rtIndividual; rt <= GDMRecordType.rtLocation; rt++) {
                IListView listview = fTabParts[(int)rt].ListView;
                if (listview != null) {
                    listview.UpdateContents(columnsChanged);
                }
            }

            AppHost.Instance.UpdateControls(false);
        }

        public List<GDMRecord> GetContentList(GDMRecordType recType)
        {
            IListView rView = GetRecordsViewByType(recType);
            return (rView == null) ? null : ((IRecordsListModel)rView.ListMan).GetRecordsList();
        }

        public void RestoreListsSettings()
        {
            var globOptions = GlobalOptions.Instance;
            for (var rt = GDMRecordType.rtIndividual; rt <= GDMRecordType.rtLocation; rt++) {
                IListView rView = fTabParts[(int)rt].ListView;
                if (rView != null) {
                    var columnOpts = globOptions.ListOptions[rt];
                    rView.SetSortColumn(columnOpts.SortColumn, false);
                    columnOpts.Columns.CopyTo(rView.ListMan.ListColumns);
                }
            }
        }

        public void SaveListsSettings()
        {
            var globOptions = GlobalOptions.Instance;
            for (var rt = GDMRecordType.rtIndividual; rt <= GDMRecordType.rtLocation; rt++) {
                IListView rView = fTabParts[(int)rt].ListView;
                if (rView != null) {
                    var columnOpts = globOptions.ListOptions[rt];
                    columnOpts.SortColumn = rView.SortColumn;
                    rView.ListMan.ListColumns.CopyTo(columnOpts.Columns);
                }
            }
        }

        public void RefreshRecordsView(GDMRecordType recType, bool updateControls = true)
        {
            IListView rView = GetRecordsViewByType(recType);
            if (rView != null) {
                rView.UpdateContents();

                if (updateControls)
                    AppHost.Instance.UpdateControls(false);
            }
        }

        public void UpdateChangedRecords(GDMRecord select = null)
        {
            var recTypes = fChangedRecords.Select(o => o.RecordType).Distinct();
            foreach (var rt in recTypes) {
                RefreshRecordsView(rt, false);
            }
            fChangedRecords.Clear();

            if (select != null) {
                fView.SelectRecordByXRef(select.XRef);
            }

            AppHost.Instance.UpdateControls(false);
        }

        public void CheckChangedRecord(GDMRecord record, bool active)
        {
            int idx = fChangedRecords.IndexOf(record);
            if (active) {
                if (idx < 0) {
                    fChangedRecords.Add(record);
                }
            } else {
                if (idx >= 0) {
                    fChangedRecords.RemoveAt(idx);
                }
            }
        }

        public void UpdateSettings()
        {
            bool disNoStd = GlobalOptions.Instance.DisableNonStdFeatures;
            SetTabVisible(GDMRecordType.rtGroup, !disNoStd);
            SetTabVisible(GDMRecordType.rtResearch, !disNoStd);
            SetTabVisible(GDMRecordType.rtTask, !disNoStd);
            SetTabVisible(GDMRecordType.rtCommunication, !disNoStd);
            SetTabVisible(GDMRecordType.rtLocation, !disNoStd);

            SetSummaryWidth(false);
            RestoreListsSettings();
            RefreshLists(true);
            SetMainTitle();
        }

        public void NavAdd(GDMRecord aRec)
        {
            if (aRec == null) return;

            fNavman.Current = aRec;
            AppHost.Instance.UpdateControls(false);
        }

        public void NavNext()
        {
            GDMRecord rec = fNavman.Next();
            if (rec != null) {
                fView.SelectRecordByXRef(rec.XRef);
                AppHost.Instance.UpdateControls(false);
            }
        }

        public void NavPrev()
        {
            GDMRecord rec = fNavman.Back();
            if (rec != null) {
                fView.SelectRecordByXRef(rec.XRef);
                AppHost.Instance.UpdateControls(false);
            }
        }

        public bool NavCanBackward()
        {
            return fNavman.CanBackward();
        }

        public bool NavCanForward()
        {
            return fNavman.CanForward();
        }

        public void SetMainTitle()
        {
            string caption = (GlobalOptions.Instance.DisplayFullFileName) ? fContext.FileName : Path.GetFileName(fContext.FileName);
            if (fContext.Modified) {
                caption = @"* " + caption;
            }
            if (fContext.ReadOnly) {
                caption = caption + @" [" + LangMan.LS(LSID.ReadOnlyMark) + @"]";
            }
            fView.SetTitle(caption);
        }

        public void ChangeFileName()
        {
            SetMainTitle();
            GlobalOptions.Instance.LastDir = Path.GetDirectoryName(fContext.FileName);
            AppHost.Instance.AddMRU(fContext.FileName);
        }

        public IList<ISearchResult> FindAll(string searchPattern)
        {
            GDMRecordType rt = GetSelectedRecordType();
            IRecordsListModel listMan = GetRecordsListManByType(rt);
            IList<ISearchResult> result = (listMan == null) ? new List<ISearchResult>() : listMan.FindAll(searchPattern);
            return result;
        }

        public void SetFilter()
        {
            if (!fView.AllowFilter()) return;

            GDMRecordType rt = GetSelectedRecordType();
            IRecordsListModel listMan = GetRecordsListManByType(rt);
            if (listMan == null) return;

            switch (rt) {
                case GDMRecordType.rtIndividual:
                    ShowPersonsFilter(rt, listMan);
                    break;

                case GDMRecordType.rtFamily:
                case GDMRecordType.rtNote:
                case GDMRecordType.rtMultimedia:
                case GDMRecordType.rtSource:
                case GDMRecordType.rtRepository:
                case GDMRecordType.rtGroup:
                case GDMRecordType.rtResearch:
                case GDMRecordType.rtTask:
                case GDMRecordType.rtCommunication:
                case GDMRecordType.rtLocation:
                    ShowCommonFilter(rt, listMan);
                    break;
            }
        }

        public IImage GetShieldImage()
        {
            var ssStruct = GKData.ShieldStates[(int)fContext.ShieldState];

            IImage img;
            if (AppHost.Instance.HasFeatureSupport(Feature.Mobile)) {
                // old function
                img = AppHost.GfxProvider.LoadResourceImage(ssStruct.ResName, ImageTarget.UI, true);
            } else {
                img = AppHost.ThemeManager.GetThemeImage(ssStruct.ThemeElement, true);
            }
            return img;
        }

        #endregion

        public override void UpdateView()
        {
        }

        public void UpdateNavControls()
        {
            try {
                if (fHasToolbar && !AppHost.Instance.HasFeatureSupport(Feature.Mobile)) {
                    GetControl<IToolItem>("tbPrev").Enabled = NavCanBackward();
                    GetControl<IToolItem>("tbNext").Enabled = NavCanForward();
                }
            } catch (Exception ex) {
                Logger.WriteError("BaseWinController.UpdateNavControls()", ex);
            }
        }

        public void UpdateControls(bool forceDeactivate, bool blockDependent = false)
        {
            try {
                IWorkWindow workWin = AppHost.Instance.GetWorkWindow();
                IBaseWindow curBase = (forceDeactivate) ? null : AppHost.Instance.GetCurrentFile();
                IChartWindow curChart = (workWin is IChartWindow chartWin) ? chartWin : null;

                GDMRecordType rt = (curBase == null) ? GDMRecordType.rtNone : curBase.GetSelectedRecordType();
                bool baseEn = (rt != GDMRecordType.rtNone);
                bool readonlyBase = (curBase != null && curBase.Context.ReadOnly);
                bool indivEn = baseEn && rt == GDMRecordType.rtIndividual;
                bool ifEn = baseEn && (rt == GDMRecordType.rtIndividual || rt == GDMRecordType.rtFamily);
                bool canSave = (baseEn && !readonlyBase) || (curChart != null);
                bool canEdit = baseEn && !readonlyBase;
                bool canFlt = workWin != null && workWin.AllowFilter();

                bool hasMobile = AppHost.Instance.HasFeatureSupport(Feature.Mobile);

                if (!hasMobile) {
                    GetControl<IMenuItem>("miFileSave").Enabled = canSave;
                    GetControl<IMenuItem>("miFileSaveAs").Enabled = canSave;

                    if (AppHost.Instance.HasFeatureSupport(Feature.DesktopV3)) {
                        GetControl<IMenuItem>("miFileReload").Enabled = baseEn && !fContext.IsUnknown();
                    }

                    GetControl<IMenuItem>("miFileClose").Enabled = baseEn;
                    GetControl<IMenuItem>("miFileProperties").Enabled = baseEn;
                    GetControl<IMenuItem>("miExportTable").Enabled = baseEn;

                    GetControl<IMenuItem>("miRecordAdd").Enabled = canEdit;
                    GetControl<IMenuItem>("miRecordEdit").Enabled = canEdit;
                    GetControl<IMenuItem>("miRecordDelete").Enabled = canEdit;
                    GetControl<IMenuItem>("miFilter").Enabled = canFlt;
                    GetControl<IMenuItem>("miSearch").Enabled = workWin != null && workWin.AllowQuickSearch();

                    GetControl<IMenuItem>("miPedigree").Enabled = indivEn;
                    GetControl<IMenuItem>("miTreeAncestors").Enabled = ifEn;
                    GetControl<IMenuItem>("miTreeDescendants").Enabled = ifEn;
                    GetControl<IMenuItem>("miTreeBoth").Enabled = ifEn;

                    GetControl<IMenuItem>("miPedigreeAscend").Enabled = indivEn;
                    GetControl<IMenuItem>("miPedigreeDescend").Enabled = indivEn;

                    GetControl<IMenuItem>("miStats").Enabled = baseEn;
                    GetControl<IMenuItem>("miExportToFamilyBook").Enabled = baseEn;
                    GetControl<IMenuItem>("miExportToTreesAlbum").Enabled = baseEn;

                    GetControl<IMenuItem>("miTreeTools").Enabled = baseEn;
                    GetControl<IMenuItem>("miOrganizer").Enabled = baseEn;

                    if (AppHost.Instance.HasFeatureSupport(Feature.Graphics)) {
                        GetControl<IMenuItem>("miSlideshow").Enabled = baseEn;
                        GetControl<IMenuItem>("miScripts").Enabled = baseEn;
                    }
                }

                if (fHasToolbar) {
                    GetControl<IToolItem>("tbFileSave").Enabled = canSave;
                    GetControl<IToolItem>("tbRecordAdd").Enabled = canEdit;
                    GetControl<IToolItem>("tbRecordEdit").Enabled = canEdit;
                    GetControl<IToolItem>("tbRecordDelete").Enabled = canEdit;
                    GetControl<IToolItem>("tbFilter").Enabled = canFlt;
                    GetControl<IToolItem>("tbTreeAncestors").Enabled = ifEn;
                    GetControl<IToolItem>("tbTreeDescendants").Enabled = ifEn;
                    GetControl<IToolItem>("tbTreeBoth").Enabled = ifEn;

                    if (!hasMobile) {
                        GetControl<IToolItem>("tbStats").Enabled = baseEn;
                        GetControl<IToolItem>("tbPedigree").Enabled = indivEn;
                        GetControl<IMenuItem>("miPedigreeAscend2").Enabled = indivEn;
                        GetControl<IMenuItem>("miPedigreeDescend2").Enabled = indivEn;
                    }
                }

                UpdateNavControls();

                if (workWin != null && !blockDependent) {
                    workWin.UpdateControls();
                }
            } catch (Exception ex) {
                Logger.WriteError("BaseWinController.UpdateControls()", ex);
            }
        }

        public override void SetLocale()
        {
            try {
                bool disNoStd = GlobalOptions.Instance.DisableNonStdFeatures;

                var tabControl = _tabsRecords;
                if (tabControl.Pages.Count >= 11) {
                    tabControl.Pages[0].Text = LangMan.LS(LSID.RPIndividuals);
                    tabControl.Pages[1].Text = LangMan.LS(LSID.RPFamilies);
                    tabControl.Pages[2].Text = LangMan.LS(LSID.RPNotes);
                    tabControl.Pages[3].Text = LangMan.LS(LSID.RPMultimedia);
                    tabControl.Pages[4].Text = LangMan.LS(LSID.RPSources);
                    tabControl.Pages[5].Text = LangMan.LS(LSID.RPRepositories);
                    tabControl.Pages[6].Text = LangMan.LS(LSID.RPGroups);
                    tabControl.Pages[7].Text = LangMan.LS(LSID.RPResearches);
                    tabControl.Pages[8].Text = LangMan.LS(LSID.RPTasks);
                    tabControl.Pages[9].Text = LangMan.LS(LSID.RPCommunications);
                    tabControl.Pages[10].Text = LangMan.LS(LSID.RPLocations);
                }

                bool gfxUI = AppHost.Instance.HasFeatureSupport(Feature.Graphics);

                if (!AppHost.Instance.HasFeatureSupport(Feature.Mobile)) {
                    GetControl<IMenuItem>("miFile").Text = LangMan.LS(LSID.MIFile);
                    GetControl<IMenuItem>("miEdit").Text = LangMan.LS(LSID.MIEdit);
                    GetControl<IMenuItem>("miPedigree").Text = LangMan.LS(LSID.MIPedigree);
                    GetControl<IMenuItem>("miService").Text = LangMan.LS(LSID.MIService);
                    GetControl<IMenuItem>("miReports").Text = LangMan.LS(LSID.Reports);
                    GetControl<IMenuItem>("miPlugins").Text = LangMan.LS(LSID.Plugins);
                    GetControl<IMenuItem>("miHelp").Text = LangMan.LS(LSID.MIHelp);

                    GetControl<IMenuItem>("miFileNew").Text = LangMan.LS(LSID.MIFileNew);
                    GetControl<IMenuItem>("miFileLoad").Text = LangMan.LS(LSID.MIFileLoad);

                    if (AppHost.Instance.HasFeatureSupport(Feature.DesktopV3)) {
                        GetControl<IMenuItem>("miFileReload").Text = LangMan.LS(LSID.MIFileReload);
                        GetControl<IMenuItem>("miExportToPhotoAlbum").Text = LangMan.LS(LSID.PhotoAlbum);
                    }

                    GetControl<IMenuItem>("miMRUFiles").Text = LangMan.LS(LSID.MIMRUFiles);
                    GetControl<IMenuItem>("miFileSave").Text = LangMan.LS(LSID.MIFileSave);
                    GetControl<IMenuItem>("miFileSaveAs").Text = LangMan.LS(LSID.MIFileSaveAs);
                    GetControl<IMenuItem>("miFileClose").Text = LangMan.LS(LSID.MIFileClose);
                    GetControl<IMenuItem>("miFileProperties").Text = LangMan.LS(LSID.MIFileProperties) + @"...";
                    GetControl<IMenuItem>("miExport").Text = LangMan.LS(LSID.MIExport);
                    GetControl<IMenuItem>("miExportToFamilyBook").Text = LangMan.LS(LSID.MIExportToFamilyBook);
                    GetControl<IMenuItem>("miExportToTreesAlbum").Text = LangMan.LS(LSID.TreesAlbum);
                    GetControl<IMenuItem>("miExportTable").Text = LangMan.LS(LSID.ExportTable);
                    GetControl<IMenuItem>("miExportToStrictGEDCOM").Text = LangMan.LS(LSID.ExportToStrictGEDCOM);
                    GetControl<IMenuItem>("miExit").Text = LangMan.LS(LSID.MIExit);

                    GetControl<IMenuItem>("miRecordAdd").Text = LangMan.LS(LSID.MIRecordAdd);
                    GetControl<IMenuItem>("miRecordEdit").Text = LangMan.LS(LSID.MIRecordEdit);
                    GetControl<IMenuItem>("miRecordDelete").Text = LangMan.LS(LSID.MIRecordDelete);
                    GetControl<IMenuItem>("miSearch").Text = LangMan.LS(LSID.Search);
                    GetControl<IMenuItem>("miFindAndReplace").Text = LangMan.LS(LSID.FindAndReplace);
                    GetControl<IMenuItem>("miFilter").Text = LangMan.LS(LSID.MIFilter) + @"...";

                    GetControl<IMenuItem>("miTreeAncestors").Text = LangMan.LS(LSID.MITreeAncestors);
                    GetControl<IMenuItem>("miTreeDescendants").Text = LangMan.LS(LSID.MITreeDescendants);
                    GetControl<IMenuItem>("miTreeBoth").Text = LangMan.LS(LSID.MITreeBoth);
                    GetControl<IMenuItem>("miPedigreeAscend").Text = LangMan.LS(LSID.MIPedigreeAscend);
                    GetControl<IMenuItem>("miPedigreeDescend").Text = LangMan.LS(LSID.MIPedigreeDescend);
                    GetControl<IMenuItem>("miStats").Text = LangMan.LS(LSID.MIStats) + @"...";
                    GetControl<IMenuItem>("miRelationshipCalculator").Text = LangMan.LS(LSID.RelationshipCalculator);

                    GetControl<IMenuItem>("miChronicle").Text = LangMan.LS(LSID.MIChronicle) + @"...";
                    GetControl<IMenuItem>("miOrganizer").Text = LangMan.LS(LSID.MIOrganizer) + @"...";
                    GetControl<IMenuItem>("miTreeTools").Text = LangMan.LS(LSID.MITreeTools);
                    GetControl<IMenuItem>("miOptions").Text = LangMan.LS(LSID.MIOptions) + @"...";

                    GetControl<IMenuItem>("miTreeCompare").Text = LangMan.LS(LSID.TreeCompare);
                    GetControl<IMenuItem>("miTreeMerge").Text = LangMan.LS(LSID.TreeMerge);
                    GetControl<IMenuItem>("miTreeSplit").Text = LangMan.LS(LSID.TreeSplit);
                    GetControl<IMenuItem>("miRecMerge").Text = LangMan.LS(LSID.MergeDuplicates);
                    GetControl<IMenuItem>("miFamilyGroups").Text = LangMan.LS(LSID.FragmentSearch);
                    GetControl<IMenuItem>("miTreeCheck").Text = LangMan.LS(LSID.TreeCheck);

                    GetControl<IMenuItem>("miPatSearch").Text = LangMan.LS(LSID.PatriarchsSearch);
                    GetControl<IMenuItem>("miPatSearch").Enabled = !disNoStd;
                    GetControl<IMenuItem>("miPlacesManager").Text = LangMan.LS(LSID.PlacesManager);
                    GetControl<IMenuItem>("miPlacesManager").Enabled = !disNoStd;

                    GetControl<IMenuItem>("miContext").Text = LangMan.LS(LSID.MIContext);
                    GetControl<IMenuItem>("miAbout").Text = LangMan.LS(LSID.MIAbout) + @"...";
                    GetControl<IMenuItem>("miLogSend").Text = LangMan.LS(LSID.LogSend);
                    GetControl<IMenuItem>("miLogView").Text = LangMan.LS(LSID.LogView);

                    if (gfxUI) {
                        GetControl<IMenuItem>("miAncestorsCircle").Text = LangMan.LS(LSID.AncestorsCircle);
                        GetControl<IMenuItem>("miDescendantsCircle").Text = LangMan.LS(LSID.DescendantsCircle);

                        GetControl<IMenuItem>("miMap").Text = LangMan.LS(LSID.MIMap) + @"...";
                        GetControl<IMenuItem>("miMap").Enabled = !disNoStd;

                        GetControl<IMenuItem>("miScripts").Text = LangMan.LS(LSID.MIScripts);

                        GetControl<IMenuItem>("miSlideshow").Text = LangMan.LS(LSID.Slideshow) + @"...";
                        GetControl<IMenuItem>("miPhotosBatchAdding").Text = LangMan.LS(LSID.PhotosBatchAdding);
                        GetControl<IMenuItem>("miCleanImagesCache").Text = LangMan.LS(LSID.CleanImagesCache);

                        if (AppHost.Instance.HasFeatureSupport(Feature.DesktopV3)) {
                            GetControl<IMenuItem>("miTreeSync").Text = LangMan.LS(LSID.SynchronizeTrees);
                        }

                        GetControl<IMenuItem>("miWindow").Text = LangMan.LS(LSID.MIWindow);
                        GetControl<IMenuItem>("miWinCascade").Text = LangMan.LS(LSID.MIWinCascade);
                        GetControl<IMenuItem>("miWinHTile").Text = LangMan.LS(LSID.MIWinHTile);
                        GetControl<IMenuItem>("miWinVTile").Text = LangMan.LS(LSID.MIWinVTile);
                        GetControl<IMenuItem>("miWinMinimize").Text = LangMan.LS(LSID.MIWinMinimize);
                    }

                    if (fHasToolbar) {
                        SetToolTip("tbFileNew", LangMan.LS(LSID.FileNewTip));
                        SetToolTip("tbFileLoad", LangMan.LS(LSID.FileLoadTip));
                        SetToolTip("tbFileSave", LangMan.LS(LSID.FileSaveTip));
                        SetToolTip("tbRecordAdd", LangMan.LS(LSID.RecordAddTip));
                        SetToolTip("tbRecordEdit", LangMan.LS(LSID.RecordEditTip));
                        SetToolTip("tbRecordDelete", LangMan.LS(LSID.RecordDeleteTip));
                        SetToolTip("tbFilter", LangMan.LS(LSID.FilterTip));
                        SetToolTip("tbTreeAncestors", LangMan.LS(LSID.TreeAncestorsTip));
                        SetToolTip("tbTreeDescendants", LangMan.LS(LSID.TreeDescendantsTip));
                        SetToolTip("tbTreeBoth", LangMan.LS(LSID.TreeBothTip));
                        SetToolTip("tbPedigree", LangMan.LS(LSID.PedigreeTip));
                        SetToolTip("tbStats", LangMan.LS(LSID.StatsTip));
                        SetToolTip("tbPrev", LangMan.LS(LSID.PrevRec));
                        SetToolTip("tbNext", LangMan.LS(LSID.NextRec));
                        SetToolTip("tbPartialView", LangMan.LS(LSID.PartialViewTip));

                        GetControl<IMenuItem>("miPedigreeAscend2").Text = LangMan.LS(LSID.MIPedigreeAscend);
                        GetControl<IMenuItem>("miPedigreeDescend2").Text = LangMan.LS(LSID.MIPedigreeDescend);
                    }

                    GetControl<IMenuItem>("miContRecordAdd").Text = LangMan.LS(LSID.MIRecordAdd);
                    GetControl<IMenuItem>("miContRecordEdit").Text = LangMan.LS(LSID.MIRecordEdit);
                    GetControl<IMenuItem>("miContRecordDelete").Text = LangMan.LS(LSID.MIRecordDelete);
                    GetControl<IMenuItem>("miContRecordDuplicate").Text = LangMan.LS(LSID.RecordDuplicate);
                    GetControl<IMenuItem>("miContRecordMerge").Text = LangMan.LS(LSID.MergeDuplicates);

                    GetControl<IMenuItem>("miContMediaMoveFile").Text = LangMan.LS(LSID.MoveFiles);
                    GetControl<IMenuItem>("miContMediaMoveFile2Abs").Text = LangMan.LS(LSID.STRef);
                    GetControl<IMenuItem>("miContMediaMoveFile2Rel").Text = LangMan.LS(LSID.STRel);
                    GetControl<IMenuItem>("miContMediaMoveFile2Arc").Text = LangMan.LS(LSID.STArc);

                    GetControl<IMenuItem>("miCopyContent").Text = LangMan.LS(LSID.Copy);

                    var miPlugins = GetControl<IMenuItem>("miPlugins");
                    for (int i = 0, num = miPlugins.SubItems.Count; i < num; i++) {
                        var mi = miPlugins.SubItems[i];
                        var plugin = (IPlugin)mi.Tag;
                        mi.Text = plugin.DisplayName;
                    }

                    var miReports = GetControl<IMenuItem>("miReports");
                    for (int i = 0, num = miReports.SubItems.Count; i < num; i++) {
                        var mi = miReports.SubItems[i];
                        var plugin = (IPlugin)mi.Tag;
                        mi.Text = plugin.DisplayName;
                    }

                    if (gfxUI) {
                        var miThemes = GetControl<IMenuItem>("miThemes");
                        miThemes.Text = LangMan.LS(LSID.Themes);
                        if (!AppHost.Instance.HasFeatureSupport(Feature.Themes)) {
                            miThemes.Enabled = false;
                        }
                    }
                }
            } catch (Exception ex) {
                Logger.WriteError("BaseWinController.SetLocale()", ex);
            }
        }

        public override void ApplyTheme()
        {
            if (!AppHost.Instance.HasFeatureSupport(Feature.Themes)) return;

            // menu
            GetControl<IMenuItem>("miFileNew").Glyph = AppHost.ThemeManager.GetThemeImage(ThemeElement.Glyph_GEDNew);
            GetControl<IMenuItem>("miFileLoad").Glyph = AppHost.ThemeManager.GetThemeImage(ThemeElement.Glyph_GEDLoad);
            GetControl<IMenuItem>("miFileSave").Glyph = AppHost.ThemeManager.GetThemeImage(ThemeElement.Glyph_GEDSave);
            GetControl<IMenuItem>("miFileProperties").Glyph = AppHost.ThemeManager.GetThemeImage(ThemeElement.Glyph_FileProperties);
            GetControl<IMenuItem>("miExport").Glyph = AppHost.ThemeManager.GetThemeImage(ThemeElement.Glyph_Export);
            GetControl<IMenuItem>("miExportTable").Glyph = AppHost.ThemeManager.GetThemeImage(ThemeElement.Glyph_ExportTable);
            GetControl<IMenuItem>("miExit").Glyph = AppHost.ThemeManager.GetThemeImage(ThemeElement.Glyph_Exit);

            GetControl<IMenuItem>("miRecordAdd").Glyph = AppHost.ThemeManager.GetThemeImage(ThemeElement.Glyph_RecordAdd);
            GetControl<IMenuItem>("miRecordEdit").Glyph = AppHost.ThemeManager.GetThemeImage(ThemeElement.Glyph_RecordEdit);
            GetControl<IMenuItem>("miRecordDelete").Glyph = AppHost.ThemeManager.GetThemeImage(ThemeElement.Glyph_RecordDelete);
            GetControl<IMenuItem>("miSearch").Glyph = AppHost.ThemeManager.GetThemeImage(ThemeElement.Glyph_Search);
            GetControl<IMenuItem>("miFilter").Glyph = AppHost.ThemeManager.GetThemeImage(ThemeElement.Glyph_Filter);
            GetControl<IMenuItem>("miFindAndReplace").Glyph = AppHost.ThemeManager.GetThemeImage(ThemeElement.Glyph_FindAndReplace);

            GetControl<IMenuItem>("miTreeAncestors").Glyph = AppHost.ThemeManager.GetThemeImage(ThemeElement.Glyph_TreeAncestors);
            GetControl<IMenuItem>("miTreeDescendants").Glyph = AppHost.ThemeManager.GetThemeImage(ThemeElement.Glyph_TreeDescendants);
            GetControl<IMenuItem>("miTreeBoth").Glyph = AppHost.ThemeManager.GetThemeImage(ThemeElement.Glyph_TreeBoth);
            GetControl<IMenuItem>("miPedigreeAscend").Glyph = AppHost.ThemeManager.GetThemeImage(ThemeElement.Glyph_Pedigree);
            GetControl<IMenuItem>("miPedigreeDescend").Glyph = AppHost.ThemeManager.GetThemeImage(ThemeElement.Glyph_Pedigree);
            GetControl<IMenuItem>("miMap").Glyph = AppHost.ThemeManager.GetThemeImage(ThemeElement.Glyph_Maps);
            GetControl<IMenuItem>("miStats").Glyph = AppHost.ThemeManager.GetThemeImage(ThemeElement.Glyph_Stats);
            GetControl<IMenuItem>("miExportToFamilyBook").Glyph = AppHost.ThemeManager.GetThemeImage(ThemeElement.Glyph_FamilyBook);
            GetControl<IMenuItem>("miRelationshipCalculator").Glyph = AppHost.ThemeManager.GetThemeImage(ThemeElement.Glyph_RelationshipCalculator);

            GetControl<IMenuItem>("miAncestorsCircle").Glyph = AppHost.ThemeManager.GetThemeImage(ThemeElement.Glyph_CircleAncestors);
            GetControl<IMenuItem>("miDescendantsCircle").Glyph = AppHost.ThemeManager.GetThemeImage(ThemeElement.Glyph_CircleDescendants);

            GetControl<IMenuItem>("miOrganizer").Glyph = AppHost.ThemeManager.GetThemeImage(ThemeElement.Glyph_Organizer);
            GetControl<IMenuItem>("miSlideshow").Glyph = AppHost.ThemeManager.GetThemeImage(ThemeElement.Glyph_Slideshow);
            GetControl<IMenuItem>("miScripts").Glyph = AppHost.ThemeManager.GetThemeImage(ThemeElement.Glyph_Scripts);
            GetControl<IMenuItem>("miOptions").Glyph = AppHost.ThemeManager.GetThemeImage(ThemeElement.Glyph_Settings);
            GetControl<IMenuItem>("miTreeTools").Glyph = AppHost.ThemeManager.GetThemeImage(ThemeElement.Glyph_Tools);

            GetControl<IMenuItem>("miContext").Glyph = AppHost.ThemeManager.GetThemeImage(ThemeElement.Glyph_Help);
            GetControl<IMenuItem>("miAbout").Glyph = AppHost.ThemeManager.GetThemeImage(ThemeElement.Glyph_About);

            // toolbar
            GetControl<IToolItem>("tbFileNew").Glyph = AppHost.ThemeManager.GetThemeImage(ThemeElement.Glyph_GEDNew, true);
            GetControl<IToolItem>("tbFileLoad").Glyph = AppHost.ThemeManager.GetThemeImage(ThemeElement.Glyph_GEDLoad, true);
            GetControl<IToolItem>("tbFileSave").Glyph = AppHost.ThemeManager.GetThemeImage(ThemeElement.Glyph_GEDSave, true);
            GetControl<IToolItem>("tbRecordAdd").Glyph = AppHost.ThemeManager.GetThemeImage(ThemeElement.Glyph_RecordAdd, true);
            GetControl<IToolItem>("tbRecordEdit").Glyph = AppHost.ThemeManager.GetThemeImage(ThemeElement.Glyph_RecordEdit, true);
            GetControl<IToolItem>("tbRecordDelete").Glyph = AppHost.ThemeManager.GetThemeImage(ThemeElement.Glyph_RecordDelete, true);
            GetControl<IToolItem>("tbFilter").Glyph = AppHost.ThemeManager.GetThemeImage(ThemeElement.Glyph_Filter, true);
            GetControl<IToolItem>("tbTreeAncestors").Glyph = AppHost.ThemeManager.GetThemeImage(ThemeElement.Glyph_TreeAncestors, true);
            GetControl<IToolItem>("tbTreeDescendants").Glyph = AppHost.ThemeManager.GetThemeImage(ThemeElement.Glyph_TreeDescendants, true);
            GetControl<IToolItem>("tbTreeBoth").Glyph = AppHost.ThemeManager.GetThemeImage(ThemeElement.Glyph_TreeBoth, true);
            GetControl<IToolItem>("tbPedigree").Glyph = AppHost.ThemeManager.GetThemeImage(ThemeElement.Glyph_Pedigree, true);
            GetControl<IToolItem>("tbStats").Glyph = AppHost.ThemeManager.GetThemeImage(ThemeElement.Glyph_Stats, true);
            GetControl<IToolItem>("tbPrev").Glyph = AppHost.ThemeManager.GetThemeImage(ThemeElement.Glyph_Prev, true);
            GetControl<IToolItem>("tbNext").Glyph = AppHost.ThemeManager.GetThemeImage(ThemeElement.Glyph_Next, true);
            GetControl<IToolItem>("tbSendMail").Glyph = AppHost.ThemeManager.GetThemeImage(ThemeElement.Glyph_SendMail, true);
            GetControl<IToolItem>("tbPartialView").Glyph = AppHost.ThemeManager.GetThemeImage(ThemeElement.Glyph_PartialView, true);

            UpdatePluginItemsTheme();
        }

        #region Dialogs

        private async void ShowCommonFilter(GDMRecordType rt, IRecordsListModel listMan)
        {
            try {
                using (var dlg = AppHost.Container.Resolve<ICommonFilterDlg>(fView, listMan)) {
                    if (await AppHost.Instance.ShowModalAsync(dlg, fView, false)) {
                        AppHost.Instance.NotifyFilter(fView, rt, listMan, listMan.Filter);
                        ApplyFilter(rt);
                    }
                }
            } catch (Exception ex) {
                Logger.WriteError("BaseWinController.ShowCommonFilter()", ex);
            }
        }

        private async void ShowPersonsFilter(GDMRecordType rt, IRecordsListModel listMan)
        {
            try {
                using (var dlg = AppHost.Container.Resolve<IPersonsFilterDlg>(fView, listMan)) {
                    if (await AppHost.Instance.ShowModalAsync(dlg, fView, false)) {
                        ApplyFilter(rt, listMan);
                    }
                }
            } catch (Exception ex) {
                Logger.WriteError("BaseWinController.ShowPersonsFilter()", ex);
            }
        }

        public void ExportToPhotoAlbum()
        {
            using (var exp = new PhotoAlbumExporter(fView)) {
                exp.Generate(true);
            }
        }

        public void ExportToFamilyBook()
        {
            using (FamilyBookExporter fb = new FamilyBookExporter(fView)) {
                fb.Generate(true);
            }
        }

        public void ExportToTreesAlbum()
        {
            using (TreesAlbumExporter ta = new TreesAlbumExporter(fView)) {
                ta.Generate(true);
            }
        }

        public void ExportTable()
        {
            using (var exExp = new RecordsTableExporter(fView)) {
                exExp.Options = AppHost.Options;
                exExp.Generate(true);
            }
        }

        public async Task ShowFileProperties()
        {
            try {
                fContext.BeginUpdate();

                using (var dlg = AppHost.ResolveDialog<IFilePropertiesDlg>(fView)) {
                    await AppHost.Instance.ShowModalAsync(dlg, fView, false);
                }
            } finally {
                fContext.EndUpdate();
            }
        }

        public async void ShowScripts()
        {
            try {
                try {
                    fContext.BeginUpdate();

                    using (var dlg = AppHost.Container.Resolve<IScriptEditWin>(fView)) {
                        await AppHost.Instance.ShowModalAsync(dlg, fView, false);
                    }
                } finally {
                    fContext.EndUpdate();
                }
            } catch (Exception ex) {
                Logger.WriteError("BaseWinController.ShowScripts()", ex);
            }
        }

        public async void ShowTreeSplit()
        {
            try {
                try {
                    fContext.BeginUpdate();
                    using (var dlg = AppHost.Container.Resolve<ITreeSplitDlg>(fView)) {
                        await AppHost.Instance.ShowModalAsync(dlg, fView, false);
                    }
                } finally {
                    fContext.EndUpdate();
                }
            } catch (Exception ex) {
                Logger.WriteError("BaseWinController.ShowTreeSplit()", ex);
            }
        }

        public async void ShowTreeMerge()
        {
            try {
                try {
                    fContext.BeginUpdate();
                    using (var dlg = AppHost.Container.Resolve<ITreeMergeDlg>(fView)) {
                        await AppHost.Instance.ShowModalAsync(dlg, fView, false);
                    }
                } finally {
                    fContext.EndUpdate();
                }
            } catch (Exception ex) {
                Logger.WriteError("BaseWinController.ShowTreeMerge()", ex);
            }
        }

        public async void ShowTreeCompare()
        {
            try {
                try {
                    fContext.BeginUpdate();
                    using (var dlg = AppHost.Container.Resolve<ITreeCompareDlg>(fView)) {
                        await AppHost.Instance.ShowModalAsync(dlg, fView, false);
                    }
                } finally {
                    fContext.EndUpdate();
                }
            } catch (Exception ex) {
                Logger.WriteError("BaseWinController.ShowTreeCompare()", ex);
            }
        }

        public async void ShowTreeCheck()
        {
            try {
                try {
                    fContext.BeginUpdate();
                    using (var dlg = AppHost.Container.Resolve<ITreeCheckDlg>(fView)) {
                        await AppHost.Instance.ShowModalAsync(dlg, fView, false);
                    }
                } finally {
                    fContext.EndUpdate();
                }
            } catch (Exception ex) {
                Logger.WriteError("BaseWinController.ShowTreeCheck()", ex);
            }
        }

        public async void ShowPlacesManager()
        {
            try {
                try {
                    fContext.BeginUpdate();
                    using (var dlg = AppHost.Container.Resolve<IPlacesManagerDlg>(fView)) {
                        await AppHost.Instance.ShowModalAsync(dlg, fView, false);
                    }
                } finally {
                    fContext.EndUpdate();
                }
            } catch (Exception ex) {
                Logger.WriteError("BaseWinController.ShowPlacesManager()", ex);
            }
        }

        public async void ShowPatSearch()
        {
            try {
                try {
                    fContext.BeginUpdate();
                    using (var dlg = AppHost.Container.Resolve<IPatriarchsSearchDlg>(fView)) {
                        await AppHost.Instance.ShowModalAsync(dlg, fView, false);
                    }
                } finally {
                    fContext.EndUpdate();
                }
            } catch (Exception ex) {
                Logger.WriteError("BaseWinController.ShowPatSearch()", ex);
            }
        }

        public void ShowFamilyGroups()
        {
            try {
                try {
                    var dlg = AppHost.Container.Resolve<IFragmentSearchDlg>(fView);
                    AppHost.Instance.ShowWindow(dlg);
                } finally {
                }
            } catch (Exception ex) {
                Logger.WriteError("BaseWinController.ShowFamilyGroups()", ex);
            }
        }

        public async void ShowPhotosBatchAdding()
        {
            try {
                if (!fContext.CheckBasePath())
                    return;

                string[] fileNames = await AppHost.StdDialogs.GetOpenFiles("", string.Empty, LangMan.LS(LSID.ImagesFilter), 1, "");
                if (fileNames.IsEmpty()) return;

                var defaultStoreType = GlobalOptions.Instance.Multimedia.MediaStoreDefault;
                var timestamp = DateTime.Now;

                int added = 0;
                for (int i = 0; i < fileNames.Length; i++) {
                    var filePath = fileNames[i];

                    try {
                        string fileName = Path.GetFileNameWithoutExtension(filePath);

                        // optional search for a person by file name, like `John Doe, 1817.jpg`
                        GDMIndividualRecord indiRec = null;
                        if (!string.IsNullOrEmpty(fileName)) {
                            string indiName;
                            var facts = new Dictionary<string, string>();

                            if (fileName.Contains(',')) {
                                string[] parts = fileName.Split(',');
                                indiName = parts[0].Trim();
                                if (parts.Length > 1) {
                                    string indiYear = parts[1].Trim();
                                    facts.Add("birth_year", indiYear);
                                }
                            } else {
                                indiName = fileName;
                            }

                            indiRec = fContext.FindIndividual(indiName, facts);
                        }

                        if (AddMediaFile(defaultStoreType, filePath, fileName, indiRec, timestamp))
                            added += 1;
                    } catch (Exception ex) {
                        Logger.WriteError("BaseWinController.ShowPhotosBatchAdding().1", ex);
                    }
                }

                if (added > 0) {
                    RefreshLists(false);
                    fContext.SetModified();
                }

                await AppHost.StdDialogs.ShowMessage(LangMan.LS(LSID.AddedNPhotos, added, fileNames.Length));
            } catch (Exception ex) {
                Logger.WriteError("BaseWinController.ShowPhotosBatchAdding().0", ex);
            }
        }

        private bool AddMediaFile(MediaStoreType storeType, string filePath, string fileName, GDMIndividualRecord indiRec, DateTime timestamp)
        {
            var mediaRec = new GDMMultimediaRecord(fContext.Tree);
            mediaRec.ChangeDate.ChangeDateTime = timestamp;
            fContext.Tree.NewXRef(mediaRec);

            var fileRef = mediaRec.FileReferences.Add(new GDMFileReferenceWithTitle());
            fileRef.MediaType = GDMMediaType.mtPhoto;
            fileRef.Title = fileName;

            if (fContext.MediaSave(fileRef, filePath, storeType)) {
                fContext.Tree.AddRecord(mediaRec);

                // optional!
                if (indiRec != null) {
                    indiRec.AddMultimedia(mediaRec);
                }

                return true;
            }

            return false;
        }

        public void SendMail()
        {
            if (fView.CheckModified()) {
                string fileName = Path.GetFileName(fContext.FileName);
                SysUtils.SendMail("", fileName, "?", fContext.FileName);
            }
        }

        public void ShowMap()
        {
            BaseController.ShowMap(fView);
        }

        public async void ShowChronicle()
        {
            try {
                using (var dlg = AppHost.Container.Resolve<IChronicleWin>(fView)) {
                    await AppHost.Instance.ShowModalAsync(dlg, fView, false);
                }
            } catch (Exception ex) {
                Logger.WriteError("BaseWinController.ShowChronicle()", ex);
            }
        }

        public async void ShowOrganizer()
        {
            try {
                using (var dlg = AppHost.Container.Resolve<IOrganizerWin>(fView)) {
                    await AppHost.Instance.ShowModalAsync(dlg, fView, false);
                }
            } catch (Exception ex) {
                Logger.WriteError("BaseWinController.ShowOrganizer()", ex);
            }
        }

        public async void ShowRelationshipCalculator()
        {
            try {
                using (var dlg = AppHost.Container.Resolve<IRelationshipCalculatorDlg>(fView)) {
                    await AppHost.Instance.ShowModalAsync(dlg, fView, false);
                }
            } catch (Exception ex) {
                Logger.WriteError("BaseWinController.ShowRelationshipCalculator()", ex);
            }
        }

        public void ShowSlideshow()
        {
            try {
                var win = AppHost.Container.Resolve<ISlideshowWin>(fView);
                AppHost.Instance.ShowWindow(win);
            } catch (Exception ex) {
                Logger.WriteError("BaseWinController.ShowSlideshow()", ex);
            }
        }

        public void ShowStats()
        {
            try {
                List<GDMRecord> selectedRecords = GetContentList(GDMRecordType.rtIndividual);

                var win = AppHost.Container.Resolve<IStatisticsWin>(fView, selectedRecords);
                AppHost.Instance.ShowWindow(win);
            } catch (Exception ex) {
                Logger.WriteError("BaseWinController.ShowStats()", ex);
            }
        }

        public void GeneratePedigree(PedigreeType type)
        {
            try {
                var selPerson = GetSelectedPerson();
                if (selPerson == null) {
                    AppHost.StdDialogs.ShowError(LangMan.LS(LSID.NotSelectedPerson));
                    return;
                }

                if (BaseController.DetectCycle(fContext.Tree, selPerson)) return;

                using (var p = new PedigreeExporter(fView, selPerson)) {
                    p.Options = AppHost.Options;
                    p.Type = type;
                    p.Generate(true);
                }
            } catch (Exception ex) {
                Logger.WriteError("BaseWinController.GeneratePedigree()", ex);
            }
        }

        private GDMIndividualRecord GetSelectedPersonVar()
        {
            var selRec = GetSelectedRecordEx();

            if (selRec is GDMFamilyRecord famRec) {
                var tree = fContext.Tree;

                selRec = tree.GetPtrValue(famRec.Husband);
                if (selRec == null) {
                    selRec = tree.GetPtrValue(famRec.Wife);
                }
            }

            return selRec as GDMIndividualRecord;
        }

        public void ShowTreeChart(TreeChartKind chartKind)
        {
            BaseController.ShowTreeChart(fView, GetSelectedPersonVar(), chartKind);
        }

        public void SendLog()
        {
            SysUtils.SendMail(GKData.APP_MAIL, "GEDKeeper: feedback", "This automatic notification of error.", AppHost.GetLogFilename());
        }

        public void ShowLog()
        {
            GKUtils.LoadExtFile(AppHost.GetLogFilename());
        }

        public async Task ShowAbout()
        {
            try {
                using (var dlg = AppHost.Container.Resolve<IAboutDlg>()) {
                    await AppHost.Instance.ShowModalAsync(dlg, fView, false);
                }
            } catch (Exception ex) {
                Logger.WriteError("BaseWinController.ShowAbout()", ex);
            }
        }

        private static void Plugin_Click(IMenuItem sender)
        {
            if (sender != null && sender.Tag is IPlugin plugin)
                plugin.Execute();
        }

        public void UpdatePluginsItems()
        {
            try {
                var miPlugins = GetControl<IMenuItem>("miPlugins");
                var miReports = GetControl<IMenuItem>("miReports");

                miPlugins.ClearItems();
                miReports.ClearItems();

                AppHost.Instance.ActiveWidgets.Clear();

                int num = AppHost.Plugins.Count;
                for (int i = 0; i < num; i++) {
                    var plugin = AppHost.Plugins[i];

                    if (plugin is IDialogReplacement || plugin.Category == PluginCategory.DialogReplacement || plugin.Category == PluginCategory.Background) {
                        continue;
                    }

                    IMenuItem ownerItem = (plugin.Category == PluginCategory.Report) ? miReports : miPlugins;
                    IImage pluginIcon = PluginsMan.GetThemedPluginIcon(plugin);
                    IMenuItem mi = ownerItem.AddItem(plugin.DisplayName, plugin, pluginIcon, Plugin_Click);

                    var widget = plugin as IWidgetPlugin;
                    if (widget != null) {
                        var widInfo = new WidgetInfo(widget, mi);
                        AppHost.Instance.ActiveWidgets.Add(widInfo);
                        widget.WidgetInit(AppHost.Instance);
                    }
                }

                miReports.Enabled = (miReports.SubItems.Count > 0);
                miPlugins.Enabled = (miPlugins.SubItems.Count > 0);
            } catch (Exception ex) {
                Logger.WriteError("BaseWinController.UpdatePluginsItems()", ex);
            }
        }

        public void UpdatePluginItemsTheme()
        {
            try {
                var miPlugins = GetControl<IMenuItem>("miPlugins");
                var miReports = GetControl<IMenuItem>("miReports");

                for (int i = 0; i < miReports.SubItems.Count; i++) {
                    IMenuItem mi = miReports.SubItems[i];
                    mi.Glyph = PluginsMan.GetThemedPluginIcon(mi.Tag as IPlugin);
                }

                for (int i = 0; i < miPlugins.SubItems.Count; i++) {
                    IMenuItem mi = miPlugins.SubItems[i];
                    mi.Glyph = PluginsMan.GetThemedPluginIcon(mi.Tag as IPlugin);
                }
            } catch (Exception ex) {
                Logger.WriteError("BaseWinController.UpdatePluginItemsTheme()", ex);
            }
        }

        public void FindAndReplace()
        {
            try {
                if (AppHost.Instance.HasFeatureSupport(Feature.Mobile)) {
                    throw new NotImplementedException();
                }

                var win = AppHost.Container.Resolve<IFARDlg>(fView);
                AppHost.Instance.ShowWindow(win);
            } catch (Exception ex) {
                Logger.WriteError("BaseWinController.FindAndReplace()", ex);
            }
        }

        public void ShowPartialView()
        {
            try {
                if (AppHost.Instance.HasFeatureSupport(Feature.Mobile)) {
                    throw new NotImplementedException();
                }

                var recType = GetSelectedRecordType();
                var listMan = GetRecordsListManByType(recType);

                var win = AppHost.Container.Resolve<IPartialView>(fView, recType, listMan.Filter);
                AppHost.Instance.ShowWindow(win);
            } catch (Exception ex) {
                Logger.WriteError("BaseWinController.ShowPartialView()", ex);
            }
        }

        #endregion
    }
}
