/*
 *  GEDKeeper, the personal genealogical database editor.
 *  Copyright (C) 2009-2026 by Sergey V. Zhdanovskih.
 *
 *  Licensed under the GNU General Public License (GPL) v3.
 *  See LICENSE file in the project root for full license information.
 */

#pragma warning disable IDE0060 // Remove unused parameter
#pragma warning disable CA1822 // Mark members as static

using System.Collections.Generic;
using System.Threading.Tasks;
using BSLib;
using GDModel;
using GKCore;
using GKCore.Design;
using GKCore.Filters;
using GKCore.Lists;
using GKCore.Utilities;
using NSubstitute;

namespace GKTests.Stubs
{
    internal class BaseWindowStub : WorkWindowStub, IBaseWindow
    {
        private static readonly IHost fHost = Substitute.For<IHost>();

        private readonly BaseContext fContext;
        private readonly GDMTree fTree;

        public BaseWindowStub(bool fill = true)
        {
            fContext = TestUtils.CreateContext(this);
            if (fill) {
                TestUtils.FillContext(fContext);
            }
            fTree = fContext.Tree;
        }

        public BaseWindowStub(BaseContext context)
        {
            fContext = context;
            fTree = fContext.Tree;
        }

        public BaseContext Context { get { return fContext; } }
        public NavigationStack<GDMRecord> Navman { get { return null; } }
        public IHost Host { get { return fHost; } }
        public bool Modified { get { return false; } set {} }
        public GDMTree Tree { get { return fTree; } }
        public ValuesCollection ValuesCollection { get { return null; } }

        public void AddRecord() { }
        public void ApplyFilter(GDMRecordType recType = GDMRecordType.rtNone) { }
        public void ChangeRecord(GDMRecord record) { }
        public void CheckAutosave() { }
        public bool CheckModified() { return false; }
        public void CreateNewFile() { }
        public void CriticalSave() { }
        public void DeleteRecord() { }
        public void DuplicateRecord() { }
        public void EditRecord() { }
        public bool IsUnknown() { return false; }
        public Task LoadFile(string fileName, bool readOnly = false, string restoreFile = null) { return Task.CompletedTask; }
        public void NotifyRecord(GDMRecord record, RecordAction action) { }
        public bool RecordIsFiltered(GDMRecord record) { return false; }
        public Task SaveFile(string fileName) { return Task.CompletedTask; }
        public void SaveFileEx(bool saveAs) { }
        public void SelectRecordByXRef(string xref, bool delayedTransition = false) { }
        public void Show() { }
        public void ShowMedia(string link, bool modal) { }
        public void ShowMedia(GDMMultimediaRecord mediaRec, int fileNum, bool modal) { }

        public List<GDMRecord> GetContentList(GDMRecordType recType) { return new List<GDMRecord>(); }
        public StringList GetRecordContent(GDMRecord record, RecordContentType contentType) { return new StringList(); }
        public string GetRecordName(GDMRecord record, bool signed) { return string.Empty; }
        public IRecordsListModel GetRecordsListManByType(GDMRecordType recType) { return null; }
        public GDMIndividualRecord GetSelectedPerson() { return null; }
        public GDMRecordType GetSelectedRecordType() { return GDMRecordType.rtIndividual; }
        public void RefreshLists(bool columnsChanged) { }
        public void RefreshRecordsView(GDMRecordType recType) { }
        public void ShowRecordsTab(GDMRecordType recType) { }
        public void UpdateControls(bool forceDeactivate, bool blockDependent = false) { }
        public void SetExternalFilter(ExternalFilterHandler filterHandler, 
                                      GDMRecordType recType = GDMRecordType.rtNone) { }
        public GDMRecord GetSelectedRecordEx() { return null; }
        public ExtRect GetActiveScreenWorkingArea() { return ExtRect.Empty; }
        public void UpdateMRU() { }
        public void UpdateChangedRecords(GDMRecord select = null) { }
    }
}
