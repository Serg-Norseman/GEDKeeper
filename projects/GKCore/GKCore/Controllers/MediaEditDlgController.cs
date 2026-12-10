/*
 *  GEDKeeper, the personal genealogical database editor.
 *  Copyright (C) 2009-2026 by Sergey V. Zhdanovskih.
 *
 *  Licensed under the GNU General Public License (GPL) v3.
 *  See LICENSE file in the project root for full license information.
 */

using System;
using System.IO;
using System.Threading.Tasks;
using BSLib;
using GDModel;
using GKCore.Design;
using GKCore.Design.Controls;
using GKCore.Design.Views;
using GKCore.Lists;
using GKCore.Locales;
using GKCore.Media;
using GKCore.Options;
using GKUI.Themes;

namespace GKCore.Controllers
{
    /// <summary>
    /// 
    /// </summary>
    public sealed class MediaEditDlgController : DialogController<IMediaEditDlg>
    {
        #region Design components
#pragma warning disable CS0649, IDE0044
        private IButton _btnAccept;
        private IButton _btnCancel;
        private IButton _btnView;
        private IButton _btnFileSelect;
        private ITabPage _pageNotes;
        private ITabPage _pageSources;
        private ITabPage _pageCommon;
        private ITabPage _pageFiles;
        private ITabPage _pageUserRefs;
        private ILabel _lblName;
        private ITextBox _txtName;
        private ILabel _lblType;
        private IComboBox _cmbMediaType;
        private ILabel _lblStoreType;
        private IComboBox _cmbStoreType;
        private ILabel _lblFile;
        private ITextBox _txtFile;
        private ISheetList _fFilesList;
        private ISheetList _fNotesList;
        private ISheetList _fSourcesList;
        private ISheetList _fUserRefList;
#pragma warning restore CS0649, IDE0044
        #endregion

        private GDMMultimediaRecord fMultimediaRecord;
        private bool fIsNew;

        public GDMMultimediaRecord MultimediaRecord
        {
            get { return fMultimediaRecord; }
            set {
                if (fMultimediaRecord != value) {
                    fMultimediaRecord = value;
                    UpdateView();
                }
            }
        }


        public MediaEditDlgController(IMediaEditDlg view) : base(view)
        {
        }

        public override void InitView(IBaseWindow baseWin)
        {
            base.InitView(baseWin);

            _cmbMediaType.ReadOnly = true;
            _cmbStoreType.ReadOnly = true;

            for (GDMMediaType mt = GDMMediaType.mtUnknown; mt <= GDMMediaType.mtLast; mt++) {
                _cmbMediaType.Add(LangMan.LS(GKData.MediaTypes[(int)mt]));
            }

            _txtName.Activate();

            _fFilesList.ListModel = new MediaFilesListModel(fView, baseWin, fLocalUndoman);
            _fNotesList.ListModel = new NoteLinksListModel(fView, baseWin, fLocalUndoman);
            _fSourcesList.ListModel = new SourceCitationsListModel(fView, baseWin, fLocalUndoman);
            _fUserRefList.ListModel = new URefsListModel(fView, baseWin, fLocalUndoman);

            _fFilesList.OnModify += ModifyFilesSheet;
        }

        public override void DoneView()
        {
            _fFilesList.ListModel.SaveSettings();
            _fNotesList.ListModel.SaveSettings();
            _fSourcesList.ListModel.SaveSettings();
            _fUserRefList.ListModel.SaveSettings();
        }

        private void ModifyFilesSheet(object sender, ModifyEventArgs eArgs)
        {
            UpdateControls();
        }

        public override bool Accept()
        {
            try {
                GDMFileReferenceWithTitle fileRef = fMultimediaRecord.FileReferences[0];

                if (fIsNew) {
                    MediaStoreType gst = _cmbStoreType.GetSelectedTag<MediaStoreType>();

                    if ((gst == MediaStoreType.mstArchive) && !fBase.Context.CheckBasePath()) {
                        return false;
                    }

                    string fileName = _txtFile.Text;
                    if (string.IsNullOrEmpty(fileName) || (gst != MediaStoreType.mstURL && !File.Exists(fileName))) {
                        AppHost.StdDialogs.ShowError(LangMan.LS(LSID.InvalidFileName));
                        return false;
                    }

                    bool result = fBase.Context.MediaSave(fileRef, fileName, gst);

                    if (!result) {
                        return false;
                    }
                }

                fileRef.MediaType = (GDMMediaType)_cmbMediaType.SelectedIndex;
                fileRef.Title = _txtName.Text;

                UpdateControls();

                fLocalUndoman.Commit();
                fBase.NotifyRecord(fMultimediaRecord, RecordAction.raEdit);

                return true;
            } catch (Exception ex) {
                Logger.WriteError("MediaEditDlgController.Accept()", ex);
                return false;
            }
        }

        public override void UpdateView()
        {
            _fFilesList.ListModel.DataOwner = fMultimediaRecord;
            _fNotesList.ListModel.DataOwner = fMultimediaRecord;
            _fSourcesList.ListModel.DataOwner = fMultimediaRecord;
            _fUserRefList.ListModel.DataOwner = fMultimediaRecord;

            UpdateControls();
        }

        private void UpdateControls()
        {
            GDMFileReferenceWithTitle fileRef = fMultimediaRecord.FileReferences[0];

            fIsNew = (fileRef.StringValue == "");

            _txtName.Text = fileRef.Title;
            _cmbMediaType.SelectedIndex = (int)fileRef.MediaType;
            _txtFile.Text = fileRef.StringValue;

            MediaStoreType storeType;

            if (fIsNew) {
                if (GlobalOptions.Instance.DisableNonStdFeatures) {
                    storeType = MediaStoreType.mstReference;
                    RefreshStoreTypes(true, false, false, storeType);
                } else {
                    storeType = GlobalOptions.Instance.Multimedia.MediaStoreDefault;
                    RefreshStoreTypes(GlobalOptions.Instance.Multimedia.AllowMediaStoreReferences, true,
                                      GlobalOptions.Instance.Multimedia.AllowMediaStoreRelativeReferences,
                                      storeType);
                }
            } else {
                storeType = MediaStore.GetStoreType(fileRef.StringValue);
                RefreshStoreTypes((storeType == MediaStoreType.mstReference),
                                  (storeType == MediaStoreType.mstArchive),
                                  (storeType == MediaStoreType.mstRelativeReference),
                                  storeType);
            }

            UpdateFileStore(fIsNew, storeType);
        }

        private void UpdateFileStore(bool isNew, MediaStoreType storeType)
        {
            _btnFileSelect.Enabled = isNew && (storeType != MediaStoreType.mstURL);

            _txtFile.Enabled = isNew && (storeType == MediaStoreType.mstURL);
            _txtFile.ReadOnly = !_txtFile.Enabled;

            _cmbStoreType.Enabled = isNew;
        }

        private void RefreshStoreTypes(bool allowAbsRef, bool allowArc, bool allowRelRef, MediaStoreType selectType)
        {
            bool disNoStd = GlobalOptions.Instance.DisableNonStdFeatures;

            _cmbStoreType.Clear();

            if (allowAbsRef) {
                _cmbStoreType.AddItem(LangMan.LS(GKData.GKStoreTypes[(int)MediaStoreType.mstReference].Name), MediaStoreType.mstReference);
            }

            if (allowRelRef) {
                _cmbStoreType.AddItem(LangMan.LS(GKData.GKStoreTypes[(int)MediaStoreType.mstRelativeReference].Name), MediaStoreType.mstRelativeReference);
            }

            if (allowArc) {
                _cmbStoreType.AddItem(LangMan.LS(GKData.GKStoreTypes[(int)MediaStoreType.mstArchive].Name), MediaStoreType.mstArchive);
            }

            if (!disNoStd) {
                _cmbStoreType.AddItem(LangMan.LS(GKData.GKStoreTypes[(int)MediaStoreType.mstURL].Name), MediaStoreType.mstURL);
            }

            _cmbStoreType.SetSelectedTag(selectType);
        }

        public async Task SelectFile()
        {
            string fileName = await AppHost.StdDialogs.GetOpenFile("", "", LangMan.LS(LSID.AllFilter), 1, "");
            if (string.IsNullOrEmpty(fileName)) return;

            if (GlobalOptions.Instance.Multimedia.RemovableMediaWarning && FileHelper.IsRemovableDrive(fileName)) {
                var res = await AppHost.StdDialogs.ShowQuestion(LangMan.LS(LSID.RemovableMediaWarningMessage));
                if (!res) {
                    return;
                }
            }

            var storeType = _cmbStoreType.GetSelectedTag<MediaStoreType>();
            _txtFile.Text = fileName;
            bool canArc = GKUtils.FileCanBeArchived(fileName);
            RefreshStoreTypes(GlobalOptions.Instance.Multimedia.AllowMediaStoreReferences, canArc,
                              GlobalOptions.Instance.Multimedia.AllowMediaStoreRelativeReferences,
                              storeType);
            _cmbStoreType.Enabled = true;
        }

        public void ChangeStoreType()
        {
            MediaStoreType storeType = _cmbStoreType.GetSelectedTag<MediaStoreType>();
            UpdateFileStore(true, storeType);
        }

        public void View()
        {
            if (fIsNew) {
                Accept();
            }

            // Always a zero file
            fBase.ShowMedia(fMultimediaRecord, 0, true);
        }

        public override void SetLocale()
        {
            fView.SetTitle(LangMan.LS(LSID.RPMultimedia));

            _btnAccept.Text = LangMan.LS(LSID.DlgAccept);
            _btnCancel.Text = LangMan.LS(LSID.DlgCancel);
            _pageCommon.Text = LangMan.LS(LSID.Common);
            _pageFiles.Text = LangMan.LS(LSID.MediaFiles);
            _pageNotes.Text = LangMan.LS(LSID.RPNotes);
            _pageSources.Text = LangMan.LS(LSID.RPSources);
            _pageUserRefs.Text = LangMan.LS(LSID.UserRefs);
            _lblName.Text = LangMan.LS(LSID.Title);
            _lblType.Text = LangMan.LS(LSID.Type);
            _lblStoreType.Text = LangMan.LS(LSID.StoreType);
            _lblFile.Text = LangMan.LS(LSID.File);
            _btnView.Text = LangMan.LS(LSID.View) + @"...";
        }

        public override void ApplyTheme()
        {
            if (!AppHost.Instance.HasFeatureSupport(Feature.Themes)) return;

            _btnAccept.Glyph = AppHost.ThemeManager.GetThemeImage(ThemeElement.Glyph_Accept);
            _btnCancel.Glyph = AppHost.ThemeManager.GetThemeImage(ThemeElement.Glyph_Cancel);
        }
    }
}
