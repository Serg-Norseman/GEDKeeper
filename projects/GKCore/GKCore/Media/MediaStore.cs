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
using GKCore.Locales;
using GKCore.Options;

namespace GKCore.Media
{
    /// <summary>
    /// Absolute URI format: file:///file_path
    /// Unix/Linux Absolute URI: file:///etc/fstab
    /// MacOS Absolute URI: file:///var/log/system.log
    /// Windows Absolute URI: file:///c:/WINDOWS/clock.avi
    ///
    /// Relative URI format: 'file:file_path' - RFC 3986, path-rootless definition (https://www.rfc-editor.org/rfc/rfc3986)
    /// </summary>
    public abstract class MediaStore
    {
        protected readonly BaseContext fBaseContext;

        public abstract MediaStoreType StoreType { get; }
        public string FileName { get; private set; }


        protected MediaStore(BaseContext baseContext)
        {
            fBaseContext = baseContext;
            FileName = string.Empty;
        }

        protected MediaStore(BaseContext baseContext, string fileName)
        {
            fBaseContext = baseContext;
            FileName = fileName;
        }


        public static MediaStoreType GetStoreType(string fileReference)
        {
            if (fileReference == null)
                throw new ArgumentNullException(nameof(fileReference));

            MediaStoreType result = MediaStoreType.mstReference;
            for (int i = 1; i < GKData.GKStoreTypes.Length; i++) {
                if (fileReference.StartsWith(GKData.GKStoreTypes[i].Sign, StringComparison.Ordinal)) {
                    result = (MediaStoreType)i;
                    break;
                }
            }
            return result;
        }

        public static MediaStore GetMediaStore(BaseContext baseContext, string fileReference)
        {
            if (string.IsNullOrEmpty(fileReference))
                throw new ArgumentNullException(nameof(fileReference));

            string fileName = fileReference;
            MediaStoreType storeType = GetStoreType(fileName);

            if (storeType != MediaStoreType.mstReference && storeType != MediaStoreType.mstURL) {
                fileName = fileName.Remove(0, 4);
            }

            switch (storeType) {
                case MediaStoreType.mstReference:
                    // TODO: check for absolute/relative path and redirection to archive
                    // for relative paths from third-party programs (without prefix) is required
                    if (baseContext.IsGEDZIP()) {
                        return new ArchiveMediaStore(baseContext, fileName);
                    } else {
                        return new AbsolutePathMediaStore(baseContext, fileName);
                    }

                case MediaStoreType.mstRelativeReference:
                    return new RelativePathMediaStore(baseContext, fileName);

                case MediaStoreType.mstArchive:
                    return new ArchiveMediaStore(baseContext, fileName);

                case MediaStoreType.mstURL:
                    return new URLMediaStore(baseContext, fileName);

                default:
                    throw new NotSupportedException();
            }
        }

        public static MediaStore CreateMediaStore(BaseContext baseContext, MediaStoreType storeType)
        {
            switch (storeType) {
                case MediaStoreType.mstReference:
                    return new AbsolutePathMediaStore(baseContext);

                case MediaStoreType.mstRelativeReference:
                    return new RelativePathMediaStore(baseContext);

                case MediaStoreType.mstArchive:
                    return new ArchiveMediaStore(baseContext);

                case MediaStoreType.mstURL:
                    return new URLMediaStore(baseContext);

                default:
                    throw new NotSupportedException();
            }
        }


        public abstract MediaStoreStatus VerifyMediaFile(out string displayFileName);

        protected abstract Stream LoadMediaStream(bool throwException);

        public Stream MediaLoad(bool throwException)
        {
            return LoadMediaStream(throwException);
        }

        protected abstract string LoadMediaFile();

        public string MediaLoad()
        {
            string fileName;

            try {
                var mst = this.StoreType;
                if (mst != MediaStoreType.mstURL && !VerifyMediaFileWM()) {
                    return string.Empty;
                }

                return LoadMediaFile();
            } catch (Exception ex) {
                Logger.WriteError("MediaStore.MediaLoad_fn()", ex);
                fileName = string.Empty;
            }

            return fileName;
        }

        public bool VerifyMediaFileWM()
        {
            MediaStoreStatus storeStatus = VerifyMediaFile(out string displayFileName);
            if (storeStatus != MediaStoreStatus.mssExists) {
                switch (storeStatus) {
                    case MediaStoreStatus.mssFileNotFound:
                        AppHost.StdDialogs.ShowError(LangMan.LS(LSID.FileNotFound, displayFileName));
                        break;

                    case MediaStoreStatus.mssStgNotFound:
                        AppHost.StdDialogs.ShowError(LangMan.LS(LSID.StgNotFound));
                        break;

                    case MediaStoreStatus.mssArcNotFound:
                        AppHost.StdDialogs.ShowError(LangMan.LS(LSID.ArcNotFound));
                        break;

                    case MediaStoreStatus.mssBadData:
                        break;
                }
                return false;
            }
            return true;
        }

        public bool MediaSave(string fileName, out string refPath)
        {
            string storeFile = Path.GetFileName(fileName);
            string storePath = GKUtils.GetStoreFolder(GKUtils.GetMultimediaKind(GDMFileReference.RecognizeFormat(fileName)));

            refPath = string.Empty;
            string targetFile = string.Empty;
            string refPrefix = GKData.GKStoreTypes[(int)StoreType].Sign;

            // set paths and links
            switch (StoreType) {
                case MediaStoreType.mstReference:
                    refPath = fileName;
                    break;

                case MediaStoreType.mstRelativeReference:
                    targetFile = fBaseContext.GetTreeRelativePath(fileName);
                    refPath = refPrefix + targetFile;
                    break;

                case MediaStoreType.mstArchive:
                    targetFile = storePath + storeFile;
                    refPath = refPrefix + targetFile;
                    break;

                case MediaStoreType.mstURL:
                    refPath = fileName;
                    break;
            }

            if (StoreType != MediaStoreType.mstURL) {
                refPath = FileHelper.NormalizeFilename(refPath);
            }

            // verify existence
            if (fBaseContext.MediaExists(refPath)) {
                AppHost.StdDialogs.ShowError(LangMan.LS(LSID.FileWithSameNameAlreadyExists));
                return false;
            }

            // save a copy to archive or storage
            bool result = SaveCopy(fileName, targetFile);
            return result;
        }

        protected virtual bool SaveCopy(string sourceFileName, string targetFileName)
        {
            return true;
        }

        protected abstract void DeleteFile();

        public async Task<bool> MediaDelete()
        {
            try {
                MediaStoreStatus storeStatus = VerifyMediaFile(out string displayFileName);
                bool result = false;

                switch (storeStatus) {
                    case MediaStoreStatus.mssExists: {
                            if (this.StoreType == MediaStoreType.mstArchive) {
                                if (!GlobalOptions.Instance.Multimedia.AllowDeleteMediaFileFromStgArc) {
                                    return true;
                                }
                            }

                            if (this.StoreType == MediaStoreType.mstReference || this.StoreType == MediaStoreType.mstRelativeReference) {
                                if (!GlobalOptions.Instance.Multimedia.AllowDeleteMediaFileFromRefs) {
                                    return true;
                                }
                            }

                            if (!GlobalOptions.Instance.Multimedia.DeleteMediaFileWithoutConfirm) {
                                string msg = string.Format(LangMan.LS(LSID.MediaFileDeleteQuery));
                                var res = await AppHost.StdDialogs.ShowQuestion(msg);
                                if (!res) {
                                    return false;
                                }
                            }

                            DeleteFile();
                            result = true;
                        }
                        break;

                    case MediaStoreStatus.mssFileNotFound:
                        result = await AppHost.StdDialogs.ShowQuestion(LangMan.LS(LSID.ContinueQuestion, LangMan.LS(LSID.FileNotFound, displayFileName)));
                        break;

                    case MediaStoreStatus.mssStgNotFound:
                        result = await AppHost.StdDialogs.ShowQuestion(LangMan.LS(LSID.ContinueQuestion, LangMan.LS(LSID.StgNotFound)));
                        break;

                    case MediaStoreStatus.mssArcNotFound:
                        result = await AppHost.StdDialogs.ShowQuestion(LangMan.LS(LSID.ContinueQuestion, LangMan.LS(LSID.ArcNotFound)));
                        break;

                    case MediaStoreStatus.mssBadData:
                        // can be deleted
                        result = true;
                        break;
                }

                return result;
            } catch (Exception ex) {
                Logger.WriteError("MediaStore.MediaDelete()", ex);
                return false;
            }
        }
    }
}
