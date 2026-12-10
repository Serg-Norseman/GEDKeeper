/*
 *  GEDKeeper, the personal genealogical database editor.
 *  Copyright (C) 2009-2026 by Sergey V. Zhdanovskih.
 *
 *  Licensed under the GNU General Public License (GPL) v3.
 *  See LICENSE file in the project root for full license information.
 */

using System;
using BSLib;
using GKCore.Media;

namespace GKCore.Options
{
    /// <summary>
    /// Options of multimedia. The INI section is «Common» and the keys are kept
    /// unchanged for compatibility with the user configs.
    /// </summary>
    public sealed class MultimediaOptions : IOptions
    {
        /// <summary>
        /// Warn when adding a multimedia file from a removable drive.
        /// </summary>
        public bool RemovableMediaWarning;

        /// <summary>
        /// Use the embedded media player.
        /// </summary>
        public bool EmbeddedMediaPlayer;

        /// <summary>
        /// Allow direct file references for the multimedia.
        /// </summary>
        public bool AllowMediaStoreReferences;

        /// <summary>
        /// Allow relative references for the multimedia store
        /// (only when AllowMediaStoreReferences is true).
        /// </summary>
        public bool AllowMediaStoreRelativeReferences;

        /// <summary>
        /// The default storage type for new multimedia references.
        /// </summary>
        public MediaStoreType MediaStoreDefault;

        /// <summary>
        /// Allow to delete a multimedia file from the storage (archive).
        /// </summary>
        public bool AllowDeleteMediaFileFromStgArc;

        /// <summary>
        /// Allow to delete a multimedia file from the references.
        /// </summary>
        public bool AllowDeleteMediaFileFromRefs;

        /// <summary>
        /// Delete a multimedia file without confirmation.
        /// </summary>
        public bool DeleteMediaFileWithoutConfirm;

        /// <summary>
        /// Highlight the rows of the inaccessible multimedia files.
        /// </summary>
        public bool HighlightInaccessibleFiles;

        /// <summary>
        /// The interval of the image switching in the slideshow, in seconds.
        /// </summary>
        public int SlideshowInterval;

        public MultimediaOptions()
        {
            ResetDefaults();
        }

        public void Assign(IOptions source)
        {
            MultimediaOptions srcOptions = source as MultimediaOptions;
            if (srcOptions == null) return;

            RemovableMediaWarning = srcOptions.RemovableMediaWarning;
            EmbeddedMediaPlayer = srcOptions.EmbeddedMediaPlayer;
            AllowMediaStoreReferences = srcOptions.AllowMediaStoreReferences;
            AllowMediaStoreRelativeReferences = srcOptions.AllowMediaStoreRelativeReferences;
            MediaStoreDefault = srcOptions.MediaStoreDefault;
            AllowDeleteMediaFileFromStgArc = srcOptions.AllowDeleteMediaFileFromStgArc;
            AllowDeleteMediaFileFromRefs = srcOptions.AllowDeleteMediaFileFromRefs;
            DeleteMediaFileWithoutConfirm = srcOptions.DeleteMediaFileWithoutConfirm;
            HighlightInaccessibleFiles = srcOptions.HighlightInaccessibleFiles;
            SlideshowInterval = srcOptions.SlideshowInterval;
        }

        public void ResetDefaults()
        {
            RemovableMediaWarning = true;
            EmbeddedMediaPlayer = true;
            AllowMediaStoreReferences = false;
            AllowMediaStoreRelativeReferences = true;
            MediaStoreDefault = 0;
            AllowDeleteMediaFileFromStgArc = true;
            AllowDeleteMediaFileFromRefs = false;
            DeleteMediaFileWithoutConfirm = false;
            HighlightInaccessibleFiles = false;
            SlideshowInterval = 1;
        }

        public void LoadFromFile(IniFile iniFile)
        {
            if (iniFile == null)
                throw new ArgumentNullException(nameof(iniFile));

            try {
                RemovableMediaWarning = iniFile.ReadBool("Common", "RemovableMediaWarning", true);
                EmbeddedMediaPlayer = iniFile.ReadBool("Common", "EmbeddedMediaPlayer", true);
                AllowMediaStoreReferences = iniFile.ReadBool("Common", "AllowMediaStoreReferences", false);
                AllowMediaStoreRelativeReferences = iniFile.ReadBool("Common", "AllowMediaStoreRelativeReferences", true);
                MediaStoreDefault = (MediaStoreType)iniFile.ReadInteger("Common", "MediaStoreDefault", 0);
                AllowDeleteMediaFileFromStgArc = iniFile.ReadBool("Common", "AllowDeleteMediaFileFromStgArc", true);
                AllowDeleteMediaFileFromRefs = iniFile.ReadBool("Common", "AllowDeleteMediaFileFromRefs", false);
                DeleteMediaFileWithoutConfirm = iniFile.ReadBool("Common", "DeleteMediaFileWithoutConfirm", false);
                HighlightInaccessibleFiles = iniFile.ReadBool("Common", "HighlightInaccessibleFiles", false);
                SlideshowInterval = iniFile.ReadInteger("Common", "SlideshowInterval", 1);
            } catch (Exception) {
                throw new Exception("Error loading MultimediaOptions");
            }
        }

        public void SaveToFile(IniFile iniFile)
        {
            if (iniFile == null)
                throw new ArgumentNullException(nameof(iniFile));

            iniFile.WriteBool("Common", "RemovableMediaWarning", RemovableMediaWarning);
            iniFile.WriteBool("Common", "EmbeddedMediaPlayer", EmbeddedMediaPlayer);
            iniFile.WriteBool("Common", "AllowMediaStoreReferences", AllowMediaStoreReferences);
            iniFile.WriteBool("Common", "AllowMediaStoreRelativeReferences", AllowMediaStoreRelativeReferences);
            iniFile.WriteInteger("Common", "MediaStoreDefault", (int)MediaStoreDefault);
            iniFile.WriteBool("Common", "AllowDeleteMediaFileFromStgArc", AllowDeleteMediaFileFromStgArc);
            iniFile.WriteBool("Common", "AllowDeleteMediaFileFromRefs", AllowDeleteMediaFileFromRefs);
            iniFile.WriteBool("Common", "DeleteMediaFileWithoutConfirm", DeleteMediaFileWithoutConfirm);
            iniFile.WriteBool("Common", "HighlightInaccessibleFiles", HighlightInaccessibleFiles);
            iniFile.WriteInteger("Common", "SlideshowInterval", SlideshowInterval);
        }
    }
}
