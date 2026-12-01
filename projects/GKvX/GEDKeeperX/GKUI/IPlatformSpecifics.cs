/*
 *  GEDKeeper, the personal genealogical database editor.
 *  Copyright (C) 2009-2026 by Sergey V. Zhdanovskih.
 *
 *  Licensed under the GNU General Public License (GPL) v3.
 *  See LICENSE file in the project root for full license information.
 */

namespace GKUI
{
    public interface IPlatformSpecifics
    {
        void CloseApplication();
        string GetExternalStorageDirectory();

        /// <summary>
        /// Android 11+: 'all files access' (MANAGE_EXTERNAL_STORAGE) is granted.
        /// Without it the system file picker copies a picked file into the app
        /// cache, making a paired media archive near it unreachable.
        /// </summary>
        bool HasAllFilesAccess { get; }

        void ShowAllFilesAccessSettings();
    }
}
