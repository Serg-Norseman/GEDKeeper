/*
 *  GEDKeeper, the personal genealogical database editor.
 *  Copyright (C) 2009-2026 by Sergey V. Zhdanovskih.
 *
 *  Licensed under the GNU General Public License (GPL) v3.
 *  See LICENSE file in the project root for full license information.
 */

using System;
using BSLib;
using GKCore.Charts;

namespace GKCore.Options
{
    /// <summary>
    /// Options of the trees album (the PDF export of the patriarch trees fragments).
    /// </summary>
    public sealed class TreesAlbumOptions : IOptions
    {
        /// <summary>
        /// Pack the fragments of trees, placing several of them on one page.
        /// </summary>
        public bool PackFragments;

        /// <summary>
        /// The minimum number of generations of descendants for a person to
        /// become the root (the starting point) of a separate fragment
        /// (the `gensMin` argument of PatriarchsMan.GetPatriarchsList).
        /// The human-readable name is not yet chosen, the option name is
        /// displayed in the UI as a placeholder.
        /// </summary>
        public int GensMin;

        /// <summary>
        /// The style of the border frame drawn around each fragment
        /// on the album pages (the same styles as the borders of
        /// the tree charts themselves).
        /// </summary>
        public GfxBorderStyle BorderStyle;

        public TreesAlbumOptions()
        {
            ResetDefaults();
        }

        public void Assign(IOptions source)
        {
            TreesAlbumOptions srcOptions = source as TreesAlbumOptions;
            if (srcOptions == null) return;

            PackFragments = srcOptions.PackFragments;
            GensMin = srcOptions.GensMin;
            BorderStyle = srcOptions.BorderStyle;
        }

        public void ResetDefaults()
        {
            PackFragments = true;
            GensMin = 2;
            BorderStyle = GfxBorderStyle.None;
        }

        public void LoadFromFile(IniFile iniFile)
        {
            if (iniFile == null)
                throw new ArgumentNullException(nameof(iniFile));

            try {
                PackFragments = iniFile.ReadBool("TreesAlbum", "PackFragments", true);
                GensMin = iniFile.ReadInteger("TreesAlbum", "GensMin", 2);
                BorderStyle = (GfxBorderStyle)iniFile.ReadInteger("TreesAlbum", "BorderStyle", 0);
            } catch (Exception) {
                throw new Exception("Error loading TreesAlbumOptions");
            }
        }

        public void SaveToFile(IniFile iniFile)
        {
            if (iniFile == null)
                throw new ArgumentNullException(nameof(iniFile));

            iniFile.WriteBool("TreesAlbum", "PackFragments", PackFragments);
            iniFile.WriteInteger("TreesAlbum", "GensMin", GensMin);
            iniFile.WriteInteger("TreesAlbum", "BorderStyle", (int)BorderStyle);
        }
    }
}
