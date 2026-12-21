/*
 *  GEDKeeper, the personal genealogical database editor.
 *  Copyright (C) 2009-2026 by Sergey V. Zhdanovskih.
 *
 *  Licensed under the GNU General Public License (GPL) v3.
 *  See LICENSE file in the project root for full license information.
 */

using GKCore.Charts;
using GKCore.Design;
using GKCore.Design.Controls;
using GKCore.Locales;
using GKCore.Options;

namespace GKCore.Controllers
{
    /// <summary>
    /// Page controller of the options dialog (trees album; the Reports section).
    /// The page exists in all the variants (GKv3/GKv2/GKvX).
    /// </summary>
    public sealed class TreesAlbumPageController : OptionsPageController
    {
        #region Design components
#pragma warning disable CS0649, IDE0044, CS0169
        private ICheckBox _chkPackFragments;
        private INumericBox _numGensMin;
        private ILabel _lblGensMin;
        private ILabel _lblBorders;
        private IComboBox _cmbBorders;
#pragma warning restore CS0649, IDE0044, CS0169
        #endregion

        public TreesAlbumPageController(IControlHost view, GlobalOptions options) : base(view, options)
        {
        }

        protected override void OnInitialize()
        {
            if (!IsTerm) {
                _cmbBorders.ReadOnly = true;
            }
        }

        public override void SetLocale()
        {
            GetControl<ITabPage>("pageTreesAlbum").Text = LangMan.LS(LSID.TreesAlbum);

            _chkPackFragments.Text = LangMan.LS(LSID.PackFragments);
            _lblGensMin.Text = LangMan.LS(LSID.FragmentMinGenerations);
            _lblBorders.Text = LangMan.LS(LSID.FragmentBorders);
        }

        public override void UpdateView()
        {
            _chkPackFragments.Checked = fOptions.TreesAlbumOptions.PackFragments;
            _numGensMin.Value = fOptions.TreesAlbumOptions.GensMin;

            var cmbBorders = _cmbBorders;
            cmbBorders.Clear();
            for (GfxBorderStyle itm = GfxBorderStyle.None; itm <= GfxBorderStyle.Last; itm++) {
                cmbBorders.AddItem(LangMan.LS(BorderPainter.StyleNames[(int)itm]), itm);
            }
            cmbBorders.SetSelectedTag(fOptions.TreesAlbumOptions.BorderStyle);
        }

        public override void AcceptChanges()
        {
            fOptions.TreesAlbumOptions.PackFragments = _chkPackFragments.Checked;
            fOptions.TreesAlbumOptions.GensMin = (int)_numGensMin.Value;
            fOptions.TreesAlbumOptions.BorderStyle = _cmbBorders.GetSelectedTag<GfxBorderStyle>();
        }

        public override void ResetDefaults()
        {
            fOptions.TreesAlbumOptions.ResetDefaults();
            UpdateView();
        }
    }
}
