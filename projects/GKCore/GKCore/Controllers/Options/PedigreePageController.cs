/*
 *  GEDKeeper, the personal genealogical database editor.
 *  Copyright (C) 2009-2026 by Sergey V. Zhdanovskih.
 *
 *  Licensed under the GNU General Public License (GPL) v3.
 *  See LICENSE file in the project root for full license information.
 */

using GKCore.Design;
using GKCore.Design.Controls;
using GKCore.Export;
using GKCore.Locales;
using GKCore.Options;

namespace GKCore.Controllers
{
    /// <summary>
    /// Page controller of the options dialog (pagePedigree).
    /// The control `chkSortEvents` exists only in GKv3 — it is string-kept.
    /// </summary>
    public sealed class PedigreePageController : OptionsPageController
    {
        #region Design components
#pragma warning disable CS0649, IDE0044

        private IGroupBox _grpPedigree;
        private IGroupBox _grpPedigreeFormat;
        private IRadioButton _radExcess;
        private IRadioButton _radCompact;
        private ICheckBox _chkAttributes;
        private ICheckBox _chkNotes;
        private ICheckBox _chkSources;
        private ICheckBox _chkSourcePages;
        private ICheckBox _chkSourceCitations;
        private ICheckBox _chkGenerations;
        private ICheckBox _chkPortraits;
        private ICheckBox _chkAssociations;
        private ILabel _lblAscendNumbering;
        private IComboBox _cmbAscendNumbering;
        private ILabel _lblDescendNumbering;
        private IComboBox _cmbDescendNumbering;

#pragma warning restore CS0649, IDE0044
        #endregion

        public PedigreePageController(IControlHost view, GlobalOptions options) : base(view, options)
        {
        }

        protected override void OnInitialize()
        {
            _cmbAscendNumbering.ReadOnly = true;
            _cmbDescendNumbering.ReadOnly = true;
        }

        public override void SetLocale()
        {
            _grpPedigree.Text = LangMan.LS(LSID.PedigreeGen);
            _chkAttributes.Text = LangMan.LS(LSID.IncludeAttributes);
            _chkNotes.Text = LangMan.LS(LSID.IncludeNotes);
            _chkSources.Text = LangMan.LS(LSID.IncludeSources);
            _chkSourcePages.Text = LangMan.LS(LSID.IncludeSourcePages);
            _chkSourceCitations.Text = LangMan.LS(LSID.IncludeSourceCitations);
            _chkGenerations.Text = LangMan.LS(LSID.IncludeGenerations);
            _chkPortraits.Text = LangMan.LS(LSID.IncludePortraits);
            _chkAssociations.Text = LangMan.LS(LSID.IncludeAssociations);

            if (AppHost.Instance.HasFeatureSupport(Feature.DesktopV3)) {
                GetControl<ICheckBox>("chkSortEvents").Text = LangMan.LS(LSID.SortEvents);
            }

            _grpPedigreeFormat.Text = LangMan.LS(LSID.PedigreeFormat);
            _radExcess.Text = LangMan.LS(LSID.PF1);
            _radCompact.Text = LangMan.LS(LSID.PF2);

            _lblAscendNumbering.Text = LangMan.LS(LSID.AscendNumbering);
            _lblDescendNumbering.Text = LangMan.LS(LSID.DescendNumbering);
        }

        private static void PrepareNumbCombo(IComboBox combo, PedigreeType pedigreeType, PedigreeNumbering curValue)
        {
            combo.Clear();
            for (PedigreeNumbering pn = PedigreeNumbering.Aboville; pn <= PedigreeNumbering.Sosa_Stradonitz; pn++) {
                var pnStr = PedigreeData.Numberings[(int)pn];
                if (pnStr.Type == pedigreeType) {
                    combo.AddItem(LangMan.LS(pnStr.Name), pn);
                }
            }
            combo.SetSelectedTag(curValue);
        }

        public override void UpdateView()
        {
            _chkAttributes.Checked = fOptions.PedigreeOptions.IncludeAttributes;
            _chkNotes.Checked = fOptions.PedigreeOptions.IncludeNotes;
            _chkSources.Checked = fOptions.PedigreeOptions.IncludeSources;
            _chkSourcePages.Checked = fOptions.PedigreeOptions.IncludeSourcePages;
            _chkSourceCitations.Checked = fOptions.PedigreeOptions.IncludeSourceCitations;
            _chkGenerations.Checked = fOptions.PedigreeOptions.IncludeGenerations;
            _chkPortraits.Checked = fOptions.PedigreeOptions.IncludePortraits;
            _chkAssociations.Checked = fOptions.PedigreeOptions.IncludeAssociations;

            if (AppHost.Instance.HasFeatureSupport(Feature.DesktopV3)) {
                GetControl<ICheckBox>("chkSortEvents").Checked = fOptions.PedigreeOptions.SortEvents;
            }

            switch (fOptions.PedigreeOptions.Format) {
                case PedigreeFormat.Excess:
                    _radExcess.Checked = true;
                    break;
                case PedigreeFormat.Compact:
                    _radCompact.Checked = true;
                    break;
            }

            PrepareNumbCombo(_cmbAscendNumbering, PedigreeType.Ascend, fOptions.PedigreeOptions.AscendNumbering);
            PrepareNumbCombo(_cmbDescendNumbering, PedigreeType.Descend, fOptions.PedigreeOptions.DescendNumbering);
        }

        public override void AcceptChanges()
        {
            fOptions.PedigreeOptions.IncludeAttributes = _chkAttributes.Checked;
            fOptions.PedigreeOptions.IncludeNotes = _chkNotes.Checked;
            fOptions.PedigreeOptions.IncludeSources = _chkSources.Checked;
            fOptions.PedigreeOptions.IncludeSourcePages = _chkSourcePages.Checked;
            fOptions.PedigreeOptions.IncludeSourceCitations = _chkSourceCitations.Checked;
            fOptions.PedigreeOptions.IncludeGenerations = _chkGenerations.Checked;
            fOptions.PedigreeOptions.IncludePortraits = _chkPortraits.Checked;
            fOptions.PedigreeOptions.IncludeAssociations = _chkAssociations.Checked;

            if (AppHost.Instance.HasFeatureSupport(Feature.DesktopV3)) {
                fOptions.PedigreeOptions.SortEvents = GetControl<ICheckBox>("chkSortEvents").Checked;
            }

            if (_radExcess.Checked) {
                fOptions.PedigreeOptions.Format = PedigreeFormat.Excess;
            } else if (_radCompact.Checked) {
                fOptions.PedigreeOptions.Format = PedigreeFormat.Compact;
            }

            fOptions.PedigreeOptions.AscendNumbering = _cmbAscendNumbering.GetSelectedTag<PedigreeNumbering>();
            fOptions.PedigreeOptions.DescendNumbering = _cmbDescendNumbering.GetSelectedTag<PedigreeNumbering>();
        }

        public override void ResetDefaults()
        {
            fOptions.PedigreeOptions.ResetDefaults();
            UpdateView();
        }
    }
}
