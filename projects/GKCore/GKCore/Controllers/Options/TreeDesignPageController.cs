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
    /// Page controller of the options dialog (pageTreeDesign).
    /// The label `lblChartFontTitle` is absent in GKvX — string-kept.
    /// </summary>
    public sealed class TreeDesignPageController : OptionsPageController
    {
        #region Design components
#pragma warning disable CS0649, IDE0044

        private ILabel _lblMaleColor;
        private ILabel _lblFemaleColor;
        private ILabel _lblUnkSexColor;
        private ILabel _lblUnHusbandColor;
        private ILabel _lblUnWifeColor;
        private ILabel _lblChartFont;
        private IGroupBox _grpSpacings;
        private ILabel _lblMargins;
        private INumericBox _numMargins;
        private ILabel _lblBranchDist;
        private INumericBox _numBranchDist;
        private ILabel _lblGenDist;
        private INumericBox _numGenDist;
        private ILabel _lblSpouseDist;
        private INumericBox _numSpouseDist;
        private ILabel _lblPadding;
        private INumericBox _numPadding;
        private ICheckBox _chkSeparateDepth;
        private ILabel _lblDefaultDepth;
        private INumericBox _numDefaultDepth;
        private ILabel _lblDefaultDepthAncestors;
        private INumericBox _numDefaultDepthAncestors;
        private ILabel _lblDefaultDepthDescendants;
        private INumericBox _numDefaultDepthDescendants;
        private ICheckBox _chkUseExtraControls;
        private ICheckBox _chkSaveScale;
        private ICheckBox _chkMiniMap;
        private ILabel _lblTextEffect;
        private IComboBox _cmbTextEffect;
        private IGroupBox _grpAtlas;
        private ILabel _lblPlacementGap;
        private INumericBox _numPlacementGap;
        private ILabel _lblFragmentLineColor;

#pragma warning restore CS0649, IDE0044
        #endregion

        public TreeDesignPageController(IControlHost view, GlobalOptions options) : base(view, options)
        {
        }

        protected override void OnInitialize()
        {
            if (!IsTerm) {
                _cmbTextEffect.ReadOnly = true;
            }
        }

        public override void SetLocale()
        {
            GetControl<ITabPage>("pageTreeDesign").Text = LangMan.LS(LSID.Decor);

            _lblMaleColor.Text = LangMan.LS(LSID.Man);
            _lblFemaleColor.Text = LangMan.LS(LSID.Woman);
            _lblUnkSexColor.Text = LangMan.LS(LSID.UnkSex);
            _lblUnHusbandColor.Text = LangMan.LS(LSID.UnHusband);
            _lblUnWifeColor.Text = LangMan.LS(LSID.UnWife);

            if (!IsTerm && !AppHost.Instance.HasFeatureSupport(Feature.Mobile)) {
                GetControl<ILabel>("lblChartFontTitle").Text = LangMan.LS(LSID.Font);
            }

            _grpSpacings.Text = LangMan.LS(LSID.Spacings);
            _lblMargins.Text = LangMan.LS(LSID.Margins);
            _lblBranchDist.Text = LangMan.LS(LSID.BranchDist);
            _lblGenDist.Text = LangMan.LS(LSID.GenDist);
            _lblSpouseDist.Text = LangMan.LS(LSID.SpouseDist);
            _lblPadding.Text = LangMan.LS(LSID.Padding);

            _chkSeparateDepth.Text = LangMan.LS(LSID.SeparateDepth);
            _lblDefaultDepth.Text = LangMan.LS(LSID.DefaultDepth);
            _lblDefaultDepthAncestors.Text = LangMan.LS(LSID.DefaultDepth) + ": " + LangMan.LS(LSID.Ancestors);
            _lblDefaultDepthDescendants.Text = LangMan.LS(LSID.DefaultDepth) + ": " + LangMan.LS(LSID.Descendants);

            if (!IsTerm) {
                _chkUseExtraControls.Text = LangMan.LS(LSID.UseExtraControls);
                _lblTextEffect.Text = LangMan.LS(LSID.TextEffect);
            }

            _chkSaveScale.Text = LangMan.LS(LSID.SaveScale);
            _chkMiniMap.Text = LangMan.LS(LSID.MiniMap);

            _grpAtlas.Text = LangMan.LS(LSID.Mosaic);
            _lblPlacementGap.Text = LangMan.LS(LSID.FragmentGap);
            _lblFragmentLineColor.Text = LangMan.LS(LSID.FragmentLineColor);
        }

        public void UpdateTreeChartFont()
        {
            if (!IsTerm) {
                var opts = fOptions.TreeChartOptions;
                _lblChartFont.Text = $"{opts.DefFontName}, {opts.DefFontSize}";
            }
        }

        public async void SelectLabColor(ILabel lbl)
        {
            if (lbl != null) {
                lbl.BackColor = await AppHost.StdDialogs.SelectColor(lbl.BackColor);
            }
        }

        public void ChangeSeparateDepth()
        {
            bool sepDepth = _chkSeparateDepth.Checked;

            _numDefaultDepth.Enabled = !sepDepth;
            _numDefaultDepthAncestors.Enabled = sepDepth;
            _numDefaultDepthDescendants.Enabled = sepDepth;
        }

        public override void UpdateView()
        {
            _lblMaleColor.BackColor = fOptions.TreeChartOptions.MaleColor;
            _lblFemaleColor.BackColor = fOptions.TreeChartOptions.FemaleColor;
            _lblUnkSexColor.BackColor = fOptions.TreeChartOptions.UnkSexColor;
            _lblUnHusbandColor.BackColor = fOptions.TreeChartOptions.UnHusbandColor;
            _lblUnWifeColor.BackColor = fOptions.TreeChartOptions.UnWifeColor;

            _numMargins.Value = fOptions.TreeChartOptions.Margins;
            _numBranchDist.Value = fOptions.TreeChartOptions.BranchDistance;
            _numGenDist.Value = fOptions.TreeChartOptions.LevelDistance;
            _numSpouseDist.Value = fOptions.TreeChartOptions.SpouseDistance;
            _numPadding.Value = fOptions.TreeChartOptions.Padding;

            _chkSeparateDepth.Checked = fOptions.TreeChartOptions.SeparateDepth;
            _chkSaveScale.Checked = fOptions.TreeChartOptions.SaveScale;

            _numPlacementGap.Value = fOptions.TreeChartOptions.PlacementGap;
            _lblFragmentLineColor.BackColor = fOptions.TreeChartOptions.FragmentLineColor;

            var hasMiniMap = !AppHost.Instance.HasFeatureSupport(Feature.Mobile);
            _chkMiniMap.Checked = fOptions.TreeChartOptions.MiniMap && hasMiniMap;
            _chkMiniMap.Visible = hasMiniMap;

            _numDefaultDepth.Value = fOptions.TreeChartOptions.DepthLimit;
            _numDefaultDepthAncestors.Value = fOptions.TreeChartOptions.DepthLimitAncestors;
            _numDefaultDepthDescendants.Value = fOptions.TreeChartOptions.DepthLimitDescendants;

            if (!IsTerm) {
                var hasExtraControls = !AppHost.Instance.HasFeatureSupport(Feature.Mobile);
                _chkUseExtraControls.Checked = fOptions.TreeChartOptions.UseExtraControls && hasExtraControls;
                _chkUseExtraControls.Visible = hasExtraControls;

                UpdateTreeChartFont();

                var cmbTextEffect = _cmbTextEffect;
                cmbTextEffect.Clear();
                for (TextEffect itm = TextEffect.First; itm <= TextEffect.Last; itm++) {
                    cmbTextEffect.AddItem(LangMan.LS(GKData.TextEffects[(int)itm]), itm);
                }
                cmbTextEffect.SetSelectedTag(fOptions.TreeChartOptions.TextEffect);

#if NETCOREAPP
                cmbTextEffect.Enabled = false;
#else
                cmbTextEffect.Enabled = !AppHost.Instance.HasFeatureSupport(Feature.Mobile);
#endif
            }

            ChangeSeparateDepth();
        }

        public override void AcceptChanges()
        {
            fOptions.TreeChartOptions.MaleColor = _lblMaleColor.BackColor;
            fOptions.TreeChartOptions.FemaleColor = _lblFemaleColor.BackColor;
            fOptions.TreeChartOptions.UnkSexColor = _lblUnkSexColor.BackColor;
            fOptions.TreeChartOptions.UnHusbandColor = _lblUnHusbandColor.BackColor;
            fOptions.TreeChartOptions.UnWifeColor = _lblUnWifeColor.BackColor;

            fOptions.TreeChartOptions.Margins = (int)_numMargins.Value;
            fOptions.TreeChartOptions.BranchDistance = (int)_numBranchDist.Value;
            fOptions.TreeChartOptions.LevelDistance = (int)_numGenDist.Value;
            fOptions.TreeChartOptions.SpouseDistance = (int)_numSpouseDist.Value;
            fOptions.TreeChartOptions.Padding = (int)_numPadding.Value;

            fOptions.TreeChartOptions.SeparateDepth = _chkSeparateDepth.Checked;
            fOptions.TreeChartOptions.DepthLimit = (int)_numDefaultDepth.Value;
            fOptions.TreeChartOptions.DepthLimitAncestors = (int)_numDefaultDepthAncestors.Value;
            fOptions.TreeChartOptions.DepthLimitDescendants = (int)_numDefaultDepthDescendants.Value;

            fOptions.TreeChartOptions.SaveScale = _chkSaveScale.Checked;
            fOptions.TreeChartOptions.MiniMap = _chkMiniMap.Checked;

            fOptions.TreeChartOptions.PlacementGap = (int)_numPlacementGap.Value;
            fOptions.TreeChartOptions.FragmentLineColor = _lblFragmentLineColor.BackColor;

            if (!IsTerm) {
                fOptions.TreeChartOptions.UseExtraControls = _chkUseExtraControls.Checked;
                fOptions.TreeChartOptions.TextEffect = _cmbTextEffect.GetSelectedTag<TextEffect>();
            }
        }

        public override void ResetDefaults()
        {
            var opts = fOptions.TreeChartOptions;

            opts.MaleColor = ChartRenderer.GetColor(TreeChartOptions.MALE_COLOR);
            opts.FemaleColor = ChartRenderer.GetColor(TreeChartOptions.FEMALE_COLOR);
            opts.UnkSexColor = ChartRenderer.GetColor(TreeChartOptions.UNK_SEX_COLOR);
            opts.UnHusbandColor = ChartRenderer.GetColor(TreeChartOptions.UN_HUSBAND_COLOR);
            opts.UnWifeColor = ChartRenderer.GetColor(TreeChartOptions.UN_WIFE_COLOR);

            opts.DefFontName = AppHost.GfxProvider.GetDefaultFontName();
            opts.DefFontSize = (int)AppHost.GfxProvider.GetDefaultFontSize();

            opts.TextEffect = TextEffect.Simple;

            opts.BranchDistance = TreeChartModel.DEF_BRANCH_DISTANCE;
            opts.LevelDistance = TreeChartModel.DEF_LEVEL_DISTANCE;
            opts.Margins = TreeChartModel.DEF_MARGINS;
            opts.SpouseDistance = TreeChartModel.DEF_SPOUSE_DISTANCE;
            opts.Padding = TreeChartModel.DEF_PERSON_NODE_PADDING;

            opts.SeparateDepth = false;
            opts.DepthLimit = -1;
            opts.DepthLimitAncestors = -1;
            opts.DepthLimitDescendants = -1;

            opts.UseExtraControls = true;

            opts.SaveScale = false;
            opts.DefaultScale = 1.0f;

            opts.MiniMap = false;

            opts.FragmentLineColor = ChartRenderer.GetColor(TreeChartOptions.FRAGMENT_LINE_COLOR);
            opts.PlacementGap = TreeFragmentSet.DefaultPlacementGap;

            UpdateView();
        }
    }
}
