/*
 *  GEDKeeper, the personal genealogical database editor.
 *  Copyright (C) 2009-2026 by Sergey V. Zhdanovskih.
 *
 *  Licensed under the GNU General Public License (GPL) v3.
 *  See LICENSE file in the project root for full license information.
 */

using GKCore.Design;
using GKCore.Design.Controls;
using GKCore.Design.Views;
using GKCore.Options;
using GKTests;
using NSubstitute;
using NUnit.Framework;

namespace GKCore.Controllers
{
    [TestFixture]
    public class TreeDesignPageControllerTests : ControllerTest
    {
        private ICheckBox _chkSeparateDepth;
        private ICheckBox _chkSaveScale;
        private INumericBox _numDefaultDepth;
        private INumericBox _numDefaultDepthAncestors;
        private INumericBox _numDefaultDepthDescendants;
        private ILabel _lblMaleColor;

        private IOptionsDlg CreateMockView()
        {
            var view = Substitute.For<IOptionsDlg>();

            SubstituteControl<ITabPage>(view, "pageTreeDesign");
            _lblMaleColor = SubstCtl<ILabel>(view, "lblMaleColor");
            SubstituteControl<ILabel>(view, "lblFemaleColor");
            SubstituteControl<ILabel>(view, "lblUnkSexColor");
            SubstituteControl<ILabel>(view, "lblUnHusbandColor");
            SubstituteControl<ILabel>(view, "lblUnWifeColor");
            SubstituteControl<ILabel>(view, "lblChartFont");
            SubstituteControl<IGroupBox>(view, "grpSpacings");
            SubstituteControl<ILabel>(view, "lblMargins");
            SubstituteControl<INumericBox>(view, "numMargins");
            SubstituteControl<ILabel>(view, "lblBranchDist");
            SubstituteControl<INumericBox>(view, "numBranchDist");
            SubstituteControl<ILabel>(view, "lblGenDist");
            SubstituteControl<INumericBox>(view, "numGenDist");
            SubstituteControl<ILabel>(view, "lblSpouseDist");
            SubstituteControl<INumericBox>(view, "numSpouseDist");
            SubstituteControl<ILabel>(view, "lblPadding");
            SubstituteControl<INumericBox>(view, "numPadding");
            _chkSeparateDepth = SubstCtl<ICheckBox>(view, "chkSeparateDepth");
            SubstituteControl<ILabel>(view, "lblDefaultDepth");
            _numDefaultDepth = SubstCtl<INumericBox>(view, "numDefaultDepth");
            SubstituteControl<ILabel>(view, "lblDefaultDepthAncestors");
            _numDefaultDepthAncestors = SubstCtl<INumericBox>(view, "numDefaultDepthAncestors");
            SubstituteControl<ILabel>(view, "lblDefaultDepthDescendants");
            _numDefaultDepthDescendants = SubstCtl<INumericBox>(view, "numDefaultDepthDescendants");
            SubstituteControl<ICheckBox>(view, "chkUseExtraControls");
            _chkSaveScale = SubstCtl<ICheckBox>(view, "chkSaveScale");
            SubstituteControl<ICheckBox>(view, "chkMiniMap");
            SubstituteControl<ILabel>(view, "lblTextEffect");
            SubstituteControl<IComboBox>(view, "cmbTextEffect");
            SubstituteControl<IGroupBox>(view, "grpAtlas");
            SubstituteControl<ILabel>(view, "lblPlacementGap");
            SubstituteControl<INumericBox>(view, "numPlacementGap");
            SubstituteControl<ILabel>(view, "lblFragmentLineColor");

            return view;
        }

        [Test]
        public void Test_TreeDesignOptions()
        {
            IOptionsDlg view = CreateMockView();
            var controller = new TreeDesignPageController(view, GlobalOptions.Instance);

            controller.Init();
            controller.UpdateView();

            _chkSeparateDepth.Checked = true;
            _numDefaultDepthAncestors.Value = 3;
            _numDefaultDepthDescendants.Value = 4;
            controller.ChangeSeparateDepth();
            _chkSaveScale.Checked = true;

            controller.AcceptChanges();

            Assert.IsTrue(GlobalOptions.Instance.TreeChartOptions.SeparateDepth);
            Assert.AreEqual(3, GlobalOptions.Instance.TreeChartOptions.DepthLimitAncestors);
            Assert.AreEqual(4, GlobalOptions.Instance.TreeChartOptions.DepthLimitDescendants);
            Assert.IsTrue(GlobalOptions.Instance.TreeChartOptions.SaveScale);

            controller.ResetDefaults();
            Assert.IsFalse(GlobalOptions.Instance.TreeChartOptions.SeparateDepth);
            Assert.AreEqual(-1, GlobalOptions.Instance.TreeChartOptions.DepthLimit);
            Assert.IsFalse(GlobalOptions.Instance.TreeChartOptions.SaveScale);
            Assert.AreEqual(1.0f, GlobalOptions.Instance.TreeChartOptions.DefaultScale);
            Assert.IsFalse(GlobalOptions.Instance.TreeChartOptions.MiniMap);
        }
    }
}
