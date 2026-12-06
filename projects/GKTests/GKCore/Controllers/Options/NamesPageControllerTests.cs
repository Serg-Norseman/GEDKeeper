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
using GKCore.Names;
using GKCore.Options;
using GKTests;
using NSubstitute;
using NUnit.Framework;

namespace GKCore.Controllers
{
    [TestFixture]
    public class NamesPageControllerTests : ControllerTest
    {
        private IRadioButton _radSNP;
        private IRadioButton _radS_NP;
        private ICheckBox _chkExtendWomanSurnames;
        private IRadioButton _radMaiden_Married;
        private ICheckBox _chkSimpleSingleSurnames;

        private IOptionsDlg CreateMockView()
        {
            var view = Substitute.For<IOptionsDlg>();

            SubstituteControl<IGroupBox>(view, "rgFNPFormat");
            _radSNP = SubstCtl<IRadioButton>(view, "radSNP");
            _radS_NP = SubstCtl<IRadioButton>(view, "radS_NP");
            SubstituteControl<IRadioButton>(view, "radS_N_P");
            SubstituteControl<ICheckBox>(view, "chkSurnameFirstInOrder");
            SubstituteControl<ICheckBox>(view, "chkFirstCapitalLetterInNames");
            SubstituteControl<ICheckBox>(view, "chkSurnameInCapitals");
            SubstituteControl<IGroupBox>(view, "grpAdvancedNames");
            _chkExtendWomanSurnames = SubstCtl<ICheckBox>(view, "chkExtendWomanSurnames");
            _radMaiden_Married = SubstCtl<IRadioButton>(view, "radMaiden_Married");
            SubstituteControl<IRadioButton>(view, "radMarried_Maiden");
            SubstituteControl<IRadioButton>(view, "radMaiden");
            SubstituteControl<IRadioButton>(view, "radMarried");
            _chkSimpleSingleSurnames = SubstCtl<ICheckBox>(view, "chkSimpleSingleSurnames");

            return view;
        }

        [Test]
        public void Test_NameFormat()
        {
            IOptionsDlg view = CreateMockView();
            var controller = new NamesPageController(view, GlobalOptions.Instance);

            controller.Init();
            controller.UpdateView();

            _radSNP.Checked = false;
            _radS_NP.Checked = true;
            Assert.AreEqual(NameFormat.nfF_NP, controller.GetSelectedNameFormat());

            controller.ChangeFNPFormat();

            controller.AcceptChanges();

            Assert.AreEqual(NameFormat.nfF_NP, GlobalOptions.Instance.DefNameFormat);

            controller.ResetDefaults();
            Assert.AreEqual(NameFormat.nfFNP, GlobalOptions.Instance.DefNameFormat);
        }

        [Test]
        public void Test_WomanSurnameFormat()
        {
            IOptionsDlg view = CreateMockView();
            var controller = new NamesPageController(view, GlobalOptions.Instance);

            controller.Init();
            controller.UpdateView();
            controller.ChangeExtendWomanSurnames();

            _chkExtendWomanSurnames.Checked = true;
            _chkSimpleSingleSurnames.Checked = true;
            _radMaiden_Married.Checked = true;

            controller.AcceptChanges();

            Assert.AreEqual(WomanSurnameFormat.wsfMaiden_Married, GlobalOptions.Instance.WomanSurnameFormat);
            Assert.IsTrue(GlobalOptions.Instance.SimpleSingleSurnames);

            _chkExtendWomanSurnames.Checked = false;

            controller.AcceptChanges();

            Assert.AreEqual(WomanSurnameFormat.wsfNotExtend, GlobalOptions.Instance.WomanSurnameFormat);
        }
    }
}
