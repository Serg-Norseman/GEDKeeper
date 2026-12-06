/*
 *  GEDKeeper, the personal genealogical database editor.
 *  Copyright (C) 2009-2026 by Sergey V. Zhdanovskih.
 *
 *  Licensed under the GNU General Public License (GPL) v3.
 *  See LICENSE file in the project root for full license information.
 */

using GKCore.Design;
using GKCore.Design.Controls;
using GKCore.Locales;
using GKCore.Names;
using GKCore.Options;

namespace GKCore.Controllers
{
    /// <summary>
    /// Page controller of the options dialog (pageNames).
    /// </summary>
    public sealed class NamesPageController : OptionsPageController
    {
        #region Design components
#pragma warning disable CS0649, IDE0044

        private IGroupBox _rgFNPFormat;
        private IRadioButton _radSNP;
        private IRadioButton _radS_NP;
        private IRadioButton _radS_N_P;
        private ICheckBox _chkSurnameFirstInOrder;
        private ICheckBox _chkFirstCapitalLetterInNames;
        private ICheckBox _chkSurnameInCapitals;
        private IGroupBox _grpAdvancedNames;
        private ICheckBox _chkExtendWomanSurnames;
        private IRadioButton _radMaiden_Married;
        private IRadioButton _radMarried_Maiden;
        private IRadioButton _radMaiden;
        private IRadioButton _radMarried;
        private ICheckBox _chkSimpleSingleSurnames;

#pragma warning restore CS0649, IDE0044
        #endregion

        public NamesPageController(IControlHost view, GlobalOptions options) : base(view, options)
        {
        }

        public override void SetLocale()
        {
            _rgFNPFormat.Text = LangMan.LS(LSID.NamesFormat);
            _radSNP.Text = LangMan.LS(LSID.NF1);
            _radS_NP.Text = LangMan.LS(LSID.NF2);
            _radS_N_P.Text = LangMan.LS(LSID.NF3);
            _chkSurnameFirstInOrder.Text = LangMan.LS(LSID.SurnameFirstInOrder);
            _chkFirstCapitalLetterInNames.Text = LangMan.LS(LSID.FirstCapitalLetterInNames);
            _chkSurnameInCapitals.Text = LangMan.LS(LSID.SurnameInCapitals);

            _grpAdvancedNames.Text = LangMan.LS(LSID.AdditionalNames);
            _chkExtendWomanSurnames.Text = LangMan.LS(LSID.ExtendedWomanSurnames);
            _radMaiden_Married.Text = LangMan.LS(LSID.WSF_Maiden_Married);
            _radMarried_Maiden.Text = LangMan.LS(LSID.WSF_Married_Maiden);
            _radMaiden.Text = LangMan.LS(LSID.WSF_Maiden);
            _radMarried.Text = LangMan.LS(LSID.WSF_Married);
            _chkSimpleSingleSurnames.Text = LangMan.LS(LSID.SimpleSingleSurnames);
        }

        public NameFormat GetSelectedNameFormat()
        {
            NameFormat result;
            if (_radSNP.Checked) {
                result = NameFormat.nfFNP;
            } else if (_radS_NP.Checked) {
                result = NameFormat.nfF_NP;
            } else if (_radS_N_P.Checked) {
                result = NameFormat.nfF_N_P;
            } else {
                result = NameFormat.nfFNP;
            }
            return result;
        }

        public void ChangeFNPFormat()
        {
            var defNameFormat = GetSelectedNameFormat();
            _chkSurnameFirstInOrder.Enabled = (defNameFormat == NameFormat.nfFNP);
        }

        public void ChangeExtendWomanSurnames()
        {
            if (!_chkExtendWomanSurnames.Checked) {
                fOptions.WomanSurnameFormat = WomanSurnameFormat.wsfNotExtend;
                UpdateWomanSurnameFormat();
            } else {
                _radMaiden_Married.Enabled = true;
                _radMarried_Maiden.Enabled = true;
                _radMaiden.Enabled = true;
                _radMarried.Enabled = true;
                _chkSimpleSingleSurnames.Enabled = true;
            }
        }

        public override void UpdateView()
        {
            switch (fOptions.DefNameFormat) {
                case NameFormat.nfFNP:
                    _radSNP.Checked = true;
                    break;
                case NameFormat.nfF_NP:
                    _radS_NP.Checked = true;
                    break;
                case NameFormat.nfF_N_P:
                    _radS_N_P.Checked = true;
                    break;
            }

            _chkSurnameFirstInOrder.Checked = fOptions.SurnameFirstInOrder;
            _chkFirstCapitalLetterInNames.Checked = fOptions.FirstCapitalLetterInNames;
            _chkSurnameInCapitals.Checked = fOptions.SurnameInCapitals;

            UpdateWomanSurnameFormat();
        }

        private void UpdateWomanSurnameFormat()
        {
            WomanSurnameFormat wsFmt = fOptions.WomanSurnameFormat;
            bool isExtend = wsFmt != WomanSurnameFormat.wsfNotExtend;

            _chkExtendWomanSurnames.Checked = isExtend;
            _radMaiden_Married.Enabled = isExtend;
            _radMarried_Maiden.Enabled = isExtend;
            _radMaiden.Enabled = isExtend;
            _radMarried.Enabled = isExtend;

            switch (wsFmt) {
                case WomanSurnameFormat.wsfMaiden_Married:
                    _radMaiden_Married.Checked = true;
                    break;

                case WomanSurnameFormat.wsfMarried_Maiden:
                    _radMarried_Maiden.Checked = true;
                    break;

                case WomanSurnameFormat.wsfMaiden:
                    _radMaiden.Checked = true;
                    break;

                case WomanSurnameFormat.wsfMarried:
                    _radMarried.Checked = true;
                    break;
            }

            _chkSimpleSingleSurnames.Checked = isExtend && fOptions.SimpleSingleSurnames;
            _chkSimpleSingleSurnames.Enabled = isExtend;
        }

        public override void AcceptChanges()
        {
            fOptions.DefNameFormat = GetSelectedNameFormat();
            fOptions.SurnameFirstInOrder = _chkSurnameFirstInOrder.Checked;
            fOptions.FirstCapitalLetterInNames = _chkFirstCapitalLetterInNames.Checked;
            fOptions.SurnameInCapitals = _chkSurnameInCapitals.Checked;

            if (!_chkExtendWomanSurnames.Checked) {
                fOptions.WomanSurnameFormat = WomanSurnameFormat.wsfNotExtend;
            } else {
                if (_radMaiden_Married.Checked) {
                    fOptions.WomanSurnameFormat = WomanSurnameFormat.wsfMaiden_Married;
                } else if (_radMarried_Maiden.Checked) {
                    fOptions.WomanSurnameFormat = WomanSurnameFormat.wsfMarried_Maiden;
                } else if (_radMaiden.Checked) {
                    fOptions.WomanSurnameFormat = WomanSurnameFormat.wsfMaiden;
                } else if (_radMarried.Checked) {
                    fOptions.WomanSurnameFormat = WomanSurnameFormat.wsfMarried;
                }
            }
            fOptions.SimpleSingleSurnames = _chkSimpleSingleSurnames.Checked;
        }

        public override void ResetDefaults()
        {
            fOptions.DefNameFormat = NameFormat.nfFNP;
            fOptions.SurnameFirstInOrder = true;
            fOptions.FirstCapitalLetterInNames = false;
            fOptions.SurnameInCapitals = false;
            fOptions.WomanSurnameFormat = WomanSurnameFormat.wsfNotExtend;
            fOptions.SimpleSingleSurnames = false;
            fOptions.UnrestrictedExtendedSurnames = false;
            UpdateView();
        }
    }
}
