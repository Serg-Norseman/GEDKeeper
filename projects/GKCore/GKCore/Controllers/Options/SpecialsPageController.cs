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
using GKCore.Options;

namespace GKCore.Controllers
{
    /// <summary>
    /// Page controller of the options dialog (pageSpecials).
    /// `ShortKinshipForm` previously belonged to the interface cluster,
    /// `ExtendedKinships` — to the specials.
    /// </summary>
    public sealed class SpecialsPageController : OptionsPageController
    {
        #region Design components
#pragma warning disable CS0649, IDE0044

        private ICheckBox _chkShortKinshipForm;
        private ICheckBox _chkExtendedKinships;

#pragma warning restore CS0649, IDE0044
        #endregion

        public SpecialsPageController(IControlHost view, GlobalOptions options) : base(view, options)
        {
        }

        public override void SetLocale()
        {
            _chkShortKinshipForm.Text = LangMan.LS(LSID.ShortKinshipForm);
            _chkExtendedKinships.Text = LangMan.LS(LSID.ExtendedKinships);
        }

        public override void UpdateView()
        {
            _chkShortKinshipForm.Checked = fOptions.ShortKinshipForm;
            _chkExtendedKinships.Checked = fOptions.ExtendedKinships;
        }

        public override void AcceptChanges()
        {
            fOptions.ShortKinshipForm = _chkShortKinshipForm.Checked;
            fOptions.ExtendedKinships = _chkExtendedKinships.Checked;
        }

        public override void ResetDefaults()
        {
            fOptions.ShortKinshipForm = false;
            fOptions.ExtendedKinships = false;
            UpdateView();
        }
    }
}
