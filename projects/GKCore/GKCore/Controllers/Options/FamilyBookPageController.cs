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
    /// Page controller of the options dialog (pageFamilyBook).
    /// </summary>
    public sealed class FamilyBookPageController : OptionsPageController
    {
        #region Design components
#pragma warning disable CS0649, IDE0044

        private ICheckBox _chkFBIncludeEvents;
        private ICheckBox _chkFBIncludeFamilyEvents;
        private ICheckBox _chkFBIncludeNotes;
        private ICheckBox _chkFBMergeNotes;

#pragma warning restore CS0649, IDE0044
        #endregion

        public FamilyBookPageController(IControlHost view, GlobalOptions options) : base(view, options)
        {
        }

        public override void SetLocale()
        {
            GetControl<ITabPage>("pageFamilyBook").Text = LangMan.LS(LSID.FamilyBook);

            _chkFBIncludeEvents.Text = LangMan.LS(LSID.IncludeEvents);
            _chkFBIncludeFamilyEvents.Text = LangMan.LS(LSID.IncludeFamilyEvents);
            _chkFBIncludeNotes.Text = LangMan.LS(LSID.IncludeNotes);
            _chkFBMergeNotes.Text = LangMan.LS(LSID.MergeNotes);
        }

        public override void UpdateView()
        {
            _chkFBIncludeEvents.Checked = fOptions.FamilyBookOptions.IncludeEvents;
            _chkFBIncludeFamilyEvents.Checked = fOptions.FamilyBookOptions.IncludeFamilyEvents;
            _chkFBIncludeNotes.Checked = fOptions.FamilyBookOptions.IncludeNotes;
            _chkFBMergeNotes.Checked = fOptions.FamilyBookOptions.MergeNotes;
        }

        public override void AcceptChanges()
        {
            fOptions.FamilyBookOptions.IncludeEvents = _chkFBIncludeEvents.Checked;
            fOptions.FamilyBookOptions.IncludeFamilyEvents = _chkFBIncludeFamilyEvents.Checked;
            fOptions.FamilyBookOptions.IncludeNotes = _chkFBIncludeNotes.Checked;
            fOptions.FamilyBookOptions.MergeNotes = _chkFBMergeNotes.Checked;
        }

        public override void ResetDefaults()
        {
            fOptions.FamilyBookOptions.ResetDefaults();
            UpdateView();
        }
    }
}
