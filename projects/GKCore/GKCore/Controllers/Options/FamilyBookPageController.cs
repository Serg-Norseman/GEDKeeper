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
    /// The page and its checkboxes exist only in GKv3 — access by string name
    /// with the `DesktopV3` guard.
    /// </summary>
    public sealed class FamilyBookPageController : OptionsPageController
    {
        public FamilyBookPageController(IControlHost view, GlobalOptions options) : base(view, options)
        {
        }

        public override void SetLocale()
        {
            if (AppHost.Instance.HasFeatureSupport(Feature.DesktopV3)) {
                GetControl<ITabPage>("pageFamilyBook").Text = LangMan.LS(LSID.FamilyBook);
                GetControl<ICheckBox>("chkFBIncludeEvents").Text = LangMan.LS(LSID.IncludeEvents);
                GetControl<ICheckBox>("chkFBIncludeFamilyEvents").Text = LangMan.LS(LSID.IncludeFamilyEvents);
                GetControl<ICheckBox>("chkFBIncludeNotes").Text = LangMan.LS(LSID.IncludeNotes);
                GetControl<ICheckBox>("chkFBMergeNotes").Text = LangMan.LS(LSID.MergeNotes);
            }
        }

        public override void UpdateView()
        {
            if (AppHost.Instance.HasFeatureSupport(Feature.DesktopV3)) {
                GetControl<ICheckBox>("chkFBIncludeEvents").Checked = fOptions.FamilyBookOptions.IncludeEvents;
                GetControl<ICheckBox>("chkFBIncludeFamilyEvents").Checked = fOptions.FamilyBookOptions.IncludeFamilyEvents;
                GetControl<ICheckBox>("chkFBIncludeNotes").Checked = fOptions.FamilyBookOptions.IncludeNotes;
                GetControl<ICheckBox>("chkFBMergeNotes").Checked = fOptions.FamilyBookOptions.MergeNotes;
            }
        }

        public override void AcceptChanges()
        {
            if (AppHost.Instance.HasFeatureSupport(Feature.DesktopV3)) {
                fOptions.FamilyBookOptions.IncludeEvents = GetControl<ICheckBox>("chkFBIncludeEvents").Checked;
                fOptions.FamilyBookOptions.IncludeFamilyEvents = GetControl<ICheckBox>("chkFBIncludeFamilyEvents").Checked;
                fOptions.FamilyBookOptions.IncludeNotes = GetControl<ICheckBox>("chkFBIncludeNotes").Checked;
                fOptions.FamilyBookOptions.MergeNotes = GetControl<ICheckBox>("chkFBMergeNotes").Checked;
            }
        }

        public override void ResetDefaults()
        {
            fOptions.FamilyBookOptions.ResetDefaults();
            UpdateView();
        }
    }
}
