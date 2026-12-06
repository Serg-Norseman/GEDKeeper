/*
 *  GEDKeeper, the personal genealogical database editor.
 *  Copyright (C) 2009-2026 by Sergey V. Zhdanovskih.
 *
 *  Licensed under the GNU General Public License (GPL) v3.
 *  See LICENSE file in the project root for full license information.
 */

using GKCore.Design;
using GKCore.Options;

namespace GKCore.Controllers
{
    /// <summary>
    /// The base controller of a single page of the options dialog.
    /// The methods are called by the common dialog controller:
    /// `Init` once at startup, then `UpdateView`/`AcceptChanges`/`ResetDefaults`
    /// for all pages or for the current page only.
    ///
    /// The view during the transition period (bridge) is the dialog form: the controls
    /// are resolved by name across the entire form, which allows using one page
    /// controller in all variants of the forms. After the allocation of the page
    /// into a separate component, its view becomes the page itself (IOptionsPage).
    /// </summary>
    public abstract class OptionsPageController : ControlsManager, IViewController
    {
        protected readonly IControlHost fView;
        protected readonly GlobalOptions fOptions;

        /// <summary>
        /// The terminal version has no graphics-dependent controls.
        /// </summary>
        protected bool IsTerm
        {
            get { return !AppHost.Instance.HasFeatureSupport(Feature.Graphics); }
        }

        protected OptionsPageController(IControlHost view, GlobalOptions options) : base()
        {
            fView = view;
            fOptions = options;

            // let the page component handle its UI events through the controller
            if (view is IOptionsPage page) {
                page.Controller = this;
            }
        }

        protected override object ResolveControl(string controlName)
        {
            return fView.GetControl(controlName);
        }

        public void Init()
        {
            BindControls(AppHost.Instance.HasFeatureSupport(Feature.Mobile));
            OnInitialize();
            SetLocale();
        }

        /// <summary>
        /// One-time preparation of the page controls (before `SetLocale`).
        /// </summary>
        protected virtual void OnInitialize()
        {
        }

        public virtual void SetLocale()
        {
        }

        public virtual void UpdateView()
        {
        }

        public virtual void AcceptChanges()
        {
        }

        public virtual void ResetDefaults()
        {
        }

        public virtual void ApplyTheme()
        {
        }

        /// <summary>
        /// Called when the page becomes selected in the dialog (lazy loading etc).
        /// </summary>
        public virtual void OnActivated()
        {
        }

        public virtual bool AllowReset
        {
            get { return true; }
        }
    }
}
