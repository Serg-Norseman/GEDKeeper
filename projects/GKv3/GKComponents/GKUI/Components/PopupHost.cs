/*
 *  GEDKeeper, the personal genealogical database editor.
 *  Copyright (C) 2009-2026 by Sergey V. Zhdanovskih.
 *
 *  Licensed under the GNU General Public License (GPL) v3.
 *  See LICENSE file in the project root for full license information.
 */

using System;
using System.Collections.Generic;
using Eto.Drawing;
using Eto.Forms;

namespace GKUI.Components
{
    /// <summary>
    /// Base panel hosting an anchored popup form with unified show/hide behavior:
    /// the popup closes on focus loss (deferred check), on closing of the owner
    /// window and by Escape; on Gtk it is kept above the owner window (transient-for).
    /// The descendants assign their content to <see cref="PopupForm"/>, wire their
    /// toggle button to <see cref="TogglePopup"/> and register their focusable
    /// controls (both of the host itself and inside the popup) via
    /// <see cref="RegisterFocusControl"/>.
    /// </summary>
    public abstract class PopupHost : Panel
    {
        private readonly List<Control> fFocusControls;
        private readonly Form fPopup;
        private bool fPopupShown;
        private bool fSuppressHide;
        private Window fOwnerWindow;

        /// <summary>
        /// Indicates whether the popup is currently shown.
        /// </summary>
        public bool PopupShown
        {
            get { return fPopupShown; }
        }

        /// <summary>
        /// The popup form; the descendant assigns its content to it.
        /// </summary>
        protected Form PopupForm
        {
            get { return fPopup; }
        }

        /// <summary>
        /// Set to true to keep the popup width in sync with the host panel width.
        /// </summary>
        protected virtual bool SizedToHostWidth
        {
            get { return false; }
        }


        public PopupHost()
        {
            fFocusControls = new List<Control>();

            fPopup = new Form();
            fPopup.WindowStyle = WindowStyle.None;
            fPopup.ShowActivated = false;
            fPopup.Resizable = false;
            fPopup.ShowInTaskbar = false;
            fPopup.KeyDown += Popup_KeyDown;
        }

        protected override void Dispose(bool disposing)
        {
            if (disposing) {
                if (fOwnerWindow != null) {
                    fOwnerWindow.Closed -= OwnerWindow_Closed;
                    fOwnerWindow = null;
                }
                HidePopup();
                if (fPopup != null && !fPopup.IsDisposed) fPopup.Dispose();
            }
            base.Dispose(disposing);
        }

        /// <summary>
        /// Registers the control whose focus state participates in the auto-closing
        /// of the popup: focus-out of any registered control triggers the deferred
        /// check, and focus staying on any of them keeps the popup open.
        /// </summary>
        protected void RegisterFocusControl(Control control)
        {
            if (control == null || fFocusControls.Contains(control)) return;

            fFocusControls.Add(control);
            control.LostFocus += Control_LostFocus;
        }

        /// <summary>
        /// Hook called right before the popup is shown; used by the descendants
        /// for a pre-show update of the popup content.
        /// </summary>
        protected virtual void OnBeforeShowPopup()
        {
        }

        public void ShowPopup()
        {
            if (fPopupShown) return;

            OnBeforeShowPopup();

            if (SizedToHostWidth) {
                fPopup.Width = Width;
            }
            fPopup.Location = Point.Round(PointToScreen(Content.Bounds.BottomLeft));
            HookOwnerWindow();
            fPopup.Owner = fOwnerWindow;
            // suppress the auto-hide triggered by the focus-out of the press phase
            // of the toggle button click; the final decision is made on the next
            // pass of the main loop
            fSuppressHide = true;
            Application.Instance.AsyncInvoke(() => { fSuppressHide = false; });
            fPopup.Visible = true;
            fPopupShown = true;
        }

        public void HidePopup()
        {
            if (!fPopupShown) return;

            fPopup.Visible = false;
            fPopupShown = false;
        }

        public void TogglePopup()
        {
            if (fPopupShown) {
                HidePopup();
            } else {
                ShowPopup();
            }
        }

        private void Control_LostFocus(object sender, EventArgs e)
        {
            if (fPopupShown && !fPopup.HasFocus) {
                // the focus may settle on the toggle button or inside the popup itself,
                // so the final decision is made on the next pass of the main loop
                Application.Instance.AsyncInvoke(CheckHidePopup);
            }
        }

        private void CheckHidePopup()
        {
            if (fSuppressHide) return;
            if (!fPopupShown || fPopup.HasFocus) return;

            foreach (Control ctl in fFocusControls) {
                if (ctl.HasFocus) return;
            }

            HidePopup();
        }

        private void HookOwnerWindow()
        {
            if (fOwnerWindow != null) return;

            Control ctl = this;
            while (ctl != null && !(ctl is Window)) {
                ctl = ctl.Parent;
            }

            fOwnerWindow = ctl as Window;
            if (fOwnerWindow != null) {
                // on Gtk closing a dialog just hides it without disposing its children,
                // so the popup must be closed explicitly when the owner window is closed
                fOwnerWindow.Closed += OwnerWindow_Closed;
            }
        }

        private void OwnerWindow_Closed(object sender, EventArgs e)
        {
            HidePopup();
            if (fOwnerWindow != null) {
                fOwnerWindow.Closed -= OwnerWindow_Closed;
                fOwnerWindow = null;
            }
        }

        private void Popup_KeyDown(object sender, KeyEventArgs e)
        {
            if (e.Key == Keys.Escape) {
                HidePopup();
                e.Handled = true;
            }
        }
    }
}
