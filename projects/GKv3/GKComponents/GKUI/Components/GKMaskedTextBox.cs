/*
 *  GEDKeeper, the personal genealogical database editor.
 *  Copyright (C) 2009-2026 by Sergey V. Zhdanovskih.
 *
 *  Licensed under the GNU General Public License (GPL) v3.
 *  See LICENSE file in the project root for full license information.
 */

using System;
using Eto.Forms;

namespace GKUI.Components
{
    /// <summary>
    /// MaskedTextBox with a caret workaround for the Gtk platform (Eto 2.12/2.13).
    ///
    /// After a user-typed insert is cancelled by the mask logic, GtkEntry restores the
    /// caret to the original insert position when the insert-text signal returns, undoing
    /// the caret advance done by MaskedTextBoxLogic (`CaretIndex = pos`). Each following
    /// keystroke then inserts at the same frozen position, so typed characters pile up in
    /// reverse order (e.g. year 1858 becomes 8581).
    ///
    /// Fixed upstream in Eto (commit d1821bcd, 2026-11-04, `args.Position = handler.CaretIndex`),
    /// but that fix is not part of any released Eto version yet. Here we capture the caret
    /// position chosen by the mask logic right after the cancel (before GtkEntry's restore)
    /// and re-assert it asynchronously, once the native signal processing has completed.
    ///
    /// Remove this class in favor of the plain MaskedTextBox when the used Eto release
    /// contains the upstream fix.
    /// </summary>
    public class GKMaskedTextBox : MaskedTextBox
    {
        public GKMaskedTextBox()
        {
        }

        public GKMaskedTextBox(IMaskedTextProvider provider) : base(provider)
        {
        }

        protected override void OnTextChanging(TextChangingEventArgs e)
        {
            base.OnTextChanging(e);

            if (!e.Cancel || !e.FromUser || e.Text.Length == 0) {
                return;
            }

            // base.OnTextChanging has already applied the mask and set the caret; GtkEntry
            // resets it to the insert position only after the signal emission returns.
            var pos = CaretIndex;
            Application.Instance.AsyncInvoke(() => {
                CaretIndex = pos;
            });
        }
    }
}
