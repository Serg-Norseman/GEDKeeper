/*
 *  GEDKeeper, the personal genealogical database editor.
 *  Copyright (C) 2009-2026 by Sergey V. Zhdanovskih.
 *
 *  Licensed under the GNU General Public License (GPL) v3.
 *  See LICENSE file in the project root for full license information.
 */

using GKCore.Controllers;

namespace GKCore.Design
{
    /// <summary>
    /// A self-contained page of the options dialog: it hosts named controls
    /// and knows its caption. Implemented by page components of each UI variant.
    /// </summary>
    public interface IOptionsPage : IControlHost
    {
        string Text { get; set; }

        /// <summary>
        /// Receives the controller of this page (for handling UI events in the page component).
        /// </summary>
        OptionsPageController Controller { set; }
    }
}
