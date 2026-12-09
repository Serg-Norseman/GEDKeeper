/*
 *  GEDKeeper, the personal genealogical database editor.
 *  Copyright (C) 2009-2026 by Sergey V. Zhdanovskih.
 *
 *  Licensed under the GNU General Public License (GPL) v3.
 *  See LICENSE file in the project root for full license information.
 */

using System;
using System.Runtime.CompilerServices;
using System.Threading.Tasks;

namespace GKCore
{
    /// <summary>
    /// Utilities for asynchronous operations.
    /// </summary>
    public static class AsyncUtils
    {
        /// <summary>
        /// Runs the task as fire-and-forget: the result is not awaited,
        /// and all task exceptions are caught and written to the log,
        /// instead of being lost as unobserved.
        /// </summary>
        public static async void SafeFireAndForget(this Task task, [CallerMemberName] string origin = "")
        {
            try {
                await task.ConfigureAwait(false);
            } catch (Exception ex) {
                Logger.WriteError("SafeFireAndForget(" + origin + ")", ex);
            }
        }
    }
}
