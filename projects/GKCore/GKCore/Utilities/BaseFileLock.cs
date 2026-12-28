/*
 *  GEDKeeper, the personal genealogical database editor.
 *  Copyright (C) 2009-2026 by Sergey V. Zhdanovskih.
 *
 *  Licensed under the GNU General Public License (GPL) v3.
 *  See LICENSE file in the project root for full license information.
 */

using System;
using System.Collections.Generic;
using System.Diagnostics;
using System.IO;
using System.Threading;

namespace GKCore.Utilities
{
    /// <summary>
    /// Information about the owner of a base file lock.
    /// </summary>
    public sealed class BaseFileLockInfo
    {
        public string MachineName { get; set; }
        public string UserName { get; set; }
        public int PID { get; set; }
        public DateTime OpenedTime { get; set; }
        public DateTime RefreshedTime { get; set; }
    }


    /// <summary>
    /// Advisory file locks for opened base files. Unlike the single-instance
    /// mutex (which guards one machine and one user account only), the lock
    /// file is placed next to the base file, so it also works across network
    /// shares, other user sessions, virtual machines and backup/sync agents.
    ///
    /// The lock is advisory: a stale lock (a dead PID on the same machine, or
    /// a foreign lock not refreshed within the staleness interval) is silently
    /// recaptured, the same way as in IpcFake.CreateMutex.
    /// </summary>
    public static class BaseFileLock
    {
        private const int FileFormatVersion = 1;
        private const double StaleIntervalSecs = 300.0; // 5 minutes, see StaleIntervalSecs comment in Refresh
        private const int RefreshPeriodMs = 60 * 1000;
        private const int DeleteRetries = 12;

        private static readonly object fLockObj = new object();
        private static readonly List<string> fHeldLocks = new List<string>();
        private static Timer fRefreshTimer;

        #region File format

        private static string GetLockFileName(string baseFileName)
        {
            return baseFileName + ".gklock";
        }

        private static string FormatLockFile(BaseFileLockInfo info)
        {
            return string.Join(Environment.NewLine, new string[] {
                "GEDKeeper base file lock, v" + FileFormatVersion,
                "machine=" + (info.MachineName ?? string.Empty),
                "user=" + (info.UserName ?? string.Empty),
                "pid=" + info.PID.ToString(),
                "opened=" + info.OpenedTime.ToBinary().ToString(),
                "refreshed=" + info.RefreshedTime.ToBinary().ToString(),
            });
        }

        private static BaseFileLockInfo ParseLockFile(string[] lines)
        {
            var result = new BaseFileLockInfo();

            foreach (string line in lines) {
                int sep = line.IndexOf('=');
                if (sep <= 0) continue;

                string key = line.Substring(0, sep).Trim();
                string val = line.Substring(sep + 1).Trim();

                switch (key) {
                    case "machine":
                        result.MachineName = val;
                        break;
                    case "user":
                        result.UserName = val;
                        break;
                    case "pid":
                        int pid;
                        if (int.TryParse(val, out pid)) {
                            result.PID = pid;
                        }
                        break;
                    case "opened":
                        result.OpenedTime = DateTime.FromBinary(long.Parse(val));
                        break;
                    case "refreshed":
                        result.RefreshedTime = DateTime.FromBinary(long.Parse(val));
                        break;
                }
            }

            return result;
        }

        #endregion

        #region Auxiliary

        private static bool IsOwnOwner(BaseFileLockInfo info)
        {
            return string.Equals(info.MachineName, Environment.MachineName, StringComparison.OrdinalIgnoreCase)
                && string.Equals(info.UserName, Environment.UserName, StringComparison.Ordinal);
        }

        private static bool IsProcessAlive(int pid)
        {
            if (pid <= 0) {
                // zero and negative PIDs are special for the Unix kill() call
                // (used by Process.GetProcessById on Unix) and succeed for them,
                // so a dead process check by such a PID must be ruled out
                return false;
            }

            try {
                Process.GetProcessById(pid); // Throws if the process is not running
                return true;
            } catch (Exception) {
                return false;
            }
        }

        private static bool IsStale(BaseFileLockInfo info)
        {
            if (IsOwnOwner(info)) {
                // on the own machine the owner process can be checked reliably
                return !IsProcessAlive(info.PID);
            }
            // a foreign lock cannot be checked by PID; only its freshness matters
            return (DateTime.UtcNow - info.RefreshedTime.ToUniversalTime()).TotalSeconds > StaleIntervalSecs;
        }

        private static BaseFileLockInfo ReadLockInfo(string baseFileName)
        {
            try {
                string lockFileName = GetLockFileName(baseFileName);
                if (File.Exists(lockFileName)) {
                    return ParseLockFile(File.ReadAllLines(lockFileName));
                }
            } catch (Exception ex) {
                Logger.WriteError("BaseFileLock.ReadLockInfo()", ex);
            }
            return null;
        }

        private static void WriteLockFile(string baseFileName, DateTime openedTime)
        {
            var info = new BaseFileLockInfo() {
                MachineName = Environment.MachineName,
                UserName = Environment.UserName,
                PID = Process.GetCurrentProcess().Id,
                OpenedTime = openedTime,
                RefreshedTime = DateTime.UtcNow,
            };
            AtomicFile.WriteText(GetLockFileName(baseFileName), FormatLockFile(info));
        }

        private static void EnsureRefreshTimer()
        {
            if (fRefreshTimer == null) {
                fRefreshTimer = new Timer(delegate { RefreshAll(); }, null, RefreshPeriodMs, RefreshPeriodMs);
            }
        }

        private static void DeleteLockFile(string lockFileName)
        {
            for (int r = 0; r < DeleteRetries; ++r) {
                try {
                    if (File.Exists(lockFileName)) {
                        File.Delete(lockFileName);
                    }
                    return;
                } catch (Exception) {
                    Thread.Sleep(10);
                }
            }
        }

        #endregion

        #region Public API

        /// <summary>
        /// Returns information about the active (non-stale) owner of the base
        /// file, or null when the file is free (or its lock is stale).
        /// </summary>
        public static BaseFileLockInfo GetActiveLockInfo(string baseFileName)
        {
            var info = ReadLockInfo(baseFileName);
            if (info != null && !IsStale(info)) {
                return info;
            }
            return null;
        }

        /// <summary>
        /// Acquires the lock for the base file. A stale lock is silently
        /// recaptured. Returns false when the file is actively locked.
        /// </summary>
        public static bool Acquire(string baseFileName)
        {
            lock (fLockObj) {
                var info = ReadLockInfo(baseFileName);
                if (info != null && !IsStale(info)) {
                    return false;
                }

                if (info != null) {
                    Logger.WriteInfo("BaseFileLock.Acquire(): recapturing a stale lock: " + GetLockFileName(baseFileName));
                }

                WriteLockFile(baseFileName, DateTime.UtcNow);

                if (!fHeldLocks.Contains(baseFileName)) {
                    fHeldLocks.Add(baseFileName);
                }
                EnsureRefreshTimer();
                return true;
            }
        }

        /// <summary>
        /// Releases the lock previously acquired for the base file. Only the
        /// lock owned by this process is removed.
        /// </summary>
        public static void Release(string baseFileName)
        {
            lock (fLockObj) {
                var info = ReadLockInfo(baseFileName);
                bool own = info != null
                    && IsOwnOwner(info)
                    && info.PID == Process.GetCurrentProcess().Id;

                if (own) {
                    DeleteLockFile(GetLockFileName(baseFileName));
                }

                fHeldLocks.Remove(baseFileName);
                if (fHeldLocks.Count == 0 && fRefreshTimer != null) {
                    fRefreshTimer.Dispose();
                    fRefreshTimer = null;
                }
            }
        }

        /// <summary>
        /// Periodically prolongs all held locks, so a foreign machine can
        /// distinguish an active session from a dead one.
        /// </summary>
        public static void RefreshAll()
        {
            lock (fLockObj) {
                for (int i = fHeldLocks.Count - 1; i >= 0; i--) {
                    string baseFileName = fHeldLocks[i];
                    try {
                        var info = ReadLockInfo(baseFileName);
                        if (info == null || !IsOwnOwner(info) || info.PID != Process.GetCurrentProcess().Id) {
                            // the lock was removed or captured by someone else
                            fHeldLocks.RemoveAt(i);
                            continue;
                        }

                        info.RefreshedTime = DateTime.UtcNow;
                        AtomicFile.WriteText(GetLockFileName(baseFileName), FormatLockFile(info));
                    } catch (Exception ex) {
                        Logger.WriteError("BaseFileLock.RefreshAll()", ex);
                    }
                }
            }
        }

        #endregion
    }
}
