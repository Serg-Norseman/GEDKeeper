/*
 *  GEDKeeper, the personal genealogical database editor.
 *  Copyright (C) 2009-2026 by Sergey V. Zhdanovskih.
 *
 *  Licensed under the GNU General Public License (GPL) v3.
 *  See LICENSE file in the project root for full license information.
 */

using System;
using System.IO;
using System.Reflection;
using System.Text;
using BSLib;

namespace GKCore
{
    public static class Logger
    {
        private static readonly object fLock = new object();
        private static string fLogFilename;
        private static bool fResetOnStart;
        private static bool fResetDone;

        public static void Init(string fileName)
        {
            fLogFilename = fileName;
        }

        /// <summary>
        /// On the first write the log file is overwritten, so each launch
        /// starts with a clean log. Intended for mobile debug builds.
        /// </summary>
        public static void Init(string fileName, bool resetOnStart)
        {
            fLogFilename = fileName;
            fResetOnStart = resetOnStart;
        }

        private static ILogger fInstance;

        public static ILogger GetLogger()
        {
            if (fInstance == null) {
                fInstance = new LegacyLogHelper();
            }
            return fInstance;
        }

        private static void WriteMessage(string level, string msg)
        {
            try {
                lock (fLock) {
                    bool append = !(fResetOnStart && !fResetDone);
                    fResetDone = true;
                    using (StreamWriter log = new StreamWriter(fLogFilename, append, Encoding.UTF8)) {
                        log.WriteLine(string.Format("[{0}] [{1}] -> {2}", DateTime.Now, level, msg));
                        log.Flush();
                        log.Close();
                    }
                }
            } catch (Exception) {
                // If embed logging into the system, then consider cross-platform
            }
        }

        public static void WriteInfo(string msg)
        {
            WriteMessage("INFO", msg);
        }

        public static void WriteInfo(string msg, params object[] args)
        {
            WriteMessage("INFO", string.Format(msg, args));
        }

        /// <summary>
        /// Writing exception information into text log.
        /// </summary>
        public static void WriteError(string msg)
        {
            WriteMessage("ERROR", msg);
        }

        /// <summary>
        /// Writing exception information into text log.
        /// </summary>
        /// <param name="msg"></param>
        /// <param name="ex"></param>
        public static void WriteError(string msg, Exception ex)
        {
            string exceptionMessage = BuildExceptionMessage(ex, "    ");
            if (!string.IsNullOrEmpty(msg) && !string.IsNullOrEmpty(exceptionMessage)) {
                msg += ": ";
            }
            msg += exceptionMessage;

            WriteMessage("ERROR", msg);
        }

        /// <summary>
        /// Building full exception information with inner exceptions and stack traces. 
        /// Author: Maxim Yugov (aka Akeloya).
        /// </summary>
        /// <param name="e">Current exception</param>
        /// <param name="baseIndent">Current line indent to user-frendly exception visualization</param>
        /// <returns>Full exception information string </returns>
        private static string BuildExceptionMessage(Exception e, string baseIndent)
        {
            if (e == null)
                return string.Empty;

            string message = e.Message;
            string indent = baseIndent + "    ";
            if (e.Data != null) {
                message += "\n" + baseIndent + "Exception data:";
                foreach (object key in e.Data.Keys)
                    message += "\n" + indent + e.Data[key];
            }
            message += "\n" + baseIndent + "StackTrace:";
            message += "\n" + baseIndent + (e.StackTrace == null ? string.Empty : e.StackTrace.Replace("\n", "\n" + indent));
            message += BuildExceptionMessage(e.InnerException, indent);
            return message;
        }

        #region Helper

        private class LegacyLogHelper : ILogger
        {
            public LegacyLogHelper()
            {
            }

            public void WriteDebug(string msg)
            {
                Logger.WriteInfo(msg);
            }

            public void WriteDebug(string str, params object[] args)
            {
                WriteDebug(string.Format(str, args));
            }

            public void WriteInfo(string msg)
            {
                Logger.WriteInfo(msg);
            }

            public void WriteInfo(string str, params object[] args)
            {
                WriteInfo(string.Format(str, args));
            }

            public void WriteError(string msg)
            {
                Logger.WriteError(msg);
            }

            public void WriteError(string msg, Exception ex)
            {
                Logger.WriteError(msg, ex);
            }

            public void WriteWarn(string msg)
            {
                Logger.WriteInfo(msg);
            }

            public void WriteWarn(string str, params object[] args)
            {
                WriteInfo(string.Format(str, args));
            }


            public void WriteNumError(int num, Exception ex)
            {
                var err = ex as ReflectionTypeLoadException;
                if (err != null) {
                    foreach (var item in err.LoaderExceptions) {
                        WriteError(item.Message);
                    }
                }
                WriteError("#" + num + " " + ex.Message);
                WriteError(ex.StackTrace);
            }
        }

        #endregion
    }
}
