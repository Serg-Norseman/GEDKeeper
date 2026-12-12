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
using System.Runtime.InteropServices;
using GKCore;
using GKCore.Design.Graphics;
using GKCore.Locales;
using GKCore.Plugins;

[assembly: AssemblyTitle("GKDocScannerPlugin")]
[assembly: AssemblyDescription("GEDKeeper DocScanner plugin")]
[assembly: AssemblyProduct("GEDKeeper")]
[assembly: AssemblyCopyright("Copyright © 2026 by Sergey V. Zhdanovskih")]
[assembly: AssemblyVersion("0.1.0.0")]
[assembly: AssemblyCulture("")]

#if DEBUG
[assembly: AssemblyConfiguration("Debug")]
#elif RELEASE
[assembly: AssemblyConfiguration("Release")]
#endif

namespace GKDocScannerPlugin
{
    public enum PLS
    {
        Title = 1,
        SelectImage,
        Language,
        Recognize,
        Models,
        ModelsTooltip,
        Processing,
        ResultHint,
        NoText,
        SelectScan,
        ImagesFilter,
        LoadImageError,
        OcrError,
        ModelFileMissing,
        ModelsDlgTitle,
        Download,
        Close,
        Downloading,
        DownloadDone,
        DownloadError,
        ModelsJsonMissing,
        Installed,
        NotInstalled,
        LangPetr,
        LangRus,
        LangEng,
    }

    public sealed class Plugin : OrdinaryPlugin
    {
        private string fDisplayName = "GKDocScannerPlugin";
        private ILangMan fLangMan;

        public override string DisplayName { get { return fDisplayName; } }
        public override ILangMan LangMan { get { return fLangMan; } }
        public override IImage Icon { get { return null; } }
        public override PluginCategory Category { get { return PluginCategory.Common; } }

        private DocScannerFrm fForm;


        protected override void Dispose(bool disposing)
        {
            if (disposing) {
                CloseForm();
            }
            base.Dispose(disposing);
        }

        internal void CloseForm()
        {
            if (fForm != null) {
                var frm = fForm;
                fForm = null;
                frm.Close();
            }
        }

        public override void Execute()
        {
            if (fForm == null) {
                fForm = new DocScannerFrm(this);
                fForm.Show();
            } else {
                CloseForm();
            }
        }

        public override void OnLanguageChange()
        {
            try {
                fLangMan = Host.CreateLangMan(this);
                fDisplayName = fLangMan.LS(PLS.Title);

                if (fForm != null) fForm.SetLocale();
            } catch (Exception ex) {
                Logger.WriteError("GKDocScannerPlugin.OnLanguageChange()", ex);
            }
        }

        public override bool Startup(IHost host)
        {
            bool result = base.Startup(host);
            try {
                PreloadNativeLibraries();
            } catch (Exception ex) {
                Logger.WriteError("GKDocScannerPlugin.Startup()", ex);
                result = false;
            }
            return result;
        }

        public override bool Shutdown()
        {
            bool result = true;
            try {
                CloseForm();
            } catch (Exception ex) {
                Logger.WriteError("GKDocScannerPlugin.Shutdown()", ex);
                result = false;
            }
            return result;
        }


        /// <summary>
        /// The NuGet package copies the native Tesseract libraries into the
        /// x64/x86 subfolders of the output, which are not probed by the main
        /// application. We preload them explicitly, so subsequent P/Invokes
        /// resolve them by module name.
        /// </summary>
        private static void PreloadNativeLibraries()
        {
            string asmDir = Path.GetDirectoryName(typeof(Plugin).Assembly.Location);
            if (string.IsNullOrEmpty(asmDir)) return;

            string arch = Environment.Is64BitProcess ? "x64" : "x86";
            foreach (string dll in new string[] { "leptonica-1.82.0.dll", "tesseract50.dll" }) {
                string libPath = Path.Combine(asmDir, arch, dll);
                if (File.Exists(libPath)) {
                    NativeLibrary.TryLoad(libPath, out _);
                }
            }
        }
    }
}
