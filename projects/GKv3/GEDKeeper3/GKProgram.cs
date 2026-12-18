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
using Eto.Forms;
using GKCore;
using GKCore.Utilities;
using GKUI.Platform;

[assembly: AssemblyTitle("GEDKeeper3")]
[assembly: AssemblyDescription("")]
[assembly: AssemblyProduct(GKData.APP_TITLE)]
[assembly: AssemblyCopyright(GKData.APP_COPYRIGHT)]
[assembly: AssemblyVersion(GKData.APP_VERSION_3X)]
[assembly: AssemblyCulture("")]

#if DEBUG
[assembly: AssemblyConfiguration("Debug")]
#elif RELEASE
[assembly: AssemblyConfiguration("Release")]
#endif

namespace GEDKeeper3
{
    /// <summary>
    /// The main startup class of application.
    /// </summary>
    public static class GKProgram
    {
        [STAThread]
        public static void Main(string[] args)
        {
#if OS_MSWIN
            if (ShellLinkTool.HasArg(args)) {
                ShellLinkTool.CreateShortcut();
                return;
            }
#endif

            PreloadMagickNative();

            EtoAppHost.Startup(args);

            var application = new Application();
            application.UnhandledException += (_, eventArgs) => {
                var ex = eventArgs.ExceptionObject as Exception ??
                          new Exception(eventArgs.ExceptionObject?.ToString());
                Logger.WriteError(string.Format("Unhandled exception (IsTerminating={0}):", eventArgs.IsTerminating), ex);
            };
            EtoAppStyles.InitPlatformHandlers(application);

            using (var tracker = new SingleInstanceTracker(GKData.APP_TITLE, AppHost.GetSingleInstanceEnforcer)) {
                if (tracker.IsFirstInstance) {
                    AppHost.InitSettings();
                    var appHost = (EtoAppHost)AppHost.Instance;
                    appHost.Init(args, false).SafeFireAndForget();
                    application.Run();
                } else {
                    tracker.SendMessageToFirstInstance(args);
                }
            }
        }

        /// <summary>
        /// Linux: Magick.Native has GLib statically linked in. When the native is loaded
        /// later, on the first uncached image (image pipeline), its ELF constructor
        /// re-runs the GLib type system init on top of the already-initialized system
        /// GLib of the Gtk host and aborts the whole process: "cannot register existing
        /// type 'gchar'" + assertion in _g_value_types_init.
        /// Preloading the native here, before Eto/Gtk initializes, lets its private GLib
        /// start in isolation (dlopen is RTLD_LOCAL by default and there is no GLib in
        /// the global scope yet); the later system GLib initialization is not affected.
        /// If the preload fails, the behavior falls back to the current one.
        /// </summary>
        private static void PreloadMagickNative()
        {
            if (!RuntimeInformation.IsOSPlatform(OSPlatform.Linux)) {
                return;
            }

            // the native file name depends on the architecture of the runtime build
            string[] nativeNames = new string[] {
                "Magick.Native-Q8-x64.dll.so",
                "Magick.Native-Q8-arm64.dll.so"
            };

            foreach (string nativeName in nativeNames) {
                string nativePath = Path.Combine(AppContext.BaseDirectory, nativeName);

                if (File.Exists(nativePath)) {
                    try {
                        NativeLibrary.Load(nativePath);
                    } catch (Exception ex) {
                        Logger.WriteError("GKProgram.PreloadMagickNative()", ex);
                    }
                    break;
                }
            }
        }
    }
}
