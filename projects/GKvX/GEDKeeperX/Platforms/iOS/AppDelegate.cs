/*
 *  GEDKeeper, the personal genealogical database editor.
 *  Copyright (C) 2009-2026 by Sergey V. Zhdanovskih.
 *
 *  Licensed under the GNU General Public License (GPL) v3.
 *  See LICENSE file in the project root for full license information.
 */

using System;
using System.Threading;
using Foundation;
using GKUI;
using Microsoft.Maui;
using Microsoft.Maui.Hosting;
using UIKit;

namespace GEDKeeperX.iOS
{
    // The UIApplicationDelegate for the application. This class is responsible for launching the 
    // User Interface of the application, as well as listening (and optionally responding) to 
    // application events from iOS.
    [Register("AppDelegate")]
    public partial class AppDelegate : MauiUIApplicationDelegate, IPlatformSpecifics
    {
        //
        // This method is invoked when the application has loaded and is ready to run. In this 
        // method you should instantiate the window, load the UI into it and then make the window
        // visible.
        //
        // You have 17 seconds to return from this method, or iOS will terminate your application.
        //
        public override bool FinishedLaunching(UIApplication app, NSDictionary options)
        {
            //global::Xamarin.Forms.Forms.Init();
            //LoadApplication(new GKUI.App(this));

            return base.FinishedLaunching(app, options);
        }

        protected override MauiApp CreateMauiApp()
        {
            throw new NotImplementedException();
        }

        void IPlatformSpecifics.CloseApplication()
        {
            Thread.CurrentThread.Abort();
        }

        string IPlatformSpecifics.GetExternalStorageDirectory()
        {
            throw new NotImplementedException();
        }

        bool IPlatformSpecifics.HasAllFilesAccess
        {
            get { return false; }
        }

        void IPlatformSpecifics.ShowAllFilesAccessSettings()
        {
            // not supported on iOS
        }
    }
}
