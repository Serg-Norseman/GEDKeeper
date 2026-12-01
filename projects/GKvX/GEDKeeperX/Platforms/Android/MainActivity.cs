/*
 *  GEDKeeper, the personal genealogical database editor.
 *  Copyright (C) 2009-2026 by Sergey V. Zhdanovskih.
 *
 *  Licensed under the GNU General Public License (GPL) v3.
 *  See LICENSE file in the project root for full license information.
 */

using Android.App;
using Android.Content;
using Android.Content.PM;
using Android.OS;
using GKUI;
using GKUI.Platform;
using Microsoft.Maui;

namespace GEDKeeperX.Droid
{
    [Activity(Label = "GEDKeeperX", Theme = "@style/Maui.MainTheme.NoActionBar", MainLauncher = true,
          ConfigurationChanges =
            ConfigChanges.ScreenSize | ConfigChanges.Orientation | ConfigChanges.UiMode |
            ConfigChanges.ScreenLayout | ConfigChanges.SmallestScreenSize | ConfigChanges.Density, ScreenOrientation = ScreenOrientation.FullSensor)]
    public class MainActivity : MauiAppCompatActivity, IPlatformSpecifics
    {
        protected override void OnCreate(Bundle? savedInstanceState)
        {
            base.OnCreate(savedInstanceState);

            // App.StartUp passes null: the activity does not exist yet at that moment
            XFAppHost.SetPlatformSpecifics(this);

            //LoadApplication(new GKUI.App(this));
        }

        public override void OnRequestPermissionsResult(int requestCode, string[] permissions, Permission[] grantResults)
        {
            base.OnRequestPermissionsResult(requestCode, permissions, grantResults);
        }

        void IPlatformSpecifics.CloseApplication()
        {
            FinishAffinity();
        }

        string IPlatformSpecifics.GetExternalStorageDirectory()
        {
            return Android.OS.Environment.GetExternalStoragePublicDirectory(Android.OS.Environment.DirectoryDownloads).AbsolutePath;
        }

        bool IPlatformSpecifics.HasAllFilesAccess
        {
            get { return Android.OS.Environment.IsExternalStorageManager; }
        }

        void IPlatformSpecifics.ShowAllFilesAccessSettings()
        {
            try {
                var intent = new Intent(Android.Provider.Settings.ActionManageAppAllFilesAccessPermission);
                intent.SetData(Android.Net.Uri.Parse("package:" + PackageName));
                StartActivity(intent);
            } catch (System.Exception) {
                // some devices don't resolve the per-package action
                var intent = new Intent(Android.Provider.Settings.ActionManageAllFilesAccessPermission);
                StartActivity(intent);
            }
        }
    }
}
