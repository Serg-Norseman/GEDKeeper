/*
 *  GEDKeeper, the personal genealogical database editor.
 *  Copyright (C) 2009-2026 by Sergey V. Zhdanovskih.
 *
 *  Licensed under the GNU General Public License (GPL) v3.
 *  See LICENSE file in the project root for full license information.
 */

using System;
using System.Collections.Generic;
using System.IO;
using System.Threading.Tasks;
using GKCore;
using GKCore.Design.Graphics;
using GKCore.Design.Views;
using GKCore.Locales;
using Microsoft.Maui.Controls;
using Microsoft.Maui.Devices;
using Microsoft.Maui.Storage;

namespace GKUI.Platform
{
    /// <summary>
    /// The implementation of the contract for working with Xamarin dialogs.
    /// </summary>
    public sealed class XFStdDialogs : IStdDialogs
    {
        public XFStdDialogs()
        {
        }

        public async Task<IColor> SelectColor(IColor color)
        {
            throw new NotSupportedException();
        }

        public async Task<IFont> SelectFont(IFont font)
        {
            throw new NotSupportedException();
        }

        public async Task<string> SelectFolder(string folderPath)
        {
            throw new NotSupportedException();
        }

        public async Task<string> GetOpenFile(string title, string context, string filter,
                                  int filterIndex, string defaultExt)
        {
            await XFAppHost.EnsureAllFilesAccessAsync();

            filter = filter.Replace(',', ';');

            try {
                var customFileType = new FilePickerFileType(new Dictionary<DevicePlatform, IEnumerable<string>> {
                    { DevicePlatform.iOS, ConvertFilePickerFilters(filter, true) },
                    { DevicePlatform.Android, new string[] { } /*ConvertFilePickerFilters(filter, true)*/ },
                });
                var options = new PickOptions {
                    PickerTitle = title,
                    FileTypes = customFileType,
                };

                var res = await FilePicker.PickAsync(options);
                return (res == null) ? string.Empty : res.FullPath;
            } catch {
                // The user canceled or something went wrong
            }

            return string.Empty;
        }

        public async Task<string[]> GetOpenFiles(string title, string context, string filter,
                                  int filterIndex, string defaultExt)
        {
            return Array.Empty<string>();
        }

        public async Task<string> GetSaveFile(string filter)
        {
            return await GetSaveFile("", "", filter, 1, "", "");
        }

        public async Task<string> GetSaveFile(string context, string filter)
        {
            return await GetSaveFile("", context, filter, 1, "", "");
        }

        public async Task<string> GetSaveFile(string title, string context, string filter, int filterIndex, string defaultExt,
                                  string suggestedFileName, bool overwritePrompt = true)
        {
            await XFAppHost.EnsureAllFilesAccessAsync();

            var owner = XFAppHost.GetMainPage();
            string path = XFAppHost.Instance.GetExternalStorageDirectory();
            string fileName = await GetInput(owner, title, suggestedFileName ?? string.Empty);
            if (string.IsNullOrWhiteSpace(fileName)) {
                // the user canceled the input or left it empty
                return string.Empty;
            }
            if (string.IsNullOrEmpty(defaultExt)) {
                // keep the file name exactly as the user entered it
                return Path.Combine(path, fileName);
            }
            return Path.Combine(path, Path.ChangeExtension(fileName, defaultExt));
        }

        private static IEnumerable<string> ConvertFilePickerFilters(string filter, bool withoutDot = false)
        {
            var result = new List<string>();

            var filterParts = filter.Replace("*", "").Split('|');
            int filtersNum = filterParts.Length / 2;
            for (int i = 0; i < filtersNum; i++) {
                int idx = i * 2;
                string name = filterParts[idx];
                string exts = filterParts[idx + 1];

                string[] extensions = exts.Split(new char[] { ',', ';' });
                for (int k = 0; k < extensions.Length; k++) {
                    string ext = extensions[k];
                    if (withoutDot && ext.StartsWith(".")) {
                        ext = ext.Substring(1);
                    }
                    if (ext.Length > 0) {
                        result.Add(ext);
                    }
                }
            }

            return result;
        }

        public async Task ShowAlert(string msg, string title = "")
        {
            await ShowMessage(msg, title);
        }

        public async Task ShowMessage(string msg, string title = "")
        {
            var curPage = XFAppHost.GetMainPage();
            if (curPage == null) return;

            if (string.IsNullOrEmpty(title)) {
                title = GKData.APP_TITLE;
            }

            await curPage.DisplayAlert(title, msg, "Ok");
        }

        public async Task ShowError(string msg, string title = "")
        {
            await ShowMessage(msg, title);
        }

        public async Task<bool> ShowQuestion(string msg, string title = "")
        {
            var curPage = XFAppHost.GetMainPage();
            if (curPage == null) return false;

            if (string.IsNullOrEmpty(title)) {
                title = GKData.APP_TITLE;
            }

            return await curPage.DisplayAlert(title, msg, "Yes", "No");
        }

        public async Task ShowWarning(string msg, string title = "")
        {
            await ShowMessage(msg, title);
        }

        public async Task<string> GetInput(object owner, string prompt, string value)
        {
            var page = owner as Page;
            if (page == null) return string.Empty;

            if (string.IsNullOrWhiteSpace(prompt)) {
                prompt = LangMan.LS(LSID.EnterFileName);
            }

            var title = GKData.APP_TITLE;
            return await page.DisplayPromptAsync(title, prompt, LangMan.LS(LSID.DlgAccept), LangMan.LS(LSID.DlgCancel),
                initialValue: value ?? string.Empty);
        }

        public async Task<string> GetPassword(string prompt)
        {
            throw new NotSupportedException();
        }
    }
}
