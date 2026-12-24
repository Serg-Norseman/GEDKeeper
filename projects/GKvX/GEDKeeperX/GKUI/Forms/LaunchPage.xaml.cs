/*
 *  GEDKeeper, the personal genealogical database editor.
 *  Copyright (C) 2009-2026 by Sergey V. Zhdanovskih.
 *
 *  Licensed under the GNU General Public License (GPL) v3.
 *  See LICENSE file in the project root for full license information.
 */

using System;
using System.Collections.Generic;
using System.Collections.ObjectModel;
using System.IO;
using System.Linq;
using System.Threading.Tasks;
using GKCore;
using GKCore.Controllers;
using GKCore.Locales;
using GKUI.Components;
using GKUI.Platform;
using Microsoft.Maui.Controls;
using Microsoft.Maui.Devices;

namespace GKUI.Forms
{
    public partial class LaunchPage : ContentPage, ILocalizable, IDisplayChangeable
    {
        public ObservableCollection<Grouping> LaunchItems { get; set; }
        public ObservableCollection<Grouping> ServiceItems { get; set; }

        public LaunchPage()
        {
            InitializeComponent();

            ResetView();
        }

        protected override async void OnAppearing()
        {
            base.OnAppearing();

            // the all-files-access check is essential for paired media archives;
            // prompts once per session until the permission is granted
            try {
                await XFAppHost.EnsureAllFilesAccessAsync();
            } catch (Exception ex) {
                Logger.WriteError("LaunchPage.OnAppearing()", ex);
            }
        }

        private void ResetView()
        {
            var launchItems = new List<LaunchItem>
            {
                new LaunchItem(LangMan.LS(LSID.MIFile), LangMan.LS(LSID.MIFileNew), UIHelper.LoadResourceImage("Resources.btn_create_new.gif"), async (item) => {
                    await XFAppHost.Workspace.NewFileAsync();
                }),
                new LaunchItem(LangMan.LS(LSID.MIFile), LangMan.LS(LSID.MIFileLoad), UIHelper.LoadResourceImage("Resources.btn_load.gif"), async (item) => {
                    // the file picker is opened before the window is created, so
                    // a cancelled selection does not leave an empty work window
                    string fileName = await BaseWinController.SelectFileToLoad();
                    if (!string.IsNullOrEmpty(fileName)) {
                        await XFAppHost.Workspace.LoadFileAsync(fileName);
                    }
                }),
                new LaunchItem(LangMan.LS(LSID.MIFile), LangMan.LS(LSID.MIFileSave), UIHelper.LoadResourceImage("Resources.btn_save.gif"), async (item) => {
                    await XFAppHost.Workspace.SaveFileAsync();
                }),
                new LaunchItem(LangMan.LS(LSID.MIFile), LangMan.LS(LSID.MIFileSaveAs), async (item) => {
                    await XFAppHost.Workspace.SaveAsFileAsync();
                }),
                new LaunchItem(LangMan.LS(LSID.MIFile), LangMan.LS(LSID.MIFileProperties), UIHelper.LoadResourceImage("Resources.btn_properties.gif"), async (item) => {
                    var win = await XFAppHost.Workspace.EnsureWindowForContextAsync();
                    if (win != null) await win.Controller.ShowFileProperties();
                }),

                new LaunchItem("Recent", "Sample.ged"), // stub for position hold

                new LaunchItem(LangMan.LS(LSID.MIExport), LangMan.LS(LSID.ExportTable), UIHelper.LoadResourceImage("Resources.btn_excel.gif"), async (item) => {
                    var win = await XFAppHost.Workspace.EnsureWindowForContextAsync();
                    win?.Controller.ExportTable();
                }),
                new LaunchItem(LangMan.LS(LSID.MIExport), LangMan.LS(LSID.FamilyBook), async (item) => {
                    var win = await XFAppHost.Workspace.EnsureWindowForContextAsync();
                    win?.Controller.ExportToFamilyBook();
                }),
                new LaunchItem(LangMan.LS(LSID.MIExport), LangMan.LS(LSID.TreesAlbum), async (item) => {
                    var win = await XFAppHost.Workspace.EnsureWindowForContextAsync();
                    win?.Controller.ExportToTreesAlbum();
                }),

                new LaunchItem(LangMan.LS(LSID.MIHelp), LangMan.LS(LSID.LogView), async (item) => {
                    // the log does not require a database or a work window
                    GKUtils.LoadExtFile(AppHost.GetLogFilename());
                }),
                new LaunchItem(LangMan.LS(LSID.MIHelp), LangMan.LS(LSID.TableOfContents), UIHelper.LoadResourceImage("Resources.btn_help.gif"), async (item) => {
                    AppHost.Instance.ShowHelpTopic("");
                }),
                new LaunchItem(LangMan.LS(LSID.MIHelp), LangMan.LS(LSID.MIAbout), UIHelper.LoadResourceImage("Resources.btn_scroll.gif"), async (item) => {
                    await XFAppHost.GetMainPage()?.ShowAbout();
                }),
            };

            var mruFiles = AppHost.Options.MRUFiles;
            for (int i = 0, num = mruFiles.Count; i < num; i++) {
                string fn = mruFiles[i].FileName;

                // only the file name is shown; the action keeps the full path
                string title = Path.GetFileName(fn);
                launchItems.Add(new LaunchItem("Recent", title, async (item) => {
                    // cache-copy paths from previous picks are dead ends: re-pick
                    if (XFAppHost.IsAppCachePath(fn) || !File.Exists(fn)) {
                        string fileName = await BaseWinController.SelectFileToLoad();
                        if (!string.IsNullOrEmpty(fileName)) {
                            await XFAppHost.Workspace.LoadFileAsync(fileName);
                        }
                        return;
                    }

                    await XFAppHost.Workspace.LoadFileAsync(fn);
                }));
            }

            var servicesItems = new List<LaunchItem>() {
                new LaunchItem(LangMan.LS(LSID.MIPedigree), LangMan.LS(LSID.MIMap), UIHelper.LoadResourceImage("Resources.btn_maps.png"), async (item) => {
                    var win = await XFAppHost.Workspace.EnsureWindowForContextAsync();
                    win?.Controller.ShowMap();
                }),
                new LaunchItem(LangMan.LS(LSID.MIPedigree), LangMan.LS(LSID.RelationshipCalculator), async (item) => {
                    var win = await XFAppHost.Workspace.EnsureWindowForContextAsync();
                    win?.Controller.ShowRelationshipCalculator();
                }),
                new LaunchItem(LangMan.LS(LSID.MIPedigree), LangMan.LS(LSID.MIStats), UIHelper.LoadResourceImage("Resources.btn_chart.gif"), async (item) => {
                    var win = await XFAppHost.Workspace.EnsureWindowForContextAsync();
                    win?.Controller.ShowStats();
                }),

                new LaunchItem(LangMan.LS(LSID.MIService), LangMan.LS(LSID.MIOrganizer), UIHelper.LoadResourceImage("Resources.btn_organizer.gif"), async (item) => {
                    var win = await XFAppHost.Workspace.EnsureWindowForContextAsync();
                    win?.Controller.ShowOrganizer();
                }),
                new LaunchItem(LangMan.LS(LSID.MIService), LangMan.LS(LSID.Slideshow), UIHelper.LoadResourceImage("Resources.btn_slideshow.png"), async (item) => {
                    var win = await XFAppHost.Workspace.EnsureWindowForContextAsync();
                    win?.Controller.ShowSlideshow();
                }),
                new LaunchItem(LangMan.LS(LSID.MIService), LangMan.LS(LSID.MIOptions), UIHelper.LoadResourceImage("Resources.btn_tools.gif"), async (item) => {
                    var win = await XFAppHost.Workspace.EnsureWindowForContextAsync();
                    AppHost.Instance.ShowOptions(win);
                }),

                new LaunchItem(LangMan.LS(LSID.MITreeTools), LangMan.LS(LSID.TreeCompare), async (item) => {
                    var win = await XFAppHost.Workspace.EnsureWindowForContextAsync();
                    win?.Controller.ShowTreeCompare();
                }),
                new LaunchItem(LangMan.LS(LSID.MITreeTools), LangMan.LS(LSID.TreeMerge), async (item) => {
                    var win = await XFAppHost.Workspace.EnsureWindowForContextAsync();
                    win?.Controller.ShowTreeMerge();
                }),
                new LaunchItem(LangMan.LS(LSID.MITreeTools), LangMan.LS(LSID.TreeSplit), async (item) => {
                    var win = await XFAppHost.Workspace.EnsureWindowForContextAsync();
                    win?.Controller.ShowTreeSplit();
                }),
                new LaunchItem(LangMan.LS(LSID.MITreeTools), LangMan.LS(LSID.MergeDuplicates), async (item) => {
                    var win = await XFAppHost.Workspace.EnsureWindowForContextAsync();
                    if (win != null) BaseController.ShowRecMerge(win, win, null, null);
                }),
                new LaunchItem(LangMan.LS(LSID.MITreeTools), LangMan.LS(LSID.FragmentSearch), async (item) => {
                    var win = await XFAppHost.Workspace.EnsureWindowForContextAsync();
                    win?.Controller.ShowFamilyGroups();
                }),
                new LaunchItem(LangMan.LS(LSID.MITreeTools), LangMan.LS(LSID.TreeCheck), async (item) => {
                    var win = await XFAppHost.Workspace.EnsureWindowForContextAsync();
                    win?.Controller.ShowTreeCheck();
                }),
                new LaunchItem(LangMan.LS(LSID.MITreeTools), LangMan.LS(LSID.PatriarchsSearch), async (item) => {
                    var win = await XFAppHost.Workspace.EnsureWindowForContextAsync();
                    win?.Controller.ShowPatSearch();
                }),
                new LaunchItem(LangMan.LS(LSID.MITreeTools), LangMan.LS(LSID.PlacesManager), async (item) => {
                    var win = await XFAppHost.Workspace.EnsureWindowForContextAsync();
                    win?.Controller.ShowPlacesManager();
                }),
            };

            BindingContext = this;

            var orientation = DeviceDisplay.MainDisplayInfo.Orientation;
            if (orientation == DisplayOrientation.Landscape) {
                LaunchItems = PrepareItems(launchItems);
                ServiceItems = PrepareItems(servicesItems);

                launchList.IsVisible = true;
                servicesList.IsVisible = true;
            } else {
                launchItems.AddRange(servicesItems);

                LaunchItems = PrepareItems(launchItems);
                ServiceItems = null;

                launchList.IsVisible = true;
                servicesList.IsVisible = false;
            }

            var recent = LaunchItems.FirstOrDefault(x => x.Name == "Recent");
            if (recent != null) {
                var stubItem = recent.FirstOrDefault(x => x.Title == "Sample.ged");
                if (stubItem != null) {
                    recent.Remove(stubItem);
                }
            }

            launchList.ItemsSource = LaunchItems;
            servicesList.ItemsSource = ServiceItems;
        }

        private async void lv_ItemSelected(object sender, SelectedItemChangedEventArgs e)
        {
            try {
                var item = e.SelectedItem as LaunchItem;
                ((ListView)sender).SelectedItem = null;
                item?.Action?.Invoke(item);
            } catch (Exception ex) {
                await AppHost.StdDialogs.ShowError(ex.Message);
            }
        }

        private static ObservableCollection<Grouping> PrepareItems(List<LaunchItem> items)
        {
            var groups = items.GroupBy(p => p.Group).Select(g => new Grouping(g.Key, g));
            return new ObservableCollection<Grouping>(groups);
        }

        internal static BaseWinSDI GetBaseWin()
        {
            var result = XFAppHost.Workspace.CurrentWindow;
            return result;
        }

        public void SetLocale()
        {
            ResetView();
        }

        void IDisplayChangeable.OnDisplayChanged(DisplayInfo displayInfo)
        {
            ResetView();
        }
    }

    public class Grouping : ObservableCollection<LaunchItem>
    {
        public string Name { get; private set; }
        public Grouping(string name, IEnumerable<LaunchItem> items)
        {
            Name = name;
            foreach (var item in items)
                Items.Add(item);
        }
    }

    public class LaunchItem
    {
        public string Group { get; private set; }
        public string Title { get; private set; }
        public ImageSource Image { get; private set; }
        public Func<LaunchItem, Task> Action { get; private set; }


        public LaunchItem(string group, string title)
        {
            Group = group;
            Title = title;
        }

        public LaunchItem(string group, string title, ImageSource image)
        {
            Group = group;
            Title = title;
            Image = image;
        }

        public LaunchItem(string group, string title, Func<LaunchItem, Task> action)
        {
            Group = group;
            Title = title;
            Action = action;
        }

        public LaunchItem(string title, Func<LaunchItem, Task> action)
        {
            Title = title;
            Action = action;
        }

        public LaunchItem(string group, string title, ImageSource image, Func<LaunchItem, Task> action)
        {
            Group = group;
            Title = title;
            Image = image;
            Action = action;
        }
    }
}
