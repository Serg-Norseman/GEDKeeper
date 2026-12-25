/*
 *  GEDKeeper, the personal genealogical database editor.
 *  Copyright (C) 2009-2026 by Sergey V. Zhdanovskih.
 *
 *  Licensed under the GNU General Public License (GPL) v3.
 *  See LICENSE file in the project root for full license information.
 */

using System;
using System.Collections.Generic;
using System.Text;
using System.Threading;
using System.Threading.Tasks;
using GKCore;
using GKCore.Charts;
using GKCore.Design;
using GKCore.Design.Graphics;
using GKCore.Design.Views;
using GKCore.Locales;
using GKCore.Utilities;
using GKCore.Validation;
using GKUI.Components;
using GKUI.Forms;
using GKUI.Platform.Handlers;
using Microsoft.Maui.ApplicationModel;
using Microsoft.Maui.ApplicationModel.DataTransfer;
using Microsoft.Maui.Controls;
using Microsoft.Maui.Devices;
using Microsoft.Maui.Storage;
using ITimer = GKCore.ITimer;
using IView = GKCore.Design.IView;
using IWindow = GKCore.Design.IWindow;
using XFIKCheckBox = GKUI.Components.CheckBox;
using XFIKRadioButton = GKUI.Components.RadioButton;

namespace GKUI.Platform
{
    /// <summary>
    /// The main implementation of the platform-specific application's host for
    /// XamarinForms.
    /// </summary>
    public sealed class XFAppHost : AppHost
    {
        private readonly AppWorkspace fWorkspace;

        /// <summary>
        /// The session workspace: shared base context and the current work window.
        /// </summary>
        public static AppWorkspace Workspace
        {
            get { return ((XFAppHost)Instance).fWorkspace; }
        }

        static XFAppHost()
        {
            SetAppSign("GEDKeeperX");
        }

        public XFAppHost()
        {
            fWorkspace = new AppWorkspace(this);
        }

        public override async Task<IBaseWindow> CreateBase(string fileName)
        {
            return await fWorkspace.LoadFileAsync(fileName);
        }

        public override IBaseWindow GetCurrentFile(bool extMode = false)
        {
            return fWorkspace.CurrentWindow;
        }

        public static NavigationPage GetNavPage()
        {
            return GetMainPage()?.NavigationPage;
        }

        public static MainPage GetMainPage()
        {
            return Application.Current.Windows[0].Page as MainPage;
        }

        private static Page GetCurrentPage()
        {
            var navPage = GetNavPage();
            return (navPage == null) ? null : navPage.CurrentPage;
        }

        public override IForm GetActiveForm()
        {
            var form = GetCurrentPage() as IForm;
            return form;
        }

        public override IWindow GetActiveWindow()
        {
            var window = GetCurrentPage() as IWindow;
            return window;
        }

        public override async Task<bool> ShowModalAsync(ICommonDialog dialog, IView owner, bool keepModeless = false)
        {
            var xfModal = dialog as CommonDialog;
            if (xfModal == null) return false;

            // work checked!
            await GetMainPage().Navigation.PushModalAsync(xfModal);

            // idle moment right after the modal page is rendered: the progress
            // line moves into the modal's window, so works started from the
            // dialog keep the line visible above it
            XFProgressOverlay.EnsureAttached(xfModal);

            bool result = await xfModal.DialogResultTask;

            // the modal is closed: return the line to the host window
            XFProgressOverlay.EnsureAttached(GetTopmostPage());

            return result;
        }

        public override async void OpenURL(string uriString)
        {
            await Launcher.TryOpenAsync(new Uri(uriString));
        }

        public override IEnumerable<T> GetRunningForms<T>()
        {
            var match = fWorkspace.CurrentWindow as T;
            if (match != null) {
                yield return match;
            }
        }

        protected override bool AutoCreateBaseAtStartup => false;

        protected override void UpdateLang()
        {
            var mainPage = GetMainPage();
            if (mainPage != null) {
                mainPage.SetLocale();

                if (mainPage.Flyout is MenuPage menuPage) {
                    menuPage.SetLocale();
                }

                // Detail is a NavigationPage; all localizable pages (LaunchPage,
                // the work window) live in its stack
                var navPage = mainPage.NavigationPage;
                if (navPage != null) {
                    foreach (var page in navPage.Navigation.NavigationStack) {
                        if (page is ILocalizable localizable) {
                            localizable.SetLocale();
                        }
                    }
                }
            }

            base.UpdateLang();
        }

        public override ITimer CreateTimer(double msInterval, EventHandler elapsedHandler)
        {
            var result = new XFUITimer(msInterval, elapsedHandler);
            return result;
        }

        public override void Quit()
        {
            fWorkspace.Shutdown();
            fPlatformSpecifics?.CloseApplication();
        }

        private static Page GetTopmostPage()
        {
            try {
                var mainPage = GetMainPage();
                if (mainPage == null) return null;

                var modalStack = mainPage.Navigation.ModalStack;
                for (int i = modalStack.Count - 1; i >= 0; i--) {
                    var modal = modalStack[i];
                    if (modal != null) return modal;
                }

                return mainPage.NavigationPage?.CurrentPage;
            } catch {
                return null;
            }
        }

        private static IProgressController GetProgressController()
        {
            return XFProgressController.Instance;
        }

        public override bool ExecuteWork(ProgressStart proc, string title = "")
        {
            try {
                // the line must already live in the topmost window at idle time
                XFProgressOverlay.EnsureAttached(GetTopmostPage());

                Exception workError = null;
                var workerThread = new Thread((obj) => {
                    try {
                        proc((IProgressController)obj);
                    } catch (Exception ex) {
                        // an uncaught exception on a raw thread kills the process
                        workError = ex;
                        Logger.WriteError("ExecuteWork.worker", ex);
                    }
                });

                try {
                    workerThread.Start(GetProgressController());

                    // Join() blocks the UI thread for the duration of the work,
                    // which de-facto blocks the screen (as the modal progress
                    // dialog does on desktop). The progress line is a
                    // SurfaceView redrawn right from the worker thread, so it
                    // stays live.
                    workerThread.Join();
                } finally {
                    XFProgressOverlay.Reset();
                }

                return (workError == null);
            } catch (Exception ex) {
                Logger.WriteError("ExecuteWork()", ex);
                return false;
            }
        }

        public override string GetExternalStorageDirectory()
        {
            return fPlatformSpecifics?.GetExternalStorageDirectory();
        }

        public override bool HasFeatureSupport(Feature feature)
        {
            bool result = false;

            switch (feature) {
                case Feature.GridCellFormat:
                    result = true; // [Q?]
                    break;

                case Feature.InternetProxy:
                    result = false; // [Accepted]
                    break;

                case Feature.MediaPlayer:
                    result = false; // [Accepted]
                    break;

                case Feature.RecentFilesLoad:
                    result = false; // [Q?]
                    break;

                case Feature.Themes:
                    result = false; // [Accepted]
                    break;

                case Feature.OverwritePrompt:
                    result = false; // [Q?]
                    break;

                case Feature.EmbeddedLocales:
                case Feature.Mobile:
                case Feature.Graphics:
                    result = true; // [Accepted]
                    break;

                case Feature.DesktopV2:
                case Feature.DesktopV3:
                    result = false;
                    break;
            }

            return result;
        }

        public override void SetClipboardText(string text)
        {
            Clipboard.SetTextAsync(text);
        }

        public override void Invoke(Action action)
        {
            action();
        }

        #region Bootstrapper

        /// <summary>
        /// This function implements initialization of IoC-container for XamarinForms presentation.
        /// </summary>
        public static void ConfigureBootstrap()
        {
            // support for legacy encodings
            Encoding.RegisterProvider(CodePagesEncodingProvider.Instance);

            var appHost = new XFAppHost();
            var container = AppHost.Container;

            if (container == null)
                throw new ArgumentNullException("container");

            container.Reset();
            ValidationFactory.InitGDMValidators();

            // controls and other
            container.Register<IStdDialogs, XFStdDialogs>(LifeCycle.Singleton);
            container.Register<IGraphicsProvider, XFGfxProvider>(LifeCycle.Singleton);
            container.Register<ITreeChart, TreeChartBox>(LifeCycle.Transient);

            // dialogs
            container.Register<IAboutDlg, AboutPage>(LifeCycle.Transient);
            container.Register<IAddressEditDlg, AddressEditDlg>(LifeCycle.Transient);
            container.Register<IAssociationEditDlg, AssociationEditDlg>(LifeCycle.Transient);
            container.Register<IBaseWindow, BaseWinSDI>(LifeCycle.Transient);
            container.Register<ICircleChartWin, CircleChartWin>(LifeCycle.Transient);
            container.Register<ICommunicationEditDlg, CommunicationEditDlg>(LifeCycle.Transient);
            container.Register<ICommonFilterDlg, CommonFilterDlg>(LifeCycle.Transient);
            container.Register<IDayTipsDlg, DayTipsDlg>(LifeCycle.Transient);
            container.Register<IEventEditDlg, EventEditDlg>(LifeCycle.Transient);
            container.Register<IFamilyEditDlg, FamilyEditDlg>(LifeCycle.Transient);
            container.Register<IFilePropertiesDlg, FilePropertiesDlg>(LifeCycle.Transient);
            container.Register<IFragmentSearchDlg, TTFamilyGroupsDlg>(LifeCycle.Transient);
            container.Register<IGroupEditDlg, GroupEditDlg>(LifeCycle.Transient);
            container.Register<ILocationEditDlg, LocationEditDlg>(LifeCycle.Transient);
            container.Register<ILocationNameEditDlg, LocationNameEditDlg>(LifeCycle.Transient);
            container.Register<ILocationLinkEditDlg, LocationLinkEditDlg>(LifeCycle.Transient);
            container.Register<IMapsViewerWin, MapsViewerWin>(LifeCycle.Transient);
            container.Register<IMediaEditDlg, MediaEditDlg>(LifeCycle.Transient);
            container.Register<IMediaFileEditDlg, MediaFileEditDlg>(LifeCycle.Transient);
            container.Register<IMediaViewerWin, MediaViewerWin>(LifeCycle.Transient);
            container.Register<INameEditDlg, NameEditDlg>(LifeCycle.Transient);
            container.Register<INoteEditDlg, NoteEditDlg>(LifeCycle.Transient);
            container.Register<IOptionsDlg, OptionsDlg>(LifeCycle.Transient);
            container.Register<IOrganizerWin, OrganizerWin>(LifeCycle.Transient);
            container.Register<IParentsEditDlg, ParentsEditDlg>(LifeCycle.Transient);
            container.Register<IPatriarchsSearchDlg, TTPatSearchDlg>(LifeCycle.Transient);
            container.Register<IPatriarchsViewer, PatriarchsViewerWin>(LifeCycle.Transient);
            container.Register<IPersonsFilterDlg, PersonsFilterDlg>(LifeCycle.Transient);
            container.Register<IPlacesManagerDlg, TTPlacesManagerDlg>(LifeCycle.Transient);
            container.Register<IPersonalNameEditDlg, PersonalNameEditDlg>(LifeCycle.Transient);
            container.Register<IPersonEditDlg, PersonEditDlg>(LifeCycle.Transient);
            container.Register<IPortraitSelectDlg, PortraitSelectDlg>(LifeCycle.Transient);
            container.Register<IRecMergeDlg, TTRecMergeDlg>(LifeCycle.Transient);
            container.Register<IRecordSelectDialog, RecordSelectDlg>(LifeCycle.Transient);
            container.Register<IRelationshipCalculatorDlg, RelationshipCalculatorDlg>(LifeCycle.Transient);
            container.Register<IRepositoryEditDlg, RepositoryEditDlg>(LifeCycle.Transient);
            container.Register<IResearchEditDlg, ResearchEditDlg>(LifeCycle.Transient);
            container.Register<ISexCheckDlg, SexCheckDlg>(LifeCycle.Transient);
            container.Register<ISourceCitEditDlg, SourceCitEditDlg>(LifeCycle.Transient);
            container.Register<ISourceEditDlg, SourceEditDlg>(LifeCycle.Transient);
            container.Register<ISlideshowWin, SlideshowWin>(LifeCycle.Transient);
            container.Register<IStatisticsWin, StatisticsWin>(LifeCycle.Transient);
            container.Register<ITaskEditDlg, TaskEditDlg>(LifeCycle.Transient);
            container.Register<ITreeChartWin, TreeChartWin>(LifeCycle.Transient);
            container.Register<ITreeCheckDlg, TTTreeCheckDlg>(LifeCycle.Transient);
            container.Register<ITreeCompareDlg, TTTreeCompareDlg>(LifeCycle.Transient);
            container.Register<ITreeFilterDlg, TreeFilterDlg>(LifeCycle.Transient);
            container.Register<ITreeMergeDlg, TTTreeMergeDlg>(LifeCycle.Transient);
            container.Register<ITreeSplitDlg, TTTreeSplitDlg>(LifeCycle.Transient);
            container.Register<IUserRefEditDlg, UserRefEditDlg>(LifeCycle.Transient);
            container.Register<IRecordInfoDlg, RecordInfoDlg>(LifeCycle.Transient);
            container.Register<IFARDlg, FindAndReplaceDlg>(LifeCycle.Transient);
            container.Register<IEventDefEditDlg, EventDefEditDlg>(LifeCycle.Transient);
            container.Register<ISourceCallNumberEditDlg, SourceCallNumberEditDlg>(LifeCycle.Transient);
            container.Register<IRepositoryCitEditDlg, RepositoryCitEditDlg>(LifeCycle.Transient);

            ControlsManager.RegisterHandlerType(typeof(Button), typeof(ButtonHandler));
            ControlsManager.RegisterHandlerType(typeof(XFIKCheckBox), typeof(CheckBoxHandler));
            ControlsManager.RegisterHandlerType(typeof(Editor), typeof(TextAreaHandler));
            ControlsManager.RegisterHandlerType(typeof(Entry), typeof(TextBoxHandler));
            ControlsManager.RegisterHandlerType(typeof(Label), typeof(LabelHandler));
            ControlsManager.RegisterHandlerType(typeof(HyperLabel), typeof(LabelHandler));
            ControlsManager.RegisterHandlerType(typeof(NumericStepper), typeof(NumericBoxHandler));
            ControlsManager.RegisterHandlerType(typeof(ProgressBar), typeof(ProgressBarHandler));
            ControlsManager.RegisterHandlerType(typeof(XFIKRadioButton), typeof(RadioButtonHandler));
            ControlsManager.RegisterHandlerType(typeof(TabPage), typeof(TabPageHandler));
            ControlsManager.RegisterHandlerType(typeof(GKTabControl), typeof(TabControlHandler));
            ControlsManager.RegisterHandlerType(typeof(GKTreeView), typeof(TreeViewHandler));
            ControlsManager.RegisterHandlerType(typeof(MenuItem), typeof(MenuItemHandler));
            ControlsManager.RegisterHandlerType(typeof(GroupBox), typeof(GroupBoxHandler));
            ControlsManager.RegisterHandlerType(typeof(ToolbarItem), typeof(ToolbarItemHandler));
            ControlsManager.RegisterHandlerType(typeof(GKComboBox), typeof(PickerHandler));
            ControlsManager.RegisterHandlerType(typeof(LogChart), typeof(LogChartHandler));
            ControlsManager.RegisterHandlerType(typeof(GKDateBox), typeof(DateBoxHandler));
        }

        #endregion

        private static IPlatformSpecifics fPlatformSpecifics;

        public static void Startup(IPlatformSpecifics platformSpecifics)
        {
            fPlatformSpecifics = platformSpecifics;

            ConfigureBootstrap();
#if DEBUG
            // Mobile debug builds: fresh log on each launch; release keeps appending.
            Logger.Init(GetLogFilename(), true);
#else
            Logger.Init(GetLogFilename());
#endif
            LogSysInfo();
        }

        /// <summary>
        /// Registers the platform specifics after the activity is created
        /// (App.StartUp passes null, because the activity does not exist yet).
        /// </summary>
        public static void SetPlatformSpecifics(IPlatformSpecifics platformSpecifics)
        {
            fPlatformSpecifics = platformSpecifics;
        }

        private static bool fAllFilesAccessPromptShown;

        /// <summary>
        /// Android 11+: without the 'all files access' permission the system file
        /// picker copies a picked file into the app cache, so a paired media archive
        /// (a zip next to the database file) stays unreachable. Prompts once per
        /// session to open the system settings; answering "no" keeps the previous
        /// cache-copy behavior.
        /// </summary>
        public static async Task EnsureAllFilesAccessAsync()
        {
            if (DeviceInfo.Platform != DevicePlatform.Android) return;

            if (fPlatformSpecifics == null) {
                Logger.WriteInfo("AllFilesAccess: platform specifics are not initialized yet");
                return;
            }

            if (fPlatformSpecifics.HasAllFilesAccess) return;
            if (fAllFilesAccessPromptShown) return;
            fAllFilesAccessPromptShown = true;

            Logger.WriteInfo("AllFilesAccess: the permission is missing, prompting the user");
            bool openSettings = await AppHost.StdDialogs.ShowQuestion(LangMan.LS(LSID.AllFilesAccessNeeded));
            if (openSettings) {
                Logger.WriteInfo("AllFilesAccess: opening the system settings");
                fPlatformSpecifics.ShowAllFilesAccessSettings();
            }
        }

        /// <summary>
        /// Android: paths returned by the system file picker without the 'all files
        /// access' permission point into the app cache (a one-off copy of the picked
        /// file); such paths are dead ends for a database and must be re-picked.
        /// </summary>
        public static bool IsAppCachePath(string path)
        {
            if (string.IsNullOrEmpty(path)) return false;

            string cacheDir = FileSystem.CacheDirectory;
            if (!string.IsNullOrEmpty(cacheDir) && path.StartsWith(cacheDir, StringComparison.OrdinalIgnoreCase)) return true;

#if SKIP_ANDROID_HOST
            // verification build: no Android activity, the check is not executable
            string extCacheDir = string.Empty;
#else
            string extCacheDir = Microsoft.Maui.ApplicationModel.Platform.CurrentActivity?.ExternalCacheDir?.AbsolutePath;
#endif
            if (!string.IsNullOrEmpty(extCacheDir) && path.StartsWith(extCacheDir, StringComparison.OrdinalIgnoreCase)) return true;

            return false;
        }
    }
}
