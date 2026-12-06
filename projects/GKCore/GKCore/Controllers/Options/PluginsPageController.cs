/*
 *  GEDKeeper, the personal genealogical database editor.
 *  Copyright (C) 2009-2026 by Sergey V. Zhdanovskih.
 *
 *  Licensed under the GNU General Public License (GPL) v3.
 *  See LICENSE file in the project root for full license information.
 */

using GKCore.Design;
using GKCore.Design.Controls;
using GKCore.Locales;
using GKCore.Lists;
using GKCore.Options;
using GKCore.Plugins;

namespace GKCore.Controllers
{
    /// <summary>
    /// Page controller of the options dialog (pagePlugins).
    /// The page and the `lvPlugins` control are absent in GKvX — access by string
    /// name with the `!Mobile` guard.
    /// </summary>
    public sealed class PluginsPageController : OptionsPageController
    {
        public override bool AllowReset
        {
            get { return false; }
        }

        public PluginsPageController(IControlHost view, GlobalOptions options) : base(view, options)
        {
        }

        protected override void OnInitialize()
        {
            if (!AppHost.Instance.HasFeatureSupport(Feature.Mobile)) {
                var listView = GetControl<IListView>("lvPlugins");
                var pluginsModel = new PluginsListModel();
                pluginsModel.DataSource = AppHost.Plugins.List;
                listView.ListMan = pluginsModel;
            }
        }

        public override void SetLocale()
        {
            if (!AppHost.Instance.HasFeatureSupport(Feature.Mobile)) {
                GetControl<ITabPage>("pagePlugins").Text = LangMan.LS(LSID.Plugins);
            }
        }

        public override void UpdateView()
        {
            if (!AppHost.Instance.HasFeatureSupport(Feature.Mobile)) {
                GetControl<IListView>("lvPlugins").UpdateContents();
            }
        }

        public override void AcceptChanges()
        {
            if (!AppHost.Instance.HasFeatureSupport(Feature.Mobile)) {
                // dummy for future
            }
        }

        private sealed class PluginsListModel : SimpleListModel<IPlugin>
        {
            private PluginInfo pInfo;

            public PluginsListModel() :
                base(null, CreateListColumns())
            {
            }

            public static ListColumns CreateListColumns()
            {
                var result = new ListColumns(GKListType.ltNone);
                result.AddColumn("Title", 75);
                result.AddColumn("Version", 100);
                result.AddColumn("Copyright", 125);
                result.AddColumn("Description", 250);
                return result;
            }

            public override void Fetch(IPlugin aRec)
            {
                base.Fetch(aRec);
                pInfo = PluginInfo.GetPluginInfo(fFetchedRec);
            }

            protected override object GetColumnValueEx(int colType, int colSubtype, bool isVisible)
            {
                object result = null;
                switch (colType) {
                    case 0:
                        result = pInfo.Title;
                        break;
                    case 1:
                        result = pInfo.Version;
                        break;
                    case 2:
                        result = pInfo.Copyright;
                        break;
                    case 3:
                        result = pInfo.Description;
                        break;
                }
                return result;
            }
        }
    }
}
