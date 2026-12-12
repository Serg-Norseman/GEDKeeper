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
using System.Net.Http;
using System.Text.Json;
using System.Threading.Tasks;
using Eto.Drawing;
using Eto.Forms;
using GKCore;

namespace GKDocScannerPlugin
{
    public sealed class TesseractModelsFile
    {
        public string Comment { get; set; }
        public TesseractModel[] Models { get; set; }
    }

    public sealed class TesseractModel
    {
        public string Name { get; set; }
        public string Url { get; set; }
        public string Note { get; set; }
    }

    internal sealed class ModelsDlg : Dialog
    {
        private static readonly HttpClient fHttpClient = new HttpClient();

        private readonly Plugin fPlugin;
        private readonly string fTessdataPath;
        private readonly List<TesseractModel> fModels;
        private readonly List<CheckBox> fChecks;

        private StackLayout fModelsLayout;
        private Label fStatusLabel;
        private Button fBtnDownload;
        private Button fBtnClose;

        public ModelsDlg(Plugin plugin, string tessdataPath)
        {
            fPlugin = plugin;
            fTessdataPath = tessdataPath;
            fModels = new List<TesseractModel>();
            fChecks = new List<CheckBox>();

            InitComponent();
            LoadModels();
            SetLocale();
        }

        private string LS(Enum lsid)
        {
            return fPlugin.LangMan.LS(lsid);
        }

        private void InitComponent()
        {
            Title = "GKDocScannerPlugin";
            Size = new Size(480, 340);

            fModelsLayout = new StackLayout {
                Orientation = Orientation.Vertical,
                Spacing = 4
            };

            fStatusLabel = new Label { Text = string.Empty, Wrap = WrapMode.Word };

            var content = new StackLayout {
                Orientation = Orientation.Vertical,
                Spacing = 10,
                Padding = new Padding(10),
                Items = {
                    new Scrollable { Content = fModelsLayout, Size = new Size(440, 220) },
                    fStatusLabel
                }
            };

            fBtnDownload = new Button { Enabled = false };
            fBtnDownload.Click += OnDownloadClick;

            fBtnClose = new Button();
            fBtnClose.Click += (sender, e) => Close();

            Content = content;
            PositiveButtons.Add(fBtnDownload);
            NegativeButtons.Add(fBtnClose);
            DefaultButton = fBtnDownload;
            AbortButton = fBtnClose;
        }

        private void LoadModels()
        {
            try {
                string jsonPath = Path.Combine(fTessdataPath, "tessdata.json");
                if (!File.Exists(jsonPath)) {
                    fStatusLabel.Text = string.Format(LS(PLS.ModelsJsonMissing), jsonPath);
                    return;
                }

                string json = File.ReadAllText(jsonPath);
                var options = new JsonSerializerOptions { PropertyNameCaseInsensitive = true };
                var file = JsonSerializer.Deserialize<TesseractModelsFile>(json, options);

                foreach (var model in file.Models) {
                    if (model == null || string.IsNullOrEmpty(model.Name) || string.IsNullOrEmpty(model.Url)) continue;

                    bool installed = File.Exists(Path.Combine(fTessdataPath, model.Name));

                    var chk = new CheckBox { Text = ModelCaption(model, installed), Checked = !installed };
                    fModelsLayout.Items.Add(chk);
                    fModels.Add(model);
                    fChecks.Add(chk);
                }

                fBtnDownload.Enabled = fModels.Count > 0;
            } catch (Exception ex) {
                Logger.WriteError("GKDocScannerPlugin.ModelsDlg.LoadModels()", ex);
                fStatusLabel.Text = ex.Message;
            }
        }

        private string ModelCaption(TesseractModel model, bool installed)
        {
            string caption = string.IsNullOrEmpty(model.Note) ? model.Name : model.Note;
            return string.Format("{0} ({1})", caption, installed ? LS(PLS.Installed) : LS(PLS.NotInstalled));
        }

        private void RefreshChecks()
        {
            for (int i = 0; i < fChecks.Count; i++) {
                var model = fModels[i];
                bool installed = File.Exists(Path.Combine(fTessdataPath, model.Name));
                fChecks[i].Text = ModelCaption(model, installed);
                if (installed) {
                    fChecks[i].Checked = false;
                }
            }
        }

        public void SetLocale()
        {
            Title = LS(PLS.ModelsDlgTitle);
            fBtnDownload.Text = LS(PLS.Download);
            fBtnClose.Text = LS(PLS.Close);

            RefreshChecks();
        }

        private void SetUiState(bool busy)
        {
            fBtnDownload.Enabled = !busy && fModels.Count > 0;
            fBtnClose.Enabled = !busy;
        }

        private async void OnDownloadClick(object sender, EventArgs e)
        {
            var selected = new List<TesseractModel>();
            for (int i = 0; i < fChecks.Count; i++) {
                if (fChecks[i].Checked == true) {
                    selected.Add(fModels[i]);
                }
            }

            if (selected.Count == 0) return;

            SetUiState(true);

            try {
                int failed = 0;

                foreach (var model in selected) {
                    fStatusLabel.Text = string.Format(LS(PLS.Downloading), model.Name);

                    try {
                        await DownloadModel(model);
                    } catch (Exception ex) {
                        failed++;
                        Logger.WriteError("GKDocScannerPlugin.ModelsDlg.DownloadModel()", ex);
                        fStatusLabel.Text = string.Format(LS(PLS.DownloadError), model.Name, ex.Message);
                    }
                }

                if (failed == 0) {
                    fStatusLabel.Text = LS(PLS.DownloadDone);
                }

                RefreshChecks();
            } finally {
                SetUiState(false);
            }
        }

        private async Task DownloadModel(TesseractModel model)
        {
            if (!Directory.Exists(fTessdataPath)) {
                Directory.CreateDirectory(fTessdataPath);
            }

            string destPath = Path.Combine(fTessdataPath, model.Name);
            string tempPath = destPath + ".part";

            using (var response = await fHttpClient.GetAsync(model.Url, HttpCompletionOption.ResponseHeadersRead)) {
                response.EnsureSuccessStatusCode();

                using (var contentStream = await response.Content.ReadAsStreamAsync()) {
                    using (var fileStream = new FileStream(tempPath, FileMode.Create, FileAccess.Write, FileShare.None, 81920, useAsync: true)) {
                        await contentStream.CopyToAsync(fileStream);
                    }
                }
            }

            File.Move(tempPath, destPath, true);
        }
    }
}
