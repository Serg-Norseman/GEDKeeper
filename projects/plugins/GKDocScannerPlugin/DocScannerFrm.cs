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
using Eto.Drawing;
using Eto.Forms;
using GKCore;
using GKUI.Themes;
using Tesseract;
using efOrientation = Eto.Forms.Orientation;

namespace GKDocScannerPlugin
{
    public sealed class DocScannerFrm : Form, IThemedView
    {
        private readonly Plugin fPlugin;
        private readonly string fTessdataPath;

        private ImageView fImageView;
        private TextArea fTextResult;
        private DropDown fLanguageSelector;
        private Label fLangLabel;
        private Button fBtnSelectImage;
        private Button fBtnRecognize;
        private Button fBtnModels;
        private ProgressBar fProgressBar;

        private string fImagePath = string.Empty;
        private string fResultHint;
        private bool fHasResult;

        public DocScannerFrm(Plugin plugin)
        {
            fPlugin = plugin;
            fTessdataPath = Path.Combine(GKUtils.GetExternalsPath(), "tessdata");

            InitComponent();
            UpdateLanguageList();
            SetLocale();
        }

        private string LS(Enum lsid)
        {
            return fPlugin.LangMan.LS(lsid);
        }

        protected override void Dispose(bool disposing)
        {
            if (disposing) {
                fPlugin.CloseForm();
            }
            base.Dispose(disposing);
        }

        private void InitComponent()
        {
            Size = new Size(800, 600);

            fBtnSelectImage = new Button();
            fBtnSelectImage.Click += OnSelectImageClick;

            fLanguageSelector = new DropDown();

            fLangLabel = new Label { VerticalAlignment = VerticalAlignment.Center };

            fBtnRecognize = new Button { Enabled = false };
            fBtnRecognize.Click += OnRecognizeClick;

            fBtnModels = new Button();
            fBtnModels.Click += OnModelsClick;

            fProgressBar = new ProgressBar { Visible = false, Indeterminate = true };

            var toolbarLayout = new DynamicLayout { Padding = new Padding(5), Spacing = new Size(5, 5) };
            toolbarLayout.BeginHorizontal();
            toolbarLayout.Add(fBtnSelectImage);
            toolbarLayout.Add(fLangLabel);
            toolbarLayout.Add(fLanguageSelector);
            toolbarLayout.Add(fBtnRecognize);
            toolbarLayout.Add(fBtnModels);
            toolbarLayout.Add(fProgressBar, xscale: true);
            toolbarLayout.EndHorizontal();

            fImageView = new ImageView { BackgroundColor = Colors.DarkGray };
            fTextResult = new TextArea { Wrap = true, ReadOnly = false };

            var mainSplitter = new Splitter {
                Orientation = efOrientation.Horizontal,
                FixedPanel = SplitterFixedPanel.Panel1,
                Position = 400,
                Panel1 = fImageView,
                Panel2 = fTextResult
            };

            var mainLayout = new DynamicLayout();
            mainLayout.Add(toolbarLayout);
            mainLayout.Add(mainSplitter, yscale: true);

            Content = mainLayout;

            Shown += Form_Shown;
        }

        private void Form_Shown(object sender, EventArgs e)
        {
            if (AppHost.Instance != null) AppHost.Instance.ApplyTheme(this);
        }

        public void ApplyTheme()
        {
        }

        public void SetLocale()
        {
            Title = LS(PLS.Title);

            fBtnSelectImage.Text = LS(PLS.SelectImage);
            fLangLabel.Text = LS(PLS.Language);
            fBtnRecognize.Text = LS(PLS.Recognize);
            fBtnModels.Text = LS(PLS.Models);
            fBtnModels.ToolTip = LS(PLS.ModelsTooltip);

            fResultHint = LS(PLS.ResultHint);
            if (!fHasResult) {
                fTextResult.Text = fResultHint;
            }

            UpdateLanguageList();
        }

        private List<string> GetAvailableLanguages()
        {
            var result = new List<string>();

            if (Directory.Exists(fTessdataPath)) {
                foreach (string fn in Directory.GetFiles(fTessdataPath, "*.traineddata")) {
                    result.Add(Path.GetFileNameWithoutExtension(fn));
                }
            }

            result.Sort(StringComparer.Ordinal);
            return result;
        }

        private string LangCaption(string code)
        {
            switch (code) {
                case "ru-petr1708":
                    return LS(PLS.LangPetr);
                case "rus":
                    return LS(PLS.LangRus);
                case "eng":
                    return LS(PLS.LangEng);
                default:
                    return code;
            }
        }

        private void UpdateLanguageList()
        {
            string selKey = fLanguageSelector.SelectedKey;

            fLanguageSelector.Items.Clear();

            var langs = GetAvailableLanguages();
            int cnt = langs.Count;

            for (int i = 0; i < cnt; i++) {
                fLanguageSelector.Items.Add(LangCaption(langs[i]), langs[i]);
            }

            for (int i = 0; i < cnt; i++) {
                for (int j = i + 1; j < cnt; j++) {
                    fLanguageSelector.Items.Add(LangCaption(langs[i]) + "+" + LangCaption(langs[j]), langs[i] + "+" + langs[j]);
                }
            }

            if (!string.IsNullOrEmpty(selKey)) {
                fLanguageSelector.SelectedKey = selKey;
            }

            if (fLanguageSelector.SelectedIndex < 0 && fLanguageSelector.Items.Count > 0) {
                fLanguageSelector.SelectedIndex = 0;
            }

            UpdateButtonsState();
        }

        private void UpdateButtonsState()
        {
            fBtnRecognize.Enabled = !string.IsNullOrEmpty(fImagePath) && fLanguageSelector.SelectedIndex >= 0;
        }

        private void OnSelectImageClick(object sender, EventArgs e)
        {
            using (var dialog = new OpenFileDialog()) {
                dialog.Title = LS(PLS.SelectScan);
                dialog.Filters.Add(new FileFilter(LS(PLS.ImagesFilter), "jpg", "jpeg", "png", "tif", "tiff", "bmp"));

                if (dialog.ShowDialog(this) == DialogResult.Ok) {
                    fImagePath = dialog.FileName;
                    try {
                        fImageView.Image = new Bitmap(fImagePath);
                        UpdateButtonsState();
                    } catch (Exception ex) {
                        fImagePath = string.Empty;
                        UpdateButtonsState();
                        MessageBox.Show(this, string.Format(LS(PLS.LoadImageError), ex.Message), MessageBoxType.Error);
                    }
                }
            }
        }

        private void OnModelsClick(object sender, EventArgs e)
        {
            using (var dlg = new ModelsDlg(fPlugin, fTessdataPath)) {
                dlg.ShowModal(this);
            }

            UpdateLanguageList();
        }

        private async void OnRecognizeClick(object sender, EventArgs e)
        {
            if (string.IsNullOrEmpty(fImagePath)) return;

            string lang = fLanguageSelector.SelectedKey;
            if (string.IsNullOrEmpty(lang)) return;

            // Check the presence of model files before starting the engine
            var missing = new List<string>();
            foreach (string part in lang.Split('+')) {
                string langFilePath = Path.Combine(fTessdataPath, part.Trim() + ".traineddata");
                if (!File.Exists(langFilePath)) {
                    missing.Add(langFilePath);
                }
            }

            if (missing.Count > 0) {
                MessageBox.Show(this, string.Format(LS(PLS.ModelFileMissing), string.Join(", ", missing)), MessageBoxType.Error);
                return;
            }

            SetUiState(true);
            fTextResult.Text = LS(PLS.Processing);

            try {
                string tessdataPath = fTessdataPath;
                string imagePath = fImagePath;

                // Run Tesseract in a background thread, so the UI doesn't freeze
                string recognizedText = await Task.Run(() => {
                    using (var engine = new TesseractEngine(tessdataPath, lang, EngineMode.LstmOnly)) {
                        using (var img = Pix.LoadFromFile(imagePath)) {
                            using (var page = engine.Process(img)) {
                                return page.GetText();
                            }
                        }
                    }
                });

                fHasResult = true;
                fTextResult.Text = string.IsNullOrWhiteSpace(recognizedText) ? LS(PLS.NoText) : recognizedText.Trim();
            } catch (Exception ex) {
                fTextResult.Text = string.Empty;
                MessageBox.Show(this, string.Format(LS(PLS.OcrError), ex.Message), MessageBoxType.Error);
            } finally {
                SetUiState(false);
            }
        }

        private void SetUiState(bool processing)
        {
            fProgressBar.Visible = processing;
            fBtnSelectImage.Enabled = !processing;
            fBtnRecognize.Enabled = !processing && !string.IsNullOrEmpty(fImagePath) && fLanguageSelector.SelectedIndex >= 0;
            fLanguageSelector.Enabled = !processing;
            fBtnModels.Enabled = !processing;
        }
    }
}
