// GEDKeeper. Licensed under GPL v3. See LICENSE in the project root.
using System;
using System.Collections.Generic;
using System.IO;
using System.Threading.Tasks;
using GKCore;
using GKCore.Locales;
using GKUI.Components;
using GKUI.Forms;
using Microsoft.Maui.Controls;
using Microsoft.Maui.Controls.Shapes;
using Microsoft.Maui.Graphics;
using Microsoft.Maui.Storage;
using Path = System.IO.Path;

namespace GKUI.Themes
{
    internal sealed class MauiThemeManager : BaseThemeManager
    {
        // A preview applies to newly opened dialogs only. Never change the global desktop theme.
        // Static fields are initialized in declaration order: Screens must precede Instance,
        // because constructing the instance reads Screens in the previews field initializer.
        private static readonly Type[] Screens = {
            typeof(PersonEditDlg), typeof(OptionsDlg), typeof(ResearchEditDlg),
            typeof(EventEditDlg), typeof(AddressEditDlg), typeof(SourceEditDlg)
        };

        internal static MauiThemeManager Instance { get; } = new MauiThemeManager();

        private readonly Theme[] previews = new Theme[Screens.Length];
        private int mode = -1;
        private const int Original = -2;

        private MauiThemeManager() { }

        internal static bool Supports(Type type)
        {
            try {
                return Array.IndexOf(Screens, type) >= 0;
            } catch (Exception ex) {
                Logger.WriteError("MauiThemeManager.Supports()", ex);
                return false;
            }
        }

        private Theme Preview(int index)
        {
            try {
                if (previews[index] != null) return previews[index];
                string name = $"gkx_0{index + 1}.yaml";
                try {
                    using var input = typeof(MauiThemeManager).Assembly.GetManifestResourceStream("GKThemes." + name);
                    if (input == null) return null;
                    // BaseThemeManager.Load takes a file path. Keep the packaged YAML authoritative.
                    string path = Path.Combine(FileSystem.CacheDirectory, name);
                    using (var output = File.Create(path)) input.CopyTo(output);
                    var before = new HashSet<string>(fThemes.Keys);
                    Load(path);
                    foreach (var entry in fThemes) {
                        if (!before.Contains(entry.Key)) previews[index] = entry.Value;
                    }
                } catch (Exception ex) {
                    Logger.WriteError("MauiThemeManager.Preview()", ex);
                }
                return previews[index];
            } catch (Exception ex) {
                Logger.WriteError("MauiThemeManager.Preview()", ex);
                return null;
            }
        }

        internal async Task ChooseAsync(Page page)
        {
            try {
                var labels = new List<string> { "Без оформления", "Разные темы по страницам" };
                var modes = new List<int> { Original, -1 };
                for (int i = 0; i < previews.Length; i++) {
                    var theme = Preview(i);
                    if (theme == null) continue;
                    labels.Add(theme.Name);
                    modes.Add(i);
                }
                int current = modes.IndexOf(mode);
                if (current >= 0) labels[current] = "✓ " + labels[current];
                var choice = await page.DisplayActionSheet(LangMan.LS(LSID.Themes),
                    LangMan.LS(LSID.DlgCancel), null, labels.ToArray());
                int selected = labels.IndexOf(choice);
                if (selected >= 0) mode = modes[selected];
            } catch (Exception ex) {
                Logger.WriteError("MauiThemeManager.ChooseAsync()", ex);
            }
        }

        public override void ApplyTheme(IThemedView view)
        {
            ApplyTheme(view, view);
        }

        public override void ApplyTheme(IThemedView view, object component)
        {
            try {
                int screen = Array.IndexOf(Screens, view.GetType());
                if (screen < 0 || mode == Original || component is not VisualElement root) return;
                int index = mode < 0 ? screen : mode;
                var theme = Preview(index);
                if (theme == null) return;

                Color C(ThemeElement key) => (Color)theme.Elements[key];
                Color accent = C(ThemeElement.Link);
                Color line = C(ThemeElement.ButtonBorder);
                Color surface = C(ThemeElement.Control);
                int radius = index == 1 ? 4 : 2;
                var seen = new HashSet<VisualElement>();


                string prefix = index >= 3 ? "gkf_dark_" : "gkf_light_";
                void SetIcon(Button button, string icon)
                {
                    if (button == null) return;
                    button.ImageSource = prefix + icon + ".png";
                }

                if (view is ContentPage dialog) {
                    foreach (string name in new[] { "Accept", "Cancel", "NameCopy", "ParentsAdd", "ParentsEdit",
                        "ParentsDelete", "FatherAdd", "FatherDelete", "FatherSel", "MotherAdd", "MotherDelete",
                        "MotherSel", "PortraitAdd", "PortraitDelete", "PlaceAdd", "PlaceDelete" }) {
                        string icon = name.EndsWith("Sel") ? "jump" : name.EndsWith("Add") ? "add" :
                            name.EndsWith("Delete") ? "delete" : name.EndsWith("Edit") ? "edit" :
                            name.EndsWith("Copy") ? "copy" : name.ToLowerInvariant();
                        SetIcon(dialog.FindByName<Button>("btn" + name), icon);
                    }
                }

                void Outline(VisualElement field)
                {
#if ANDROID
                    if (index < 3) return;
                    void Draw(object sender, EventArgs args)
                    {
                        if (field.Handler?.PlatformView is not Android.Widget.TextView native) return;
                        float scale = native.Resources.DisplayMetrics.Density;
                        Android.Graphics.Drawables.GradientDrawable Frame(bool focused)
                        {
                            var shape = new Android.Graphics.Drawables.GradientDrawable();
                            shape.SetCornerRadius(3 * scale);
                            var ink = focused ? accent : Color.FromRgba(
                                (accent.Red + surface.Red) * 0.5f + 0.11f,
                                (accent.Green + surface.Green) * 0.5f + 0.11f,
                                (accent.Blue + surface.Blue) * 0.5f + 0.11f, 1f);
                            shape.SetStroke(Math.Max(1, (int)Math.Round(scale * (focused ? 2 : 1))),
                                Android.Graphics.Color.ParseColor(ink.ToHex()));
                            return shape;
                        }
                        var states = new Android.Graphics.Drawables.StateListDrawable();
                        states.AddState(new[] { Android.Resource.Attribute.StateFocused }, Frame(true));
                        states.AddState(Array.Empty<int>(), Frame(false));
                        native.Foreground = states;
                    }
                    if (OperatingSystem.IsAndroidVersionAtLeast(23)) {
                        if (field.Handler != null) Draw(field, EventArgs.Empty);
                        else field.HandlerChanged += Draw;
                    }
#endif
                }

                void Paint(VisualElement item)
                {
                    if (item == null || !seen.Add(item)) return;
                    switch (item) {
                        case ContentPage page:
                            page.BackgroundColor = C(ThemeElement.Dialog);
                            Paint(page.Content);
                            break;
                        case GKTabControl tabs:
                            tabs.HeaderBackgroundColor = surface;
                            tabs.SelectedTabColor = C(ThemeElement.TabSelected);
                            tabs.UnselectedTabColor = C(ThemeElement.Tab);
                            tabs.TabTextColor = accent;
                            foreach (var tab in tabs.ItemSource) Paint(tab);
                            break;
                        case GKListView list:
                            // Leave record-specific row highlights intact.
                            list.BorderColor = line;
                            break;
                        case Border border:
                            if (Application.Current?.Resources.TryGetValue("ColorBox", out var swatch) == true
                                && ReferenceEquals(swatch, border.Style)) return;
                            border.BackgroundColor = surface;
                            border.Stroke = new SolidColorBrush(index >= 4 ? accent : line);
                            border.StrokeShape = new RoundRectangle { CornerRadius = radius };
                            Paint(border.Content as VisualElement);
                            break;
                        case ScrollView scroll:
                            Paint(scroll.Content);
                            break;
                        case ContentView content:
                            Paint(content.Content);
                            break;
                        // Must precede the Layout case: Controls.RadioButton is a TemplatedView (a Layout).
                        case Microsoft.Maui.Controls.RadioButton radio:
                            // Native radios carry an opaque default background (white on
                            // Android); clear it so the circle sits on the dialog
                            // background, like CheckBox does.
                            radio.BackgroundColor = Colors.Transparent;
#if ANDROID
                            // The checked glyph follows the system accent otherwise;
                            // CheckBox gets the theme accent via Color, radios need a
                            // native button tint (BorderColor is not propagated there).
                            void TintRadio(object sender, EventArgs args)
                            {
                                if (radio.Handler?.PlatformView
                                    is not AndroidX.AppCompat.Widget.AppCompatRadioButton native) return;
                                var states = new[] { new[] { Android.Resource.Attribute.StateChecked }, Array.Empty<int>() };
                                native.ButtonTintList = new Android.Content.Res.ColorStateList(
                                    states, new[] { accent.ToInt(), accent.ToInt() });
                            }
                            if (radio.Handler != null) TintRadio(radio, EventArgs.Empty);
                            else radio.HandlerChanged += TintRadio;
#endif
                            break;
                        case Microsoft.Maui.Controls.Layout layout:
                            foreach (var child in layout.Children) Paint(child as VisualElement);
                            break;
                        case Label label:
                            label.TextColor = C(ThemeElement.ControlText);
                            if (index is 2 or 4 or 5 && string.IsNullOrEmpty(label.FontFamily))
                                label.FontFamily = "serif";
                            break;
                        case InputView input:
                            Outline(input);
                            input.BackgroundColor = C(ThemeElement.Editor);
                            input.TextColor = C(ThemeElement.EditorText);
                            input.PlaceholderColor = accent;
                            break;
                        case Picker picker:
                            Outline(picker);
                            picker.BackgroundColor = C(ThemeElement.Editor);
                            picker.TextColor = C(ThemeElement.EditorText);
                            picker.TitleColor = accent;
                            break;
                        case Microsoft.Maui.Controls.CheckBox check:
                            check.Color = accent;
                            break;
                        case Button button:
                            if (button.ClassId?.StartsWith("Sheet.btn", StringComparison.Ordinal) == true)
                                SetIcon(button, button.ClassId.Substring("Sheet.btn".Length).ToLowerInvariant());
                            button.CornerRadius = radius;
                            button.TextColor = C(ThemeElement.ButtonText);
                            button.BorderColor = index >= 4 ? accent : line;
                            button.BorderWidth = 1;
                            button.BackgroundColor = C(ThemeElement.ButtonFace);
                            if (index >= 4) {
                                var stops = new GradientStopCollection {
                                new GradientStop(line, 0), new GradientStop(C(ThemeElement.ButtonFace), 0.3f),
                                new GradientStop(surface, 1)
                            };
                                button.Background = new LinearGradientBrush(stops, new Point(0, 0), new Point(0, 1));
                            }
                            break;
                    }
                }
                Paint(root);
            } catch (Exception ex) {
                Logger.WriteError("MauiThemeManager.ApplyTheme()", ex);
            }
        }

        protected override object PreProcessElement(object value, ThemeElementType type)
        {
            return type == ThemeElementType.Color ? Color.FromUint(unchecked((uint)(int)value)) : value;
        }
    }
}
