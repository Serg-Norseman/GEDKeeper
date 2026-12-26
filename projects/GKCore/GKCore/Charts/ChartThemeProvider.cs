/*
 *  GEDKeeper, the personal genealogical database editor.
 *  Copyright (C) 2009-2026 by Sergey V. Zhdanovskih.
 *
 *  Licensed under the GNU General Public License (GPL) v3.
 *  See LICENSE file in the project root for full license information.
 */

using System.Drawing;
using GKCore.Design.Graphics;
using GKUI.Themes;

namespace GKCore.Charts
{
    /// <summary>
    /// Access to optional chart decorations overrides from the current theme.
    /// The overrides are strictly opt-in: they act only when the theme explicitly
    /// defines the `TreeColorsOverride` flag, and only for interactive screen
    /// rendering; exports and saved files always keep the user settings.
    /// </summary>
    public static class ChartThemeProvider
    {
        public static bool ChartOverrideEnabled
        {
            get {
                object val;
                return TryGetRaw(ThemeElement.TreeColorsOverride, out val)
                    && val is int && ((int)val == 1);
            }
        }

        public static bool TryGetColor(ThemeElement element, out IColor color)
        {
            color = null;

            object val;
            if (!TryGetRaw(element, out val)) return false;

            int argb;
            if (val is int) {
                argb = (int)val;
            } else if (val is Color) {
                argb = ((Color)val).ToArgb();
            } else {
                return false;
            }

            color = ChartRenderer.GetColor(argb);
            return true;
        }

        public static bool TryGetFont(out string fontName, out float fontSize)
        {
            fontName = null;
            fontSize = 0.0f;

            object valFont, valSize;
            if (!TryGetRaw(ThemeElement.TreeFont, out valFont) || !(valFont is string)) return false;
            if (!TryGetRaw(ThemeElement.TreeFontSize, out valSize) || !(valSize is float)) return false;

            fontName = (string)valFont;
            fontSize = (float)valSize;
            return true;
        }

        private static bool TryGetRaw(ThemeElement element, out object val)
        {
            val = null;

            var themeManager = AppHost.ThemeManager;
            var theme = (themeManager != null) ? themeManager.CurrentTheme : null;
            if (theme == null) return false;

            return theme.Elements.TryGetValue(element, out val);
        }
    }
}
