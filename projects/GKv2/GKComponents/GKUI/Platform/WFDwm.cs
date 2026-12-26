/*
 *  GEDKeeper, the personal genealogical database editor.
 *  Copyright (C) 2009-2026 by Sergey V. Zhdanovskih.
 *
 *  Licensed under the GNU General Public License (GPL) v3.
 *  See LICENSE file in the project root for full license information.
 */

using System;
using System.Drawing;
using System.Runtime.InteropServices;
using System.Windows.Forms;

namespace GKUI.Platform
{
    /// <summary>
    /// DWM helpers: dark title bar and themed caption colors
    /// (Windows 10 1809+ / Windows 11). Unsupported attributes are
    /// silently ignored by the OS, so no version checks are needed.
    /// </summary>
    public static class WFDwm
    {
        private const int DWMWA_USE_IMMERSIVE_DARK_MODE_PRE = 19;
        private const int DWMWA_USE_IMMERSIVE_DARK_MODE = 20;
        private const int DWMWA_BORDER_COLOR = 34;
        private const int DWMWA_CAPTION_COLOR = 35;
        private const int DWMWA_TEXT_COLOR = 36;

        [DllImport("dwmapi.dll")]
        private static extern int DwmSetWindowAttribute(IntPtr hwnd, int attr, ref int attrValue, int attrSize);

        [DllImport("dwmapi.dll")]
        private static extern int DwmSetWindowAttribute(IntPtr hwnd, int attr, ref uint attrValue, int attrSize);

        [DllImport("user32.dll")]
        private static extern bool SetWindowPos(IntPtr hWnd, IntPtr hWndInsertAfter, int x, int y, int cx, int cy, uint uFlags);

        private const uint SWP_NOSIZE = 0x0001;
        private const uint SWP_NOMOVE = 0x0002;
        private const uint SWP_NOZORDER = 0x0004;
        private const uint SWP_FRAMECHANGED = 0x0020;

        public static void ApplyThemeChrome(IWin32Window window, bool dark, Color caption, Color border, Color text)
        {
            if (window == null || window.Handle == IntPtr.Zero) return;

            try {
                IntPtr handle = window.Handle;
                int darkMode = dark ? 1 : 0;
                DwmSetWindowAttribute(handle, DWMWA_USE_IMMERSIVE_DARK_MODE_PRE, ref darkMode, sizeof(int));
                DwmSetWindowAttribute(handle, DWMWA_USE_IMMERSIVE_DARK_MODE, ref darkMode, sizeof(int));

                uint clrCaption = ToCOLORREF(caption);
                uint clrBorder = ToCOLORREF(border);
                uint clrText = ToCOLORREF(text);
                DwmSetWindowAttribute(handle, DWMWA_CAPTION_COLOR, ref clrCaption, sizeof(uint));
                DwmSetWindowAttribute(handle, DWMWA_BORDER_COLOR, ref clrBorder, sizeof(uint));
                DwmSetWindowAttribute(handle, DWMWA_TEXT_COLOR, ref clrText, sizeof(uint));

                // force the non-client area to repaint with the new attributes
                SetWindowPos(handle, IntPtr.Zero, 0, 0, 0, 0,
                    SWP_FRAMECHANGED | SWP_NOMOVE | SWP_NOSIZE | SWP_NOZORDER);
            } catch {
                // DWM theming is optional decoration; any failure is non-fatal
            }
        }

        private static uint ToCOLORREF(Color color)
        {
            return (uint)(color.R | (color.G << 8) | (color.B << 16));
        }
    }
}
