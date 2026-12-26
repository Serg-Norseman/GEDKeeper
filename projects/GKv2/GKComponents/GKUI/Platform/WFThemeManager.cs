/*
 *  GEDKeeper, the personal genealogical database editor.
 *  Copyright (C) 2009-2026 by Sergey V. Zhdanovskih.
 *
 *  Licensed under the GNU General Public License (GPL) v3.
 *  See LICENSE file in the project root for full license information.
 */

using System;
using System.Collections.Generic;
using System.ComponentModel;
using System.Drawing;
using System.Drawing.Drawing2D;
using System.Reflection;
using System.Runtime.CompilerServices;
using System.Windows.Forms;
using GKCore;
using GKUI.Components;
using GKUI.Platform;

namespace GKUI.Themes
{
    public sealed class WFThemeManager : BaseThemeManager
    {
        private delegate void ThemeControlHandler(IThemedView view, Component component, Theme theme);

        private static readonly Dictionary<Type, ThemeControlHandler> fControlHandlers = new Dictionary<Type, ThemeControlHandler>();

        static WFThemeManager()
        {
            RegisterControlHandlers();
        }

        /// <summary>
        /// Identifier of the current implementation for the optional
        /// compatibility signature of themes (ThemeFile.Implementations).
        /// </summary>
        public override string ImplementationId
        {
            get { return "v2"; }
        }

        public WFThemeManager()
        {
            RegisterTheme(DefaultThemeName, new ThemeElementsDictionary() {
                { ThemeElement.None, "" },

                { ThemeElement.Font, "Tahoma" },
                { ThemeElement.FontSize, 8.25f },

                { ThemeElement.Editor, SystemColors.Window },
                { ThemeElement.EditorText, SystemColors.WindowText },

                { ThemeElement.Control, SystemColors.Control },
                { ThemeElement.ControlText, SystemColors.ControlText },

                { ThemeElement.Window, SystemColors.Control },
                { ThemeElement.WindowText, SystemColors.ControlText },

                { ThemeElement.Dialog, SystemColors.Control },
                { ThemeElement.DialogText, SystemColors.ControlText },

                { ThemeElement.ButtonFace, SystemColors.ControlLight },
                { ThemeElement.AccentButtonFace, SystemColors.ControlLight },
                { ThemeElement.ButtonBorder, Color.Black },
                { ThemeElement.ButtonText, SystemColors.ControlText },

                { ThemeElement.Strip, SystemColors.Control },
                { ThemeElement.Dropdown, SystemColors.Control },
                { ThemeElement.MenuBorder, SystemColors.Control },
                { ThemeElement.MenuItemSelected, SystemColors.Control },

                { ThemeElement.Link, Color.Blue },

                { ThemeElement.Grid, SystemColors.Window },
                { ThemeElement.GridHeader, SystemColors.Window },
                { ThemeElement.GridHeaderText, SystemColors.WindowText },
                { ThemeElement.GridText, SystemColors.WindowText },

                { ThemeElement.Tab, SystemColors.Window },
                { ThemeElement.TabHighlight, SystemColors.Window },
                { ThemeElement.TabSelected, SystemColors.Control },

                { ThemeElement.HighlightReadabilityRows, Color.FromArgb(0xEFEFEF) },
                { ThemeElement.HighlightUnparentedIndi, Color.FromArgb(0xFFCACA) },
                { ThemeElement.HighlightUnmarriedIndi, Color.FromArgb(0xFFFFA1) },
                { ThemeElement.HighlightInaccessibleFiles, Color.FromArgb(0xFFCACA) },

                { ThemeElement.ToolItemsImageSize, 20 },

                { ThemeElement.Glyph_FileNew, "Resources.btn_create_new.gif" },
                { ThemeElement.Glyph_FileLoad, "Resources.btn_load.gif" },
                { ThemeElement.Glyph_FileSave, "Resources.btn_save.gif" },
                { ThemeElement.Glyph_FileProperties, "Resources.btn_properties.gif" },
                { ThemeElement.Glyph_Export, "Resources.btn_export.gif" },
                { ThemeElement.Glyph_ExportTable, "Resources.btn_excel.gif" },
                { ThemeElement.Glyph_Exit, "Resources.btn_exit.gif" },

                { ThemeElement.Glyph_RecordAdd, "Resources.btn_rec_new.gif" },
                { ThemeElement.Glyph_RecordEdit, "Resources.btn_rec_edit.gif" },
                { ThemeElement.Glyph_RecordDelete, "Resources.btn_rec_delete.gif" },
                { ThemeElement.Glyph_Search, "Resources.btn_search.gif" },
                { ThemeElement.Glyph_Filter, "Resources.btn_filter.gif" },

                { ThemeElement.Glyph_TreeAncestors, "Resources.btn_tree_ancestry.gif" },
                { ThemeElement.Glyph_TreeDescendants, "Resources.btn_tree_descendants.gif" },
                { ThemeElement.Glyph_TreeBoth, "Resources.btn_tree_both.gif" },
                { ThemeElement.Glyph_Pedigree, "Resources.btn_scroll.gif" },
                { ThemeElement.Glyph_Maps, "" },
                { ThemeElement.Glyph_Stats, "Resources.btn_chart.gif" },

                { ThemeElement.Glyph_Organizer, "Resources.btn_organizer.gif" },
                { ThemeElement.Glyph_Slideshow, "Resources.btn_slideshow.png" },
                { ThemeElement.Glyph_Settings, "Resources.btn_settings.png" },

                { ThemeElement.Glyph_Help, "Resources.btn_help.gif" },
                { ThemeElement.Glyph_About, "Resources.btn_scroll.gif" },

                { ThemeElement.Glyph_Prev, "Resources.btn_left.gif" },
                { ThemeElement.Glyph_Next, "Resources.btn_right.gif" },
                { ThemeElement.Glyph_SendMail, "Resources.btn_mail.gif" },
                { ThemeElement.Glyph_PartialView, "Resources.btn_table.gif" },

                { ThemeElement.Glyph_Accept, "Resources.btn_accept.gif" },
                { ThemeElement.Glyph_Cancel, "Resources.btn_cancel.gif" },

                { ThemeElement.Glyph_ItemAdd, "Resources.btn_rec_new.gif" },
                { ThemeElement.Glyph_ItemEdit, "Resources.btn_rec_edit.gif" },
                { ThemeElement.Glyph_ItemDelete, "Resources.btn_rec_delete.gif" },
                { ThemeElement.Glyph_LinkJump, "Resources.btn_jump.gif" },
                { ThemeElement.Glyph_MoveUp, "Resources.btn_up.gif" },
                { ThemeElement.Glyph_MoveDown, "Resources.btn_down.gif" },
                { ThemeElement.Glyph_Copy, "Resources.btn_copy.gif" },
                { ThemeElement.Glyph_Cut, "Resources.btn_cut.gif" },
                { ThemeElement.Glyph_Paste, "Resources.btn_paste.gif" },

                { ThemeElement.Glyph_ImageSave, "Resources.btn_save_image.gif" },
                { ThemeElement.Glyph_DocPrint, "Resources.btn_print.gif" },
                { ThemeElement.Glyph_DocPreview, "Resources.btn_preview.gif" },

                { ThemeElement.Glyph_Start, "Resources.btn_start.gif" },
                { ThemeElement.Glyph_Stop, "Resources.btn_stop.gif" },

                { ThemeElement.Glyph_Undo, "Resources.btn_undo.gif" },
                { ThemeElement.Glyph_Redo, "Resources.btn_redo.gif" },

                { ThemeElement.Glyph_Attach, "Resources.btn_rec_new.gif" },
                { ThemeElement.Glyph_Detach, "Resources.btn_rec_delete.gif" },

                { ThemeElement.Glyph_SizeToFit, "Resources.btn_size_to_fit.png" },
                { ThemeElement.Glyph_ZoomIn, "Resources.btn_zoom_in.png" },
                { ThemeElement.Glyph_ZoomOut, "Resources.btn_zoom_out.png" },
                { ThemeElement.Glyph_SetPortrait, "Resources.btn_portrait.png" },
                { ThemeElement.Glyph_CopyName, "Resources.btn_copy.gif" },

                { ThemeElement.Glyph_GenderFemale, "Resources.sym_female.png" },
                { ThemeElement.Glyph_GenderMale, "Resources.sym_male.png" },
                { ThemeElement.Glyph_Info, "Resources.btn_info.gif" },
                { ThemeElement.Glyph_Bookmark, "Resources.tg_bookmark.png" },
                { ThemeElement.Glyph_Expand, "Resources.btn_expand.gif" },
                { ThemeElement.Glyph_Expand2, "Resources.btn_expand2.gif" },

                { ThemeElement.Glyph_ShieldNone, "Resources.rg_shield_none.gif" },
                { ThemeElement.Glyph_ShieldMid, "Resources.rg_shield_mid.gif" },
                { ThemeElement.Glyph_ShieldMax, "Resources.rg_shield_max.gif" },

                { ThemeElement.Glyph_GEDNew, "Resources.btn_create_new.gif" },
                { ThemeElement.Glyph_GEDLoad, "Resources.btn_load.gif" },
                { ThemeElement.Glyph_GEDSave, "Resources.btn_save.gif" },

                { ThemeElement.Glyph_Scripts, "" },
                { ThemeElement.Glyph_FindAndReplace, "" },
                { ThemeElement.Glyph_View, "Resources.btn_view.png" },
                { ThemeElement.Glyph_Tools, "Resources.btn_tools.gif" },

                { ThemeElement.Glyph_SlideExpand, "Resources.btn_slide_expand.png" },
                { ThemeElement.Glyph_SlideCollapse, "Resources.btn_slide_collapse.png" },

                { ThemeElement.Highlight, SystemColors.Highlight },
                { ThemeElement.HighlightText, SystemColors.HighlightText },
            }, true);
        }

        public override void ApplyTheme(IThemedView view)
        {
            if (view == null || fCurrentTheme == null) return;

            GKData.HighlightReadabilityRows = GetThemeColor(fCurrentTheme, ThemeElement.HighlightReadabilityRows).ToArgb();
            GKData.HighlightUnparentedColor = GetThemeColor(fCurrentTheme, ThemeElement.HighlightUnparentedIndi).ToArgb();
            GKData.HighlightUnmarriedColor = GetThemeColor(fCurrentTheme, ThemeElement.HighlightUnmarriedIndi).ToArgb();
            GKData.HighlightInaccessibleFiles = GetThemeColor(fCurrentTheme, ThemeElement.HighlightInaccessibleFiles).ToArgb();

            var form = view as Form;
            if (form != null) {
                form.SuspendLayout();

                DefineFont(out string themeFont, out float themeFontSize);
                if (form.Font.Name != themeFont) {
                    form.Font = new Font(themeFont, themeFontSize);
                }

                ApplyTheme(view, form, fCurrentTheme);

                ApplyDwmTheme(form);

                form.ResumeLayout(true);
            }
        }

        private static void ApplyDwmTheme(Form form)
        {
            if (GetThemeInt(fCurrentTheme, ThemeElement.DarkTitleBar) != 1) return;

            Color face = GetThemeColor(fCurrentTheme, form.Modal ? ThemeElement.Dialog : ThemeElement.Window);
            Color text = GetThemeColor(fCurrentTheme, form.Modal ? ThemeElement.DialogText : ThemeElement.WindowText);

            Color border;
            if (!TryGetThemeColor(fCurrentTheme, ThemeElement.StripBorder, out border)) {
                border = UIHelper.Darker(face, 0.35f);
            }

            WFDwm.ApplyThemeChrome(form, true, face, border, text);
        }

        public override void ApplyTheme(IThemedView view, object component)
        {
            ApplyTheme(view, (Component)component, fCurrentTheme);
        }

        protected override object PreProcessElement(object telVal, ThemeElementType telType)
        {
            if (telType == ThemeElementType.Color) {
                if (telVal is int intVal) {
                    telVal = Color.FromArgb(intVal);
                }
                return telVal;
            } else {
                return telVal;
            }
        }

        #region Control handlers

        private static void ApplyTheme(IThemedView view, Component component, Theme theme)
        {
            if (theme == null || (view is IThemedForm themedForm && themedForm.SkipTheme(component)))
                return;

            ThemeControlHandler handler = GetControlHandler(component);
            handler?.Invoke(view, component, theme);

            if (component is Control ctl) {
                ctl.Font = ((Form)view).Font;

                foreach (Control item in ctl.Controls) {
                    ApplyTheme(view, item, theme);
                }
            }

            if (!(component is IThemedForm) && component is IThemedView themedView) {
                themedView.ApplyTheme();
            }
        }

        private static Color GetThemeColor(Theme theme, ThemeElement element)
        {
            object elemValue;
            if (theme != null && theme.Elements.TryGetValue(element, out elemValue) && elemValue is Color clrValue) {
                return clrValue;
            }
            return Color.Black;
        }

        private static bool TryGetThemeColor(Theme theme, ThemeElement element, out Color color)
        {
            object elemValue;
            if (theme != null && theme.Elements.TryGetValue(element, out elemValue) && elemValue is Color clrValue) {
                color = clrValue;
                return true;
            }
            color = Color.Empty;
            return false;
        }

        public static Color GetThemeColor(ThemeElement element)
        {
            return GetThemeColor(fCurrentTheme, element);
        }

        public static Color GetThemeColor(ThemeElement element, Color fallback)
        {
            return TryGetThemeColor(fCurrentTheme, element, out Color result) ? result : fallback;
        }

        private static void ThemeButtonHandler(IThemedView view, Component component, Theme theme)
        {
            var ctl = (Button)component;
            ctl.ForeColor = GetThemeColor(theme, ThemeElement.ButtonText);

            ctl.FlatStyle = (!theme.SysDefault) ? FlatStyle.Flat : FlatStyle.Standard;
            if (ctl.FlatStyle == FlatStyle.Flat) {
                ctl.FlatAppearance.BorderColor = GetThemeColor(theme, ThemeElement.ButtonBorder);
                ctl.FlatAppearance.BorderSize = 1;
            }

            Color faceHot, faceDown;
            bool hasStates = TryGetThemeColor(theme, ThemeElement.ButtonFaceHot, out faceHot);
            hasStates |= TryGetThemeColor(theme, ThemeElement.ButtonFaceDown, out faceDown);

            var form = ctl.FindForm();
            if (ctl == form.AcceptButton) {
                ctl.BackColor = GetThemeColor(theme, ThemeElement.AccentButtonFace);
                if (TryGetThemeColor(theme, ThemeElement.AccentButtonText, out Color accentText)) {
                    ctl.ForeColor = accentText;
                }
                if (TryGetThemeColor(theme, ThemeElement.Glow, out Color glow)) {
                    ctl.FlatAppearance.BorderColor = glow;
                    ctl.FlatAppearance.MouseOverBackColor = glow;
                    ctl.FlatAppearance.MouseDownBackColor = UIHelper.Darker(ctl.BackColor, 0.15f);
                }
            } else {
                ctl.BackColor = GetThemeColor(theme, ThemeElement.ButtonFace);
                if (hasStates) {
                    ctl.FlatAppearance.MouseOverBackColor = faceHot;
                    ctl.FlatAppearance.MouseDownBackColor = faceDown;
                }
            }
        }

        private static void ThemeAccordionHandler(IThemedView view, Component component, Theme theme)
        {
            var ctl = (GKAccordion)component;
            ctl.BackColor = GetThemeColor(theme, ThemeElement.Window);
            ctl.RefreshTheme();
        }

        private static void ThemeCheckBoxHandler(IThemedView view, Component component, Theme theme)
        {
            var ctl = (CheckBox)component;

            Color backColor, foreColor;
            GetParentDependentColors(ctl, theme, out backColor, out foreColor);

            ctl.BackColor = backColor;
            ctl.ForeColor = foreColor;
        }

        private static void ThemeComboBoxHandler(IThemedView view, Component component, Theme theme)
        {
            var ctl = (ComboBox)component;
            ctl.BackColor = GetThemeColor(theme, ThemeElement.Editor);
            ctl.ForeColor = GetThemeColor(theme, ThemeElement.EditorText);
        }

        private static void ThemeDataGridViewHandler(IThemedView view, Component component, Theme theme)
        {
            var ctl = (DataGridView)component;
            ctl.BackColor = GetThemeColor(theme, ThemeElement.Grid);
            ctl.ForeColor = GetThemeColor(theme, ThemeElement.GridText);
            ctl.ColumnHeadersDefaultCellStyle.BackColor = GetThemeColor(theme, ThemeElement.GridHeader);
            ctl.ColumnHeadersDefaultCellStyle.ForeColor = GetThemeColor(theme, ThemeElement.GridHeaderText);
            ctl.EnableHeadersVisualStyles = (theme.SysDefault);

            ThemeContextMenuStripHandler(view, component, theme);
        }

        private static void ThemeFilterGridViewHandler(IThemedView view, Component component, Theme theme)
        {
            var ctl = (FilterGridView)component;
            ctl.BackColor = GetThemeColor(theme, ThemeElement.Grid);
            ctl.ForeColor = GetThemeColor(theme, ThemeElement.GridText);

            ctl.ApplyTheme();

            foreach (Control item in ctl.Controls) {
                ApplyTheme(view, item, theme);
            }
        }

        private static void ThemeImageViewHandler(IThemedView view, Component component, Theme theme)
        {
            var ctl = (ImageView)component;
            ctl.BackColor = GetThemeColor(theme, ThemeElement.Control);
            ctl.ForeColor = GetThemeColor(theme, ThemeElement.ControlText);

            ctl.ApplyTheme();

            foreach (Control item in ctl.Controls) {
                ApplyTheme(view, item, theme);
            }
        }

        private static void ThemeFormHandler(IThemedView view, Component component, Theme theme)
        {
            var ctl = (Form)component;

            if (!ctl.Modal) {
                // window
                ctl.BackColor = GetThemeColor(theme, ThemeElement.Window);
                ctl.ForeColor = GetThemeColor(theme, ThemeElement.WindowText);
            } else {
                // dialog
                ctl.BackColor = GetThemeColor(theme, ThemeElement.Dialog);
                ctl.ForeColor = GetThemeColor(theme, ThemeElement.DialogText);
            }
        }

        private static void ThemeGroupBoxHandler(IThemedView view, Component component, Theme theme)
        {
            var ctl = (GroupBox)component;
            ctl.BackColor = GetThemeColor(theme, ThemeElement.Control);
            ctl.ForeColor = GetThemeColor(theme, ThemeElement.ControlText);

            Color faceTop, faceBottom, borderColor;
            bool decorated = TryGetThemeColor(theme, ThemeElement.ControlFaceTop, out faceTop)
                & TryGetThemeColor(theme, ThemeElement.ControlFaceBottom, out faceBottom)
                & TryGetThemeColor(theme, ThemeElement.ControlBorder, out borderColor);

            if (decorated && !theme.SysDefault) {
                ApplyDecor(ctl, new DecorState(faceTop, faceBottom, borderColor, 8, true));
            } else {
                ApplyDecor(ctl, null);
            }
        }

        private static void ThemeHyperViewHandler(IThemedView view, Component component, Theme theme)
        {
            var ctl = (HyperView)component;
            ctl.BackColor = GetThemeColor(theme, ThemeElement.Control);
            ctl.ForeColor = GetThemeColor(theme, ThemeElement.ControlText);
            ctl.LinkColor = GetThemeColor(theme, ThemeElement.Link);
            ctl.BorderStyle = (theme.SysDefault) ? BorderStyle.Fixed3D : BorderStyle.FixedSingle;

            ThemeContextMenuStripHandler(view, component, theme);
        }

        private static void ThemeCustomChartHandler(IThemedView view, Component component, Theme theme)
        {
            var ctl = (CustomChart)component;
            ctl.BackColor = GetThemeColor(theme, ThemeElement.Control);
            ctl.ForeColor = GetThemeColor(theme, ThemeElement.ControlText);
            ctl.BorderStyle = (theme.SysDefault) ? BorderStyle.Fixed3D : BorderStyle.FixedSingle;

            // tree charts re-layout with the theme font and repaint the themed decorations
            if (ctl is TreeChartBox treeBox) {
                treeBox.OnThemeChanged();
            }

            ThemeContextMenuStripHandler(view, component, theme);
        }

        private static void GetParentDependentColors(Control control, Theme theme, out Color backColor, out Color foreColor)
        {
            var ctlParent = control.Parent;

            backColor = ctlParent.BackColor;

            if (ctlParent is Form frm) {
                if (!frm.Modal) {
                    // window
                    foreColor = GetThemeColor(theme, ThemeElement.WindowText);
                } else {
                    // dialog
                    foreColor = GetThemeColor(theme, ThemeElement.DialogText);
                }
            } else {
                foreColor = GetThemeColor(theme, ThemeElement.ControlText);
            }
        }

        private static void ThemeLabelHandler(IThemedView view, Component component, Theme theme)
        {
            var ctl = (Label)component;

            Color backColor, foreColor;
            GetParentDependentColors(ctl, theme, out backColor, out foreColor);

            ctl.BackColor = backColor;
            ctl.ForeColor = foreColor;
        }

        private static void ThemeListBoxHandler(IThemedView view, Component component, Theme theme)
        {
            var ctl = (ListBox)component;
            ctl.BackColor = GetThemeColor(theme, ThemeElement.Editor);
            ctl.ForeColor = GetThemeColor(theme, ThemeElement.EditorText);
        }

        private static void ThemeListViewHandler(IThemedView view, Component component, Theme theme)
        {
            if (component is GKListView) {
                // extended
                var ctl = (GKListView)component;
                ctl.BackColor = GetThemeColor(theme, ThemeElement.Grid);
                ctl.ForeColor = GetThemeColor(theme, ThemeElement.GridText);

                if (theme.SysDefault) {
                    ctl.Appearance.Reset();
                } else {
                    ctl.Appearance.BackColor = GetThemeColor(theme, ThemeElement.Grid);
                    ctl.Appearance.Header = GetThemeColor(theme, ThemeElement.GridHeader);
                    ctl.Appearance.HeaderText = GetThemeColor(theme, ThemeElement.GridHeaderText);

                    if (TryGetThemeColor(theme, ThemeElement.ControlBorder, out Color headerBorder)) {
                        ctl.Appearance.HeaderBorder = headerBorder;
                    } else {
                        ctl.Appearance.HeaderBorder = SystemColors.ControlDark;
                    }

                    if (TryGetThemeColor(theme, ThemeElement.GridSelection, out Color gridSel)) {
                        ctl.Appearance.ItemSelected = gridSel;
                    } else {
                        ctl.Appearance.ItemSelected = SystemColors.Highlight;
                    }

                    if (TryGetThemeColor(theme, ThemeElement.GridSelectionText, out Color gridSelText)) {
                        ctl.Appearance.ItemSelectedText = gridSelText;
                    } else {
                        ctl.Appearance.ItemSelectedText = SystemColors.HighlightText;
                    }
                }

                ctl.ResetCache();
                ctl.InvalidateThemeHeader();
            } else {
                // standard
                var ctl = (ListView)component;
                ctl.BackColor = GetThemeColor(theme, ThemeElement.Grid);
                ctl.ForeColor = GetThemeColor(theme, ThemeElement.GridText);
            }

            ThemeContextMenuStripHandler(view, component, theme);
        }

        private static void ThemeNumericUpDownHandler(IThemedView view, Component component, Theme theme)
        {
            var ctl = (NumericUpDown)component;
            ctl.BackColor = GetThemeColor(theme, ThemeElement.Editor);
            ctl.ForeColor = GetThemeColor(theme, ThemeElement.EditorText);
        }

        private static void ThemePanelHandler(IThemedView view, Component component, Theme theme)
        {
            if (component is TableLayoutPanel tbl) {
                Color backColor, foreColor;
                GetParentDependentColors(tbl, theme, out backColor, out foreColor);

                tbl.BackColor = backColor;
                tbl.ForeColor = foreColor;
            } else {
                var ctl = (Panel)component;
                ctl.BackColor = GetThemeColor(theme, ThemeElement.Control);
                ctl.ForeColor = GetThemeColor(theme, ThemeElement.ControlText);

                // gradient decor only for plain panels, not for drawing canvases with their own OnPaint
                if (!(ctl is ScrollablePanel) && !(ctl is LogChart)) {
                    Color faceTop, faceBottom;
                    bool decorated = TryGetThemeColor(theme, ThemeElement.ControlFaceTop, out faceTop)
                        & TryGetThemeColor(theme, ThemeElement.ControlFaceBottom, out faceBottom);

                    if (decorated && !theme.SysDefault) {
                        ApplyDecor(ctl, new DecorState(faceTop, faceBottom, Color.Empty, 0, false));
                    } else {
                        ApplyDecor(ctl, null);
                    }
                }
            }

            ThemeContextMenuStripHandler(view, component, theme);
        }

        private static void ThemePictureBoxHandler(IThemedView view, Component component, Theme theme)
        {
            var ctl = (PictureBox)component;
            ctl.BackColor = GetThemeColor(theme, ThemeElement.Control);
            ctl.ForeColor = GetThemeColor(theme, ThemeElement.ControlText);
        }

        private static void ThemeProgressBarHandler(IThemedView view, Component component, Theme theme)
        {
            var ctl = (ProgressBar)component;
            ctl.BackColor = GetThemeColor(theme, ThemeElement.Control);
            ctl.ForeColor = GetThemeColor(theme, ThemeElement.ControlText);
        }

        private static void ThemeRadioButtonHandler(IThemedView view, Component component, Theme theme)
        {
            var ctl = (RadioButton)component;
            ctl.BackColor = ctl.Parent.BackColor;
            ctl.ForeColor = GetThemeColor(theme, ThemeElement.ControlText);
        }

        private static void ThemeTextBoxHandler(IThemedView view, Component component, Theme theme)
        {
            var ctl = (TextBoxBase)component;
            ctl.BackColor = GetThemeColor(theme, ThemeElement.Editor);
            ctl.ForeColor = GetThemeColor(theme, ThemeElement.EditorText);

            //ctl.BorderStyle = (!theme.SysDefault) ? BorderStyle.FixedSingle : BorderStyle.Fixed3D;

            ThemeContextMenuStripHandler(view, component, theme);
        }

        private static void ThemeScrollBarHandler(IThemedView view, Component component, Theme theme)
        {
            var ctl = (ScrollBar)component;
            ctl.BackColor = GetThemeColor(theme, ThemeElement.Control);
            ctl.ForeColor = GetThemeColor(theme, ThemeElement.ControlText);
        }

        private static void ThemeStatusBarHandler(IThemedView view, Component component, Theme theme)
        {
            var ctl = (StatusBar)component;
            ctl.BackColor = GetThemeColor(theme, ThemeElement.Control);
            ctl.ForeColor = GetThemeColor(theme, ThemeElement.ControlText);
        }

        private static void ThemeStatusBarPanelHandler(IThemedView view, Component component, Theme theme)
        {
            //var ctl = (StatusBarPanel)component;
            //ctl.BackColor = theme.Colors[ThemeColor.Control);
            //ctl.ForeColor = theme.Colors[ThemeColor.ControlText);
        }

        private static void ThemeTabControlHandler(IThemedView view, Component component, Theme theme)
        {
            // In WinForms's TabControl Tab.BackColor (Appearance) - its color of Tab!

            if (component is GKTabControl) {
                // extended
                var ctl = (GKTabControl)component;
                ctl.BackColor = GetThemeColor(theme, ThemeElement.Control);
                ctl.ForeColor = GetThemeColor(theme, ThemeElement.ControlText);

                if (theme.SysDefault) {
                    ctl.Appearance.Reset();
                } else {
                    ctl.Appearance.BackColor = GetThemeColor(theme, ThemeElement.Control);
                    ctl.Appearance.Tab = GetThemeColor(theme, ThemeElement.Tab);
                    ctl.Appearance.TabHighlight = GetThemeColor(theme, ThemeElement.TabHighlight);
                    ctl.Appearance.TabSelected = GetThemeColor(theme, ThemeElement.TabSelected);

                    Color empty = Color.Empty;
                    ctl.Appearance.TabTextSelected = TryGetThemeColor(theme, ThemeElement.ButtonText, out Color tabText) ? tabText : empty;
                    ctl.Appearance.TabUnderline = TryGetThemeColor(theme, ThemeElement.Glow, out Color tabUnderline) ? tabUnderline : empty;
                }
            } else {
                // standard
                var ctl = (TabControl)component;
                ctl.BackColor = GetThemeColor(theme, ThemeElement.Control);
                ctl.ForeColor = GetThemeColor(theme, ThemeElement.ControlText);
            }
        }

        private static void ThemeTabPageHandler(IThemedView view, Component component, Theme theme)
        {
            // In WinForms's TabPage BackColor - its background of Page, not Tab!

            var ctl = (TabPage)component;
            ctl.BackColor = GetThemeColor(theme, ThemeElement.Control);
            ctl.ForeColor = GetThemeColor(theme, ThemeElement.ControlText);

            Color faceTop, faceBottom;
            bool decorated = TryGetThemeColor(theme, ThemeElement.ControlFaceTop, out faceTop)
                & TryGetThemeColor(theme, ThemeElement.ControlFaceBottom, out faceBottom);

            if (decorated && !theme.SysDefault) {
                ApplyDecor(ctl, new DecorState(faceTop, faceBottom, Color.Empty, 0, false));
            } else {
                ApplyDecor(ctl, null);
            }
        }

        private static void ThemeContextMenuStripHandler(IThemedView view, Component component, Theme theme)
        {
            var ctl = component as Control;
            if (ctl != null && ctl.ContextMenuStrip != null) {
                ThemeToolStripHandler(view, ctl.ContextMenuStrip, theme);
            }
        }

        private static void ThemeToolStripHandler(IThemedView view, Component component, Theme theme)
        {
            var ctl = (ToolStrip)component;
            ctl.BackColor = GetThemeColor(theme, ThemeElement.Strip);
            ctl.ForeColor = GetThemeColor(theme, ThemeElement.ButtonText);

            ctl.Renderer = (theme.SysDefault) ? new ToolStripProfessionalRenderer() : new TSRenderer(theme);

            int toolSize = GetThemeInt(ThemeElement.ToolItemsImageSize);
            ctl.ImageScalingSize = new Size(toolSize, toolSize);

            foreach (ToolStripItem item in ctl.Items) {
                ApplyTheme(view, item, theme);
            }
        }

        private static void ThemeToolStripItemHandler(IThemedView view, Component component, Theme theme)
        {
            var ctl = (ToolStripItem)component;
            ctl.BackColor = GetThemeColor(theme, ThemeElement.Dropdown);
            ctl.ForeColor = GetThemeColor(theme, ThemeElement.ButtonText);

            if (ctl is ToolStripDropDownItem dropdownItem) {
                ThemeToolStripHandler(view, dropdownItem.DropDown, theme);
            } else if (ctl is ToolStripSeparator) {
                if (theme.SysDefault) {
                } else {
                }
            } else if (ctl is ToolStripStatusLabel statusLabel) {
                statusLabel.BorderStyle = (theme.SysDefault) ? Border3DStyle.Sunken : Border3DStyle.Adjust; // Flat
            }
        }

        private static void ThemeTreeViewHandler(IThemedView view, Component component, Theme theme)
        {
            var ctl = (TreeView)component;
            ctl.BackColor = GetThemeColor(theme, ThemeElement.Editor);
            ctl.ForeColor = GetThemeColor(theme, ThemeElement.EditorText);

            ThemeContextMenuStripHandler(view, component, theme);
        }

        private static void ThemeBaseControlHandler(IThemedView view, Component component, Theme theme)
        {
            var ctl = (Control)component;
            ctl.BackColor = GetThemeColor(theme, ThemeElement.Control);
            ctl.ForeColor = GetThemeColor(theme, ThemeElement.ControlText);

            ThemeContextMenuStripHandler(view, component, theme);
        }

        private static void RegisterControlHandlers()
        {
            RegisterControlHandler(typeof(Button), ThemeButtonHandler);
            RegisterControlHandler(typeof(CheckBox), ThemeCheckBoxHandler);
            RegisterControlHandler(typeof(ComboBox), ThemeComboBoxHandler);
            RegisterControlHandler(typeof(ContextMenuStrip), ThemeToolStripHandler);
            RegisterControlHandler(typeof(DataGridView), ThemeDataGridViewHandler);
            RegisterControlHandler(typeof(Form), ThemeFormHandler);
            RegisterControlHandler(typeof(GroupBox), ThemeGroupBoxHandler);
            RegisterControlHandler(typeof(Label), ThemeLabelHandler);
            RegisterControlHandler(typeof(ListBox), ThemeListBoxHandler); // only plugins, not host
            RegisterControlHandler(typeof(ListView), ThemeListViewHandler);
            RegisterControlHandler(typeof(MaskedTextBox), ThemeTextBoxHandler);
            RegisterControlHandler(typeof(MenuStrip), ThemeToolStripHandler);
            RegisterControlHandler(typeof(NumericUpDown), ThemeNumericUpDownHandler);
            RegisterControlHandler(typeof(Panel), ThemePanelHandler);
            RegisterControlHandler(typeof(PictureBox), ThemePictureBoxHandler);
            RegisterControlHandler(typeof(ProgressBar), ThemeProgressBarHandler);
            RegisterControlHandler(typeof(RadioButton), ThemeRadioButtonHandler);
            RegisterControlHandler(typeof(RichTextBox), ThemeTextBoxHandler);
            RegisterControlHandler(typeof(ScrollBar), ThemeScrollBarHandler);
            RegisterControlHandler(typeof(SplitContainer), ThemeBaseControlHandler);
            RegisterControlHandler(typeof(StatusBar), ThemeStatusBarHandler);
            RegisterControlHandler(typeof(StatusBarPanel), ThemeStatusBarPanelHandler);
            RegisterControlHandler(typeof(StatusStrip), ThemeToolStripHandler);
            RegisterControlHandler(typeof(TableLayoutPanel), ThemePanelHandler);
            RegisterControlHandler(typeof(TabControl), ThemeTabControlHandler);
            RegisterControlHandler(typeof(TabPage), ThemeTabPageHandler);
            RegisterControlHandler(typeof(TextBox), ThemeTextBoxHandler);
            RegisterControlHandler(typeof(ToolStrip), ThemeToolStripHandler);
            RegisterControlHandler(typeof(ToolStripButton), ThemeToolStripItemHandler);
            RegisterControlHandler(typeof(ToolStripComboBox), ThemeToolStripItemHandler);
            RegisterControlHandler(typeof(ToolStripDropDownButton), ThemeToolStripItemHandler);
            RegisterControlHandler(typeof(ToolStripMenuItem), ThemeToolStripItemHandler);
            RegisterControlHandler(typeof(ToolStripSeparator), ThemeToolStripItemHandler);
            RegisterControlHandler(typeof(ToolStripStatusLabel), ThemeToolStripItemHandler);
            RegisterControlHandler(typeof(TrackBar), ThemeBaseControlHandler);
            RegisterControlHandler(typeof(TreeView), ThemeTreeViewHandler);

            RegisterControlHandler(typeof(MenuItemEx), ThemeToolStripItemHandler);

            RegisterControlHandler(typeof(ArborViewer), ThemeBaseControlHandler);
            RegisterControlHandler(typeof(FilterGridView), ThemeFilterGridViewHandler);
            RegisterControlHandler(typeof(GKAccordion), ThemeAccordionHandler);
            RegisterControlHandler(typeof(GKTabControl), ThemeTabControlHandler);
            RegisterControlHandler(typeof(GKComboBox), ThemeComboBoxHandler);
            RegisterControlHandler(typeof(GKDateBox), ThemeTextBoxHandler);
            RegisterControlHandler(typeof(GKDateControl), ThemeBaseControlHandler);
            RegisterControlHandler(typeof(GKListView), ThemeListViewHandler);
            RegisterControlHandler(typeof(GKPortrait), ThemeBaseControlHandler);
            RegisterControlHandler(typeof(GKTextBox), ThemeTextBoxHandler);
            RegisterControlHandler(typeof(HyperView), ThemeHyperViewHandler);
            RegisterControlHandler(typeof(ImageBox), ThemePanelHandler);
            RegisterControlHandler(typeof(ImageView), ThemeImageViewHandler);
            RegisterControlHandler(typeof(LogChart), ThemePanelHandler);
            RegisterControlHandler(typeof(CustomChart), ThemeCustomChartHandler);
        }

        private static void RegisterControlHandler(Type controlType, ThemeControlHandler handler)
        {
            fControlHandlers.Add(controlType, handler);
        }

        private static ThemeControlHandler GetControlHandler(Component component)
        {
            var compType = component.GetType();

            ThemeControlHandler handler;
            if (fControlHandlers.TryGetValue(compType, out handler))
                return handler;

            foreach (var pair in fControlHandlers) {
                Type baseType = pair.Key;
                if (baseType.IsAssignableFrom(compType)) {
                    return pair.Value;
                }
            }

            return null;
        }

        #endregion

        #region Decor painter

        private static readonly ConditionalWeakTable<Control, DecorState> fDecorTable = new ConditionalWeakTable<Control, DecorState>();

        private sealed class DecorState
        {
            public readonly Color FaceTop;
            public readonly Color FaceBottom;
            public readonly Color BorderColor;
            public readonly int Radius;
            public readonly bool GroupBoxMode;
            public readonly PaintEventHandler Handler;

            public DecorState(Color faceTop, Color faceBottom, Color borderColor, int radius, bool groupBoxMode)
            {
                FaceTop = faceTop;
                FaceBottom = faceBottom;
                BorderColor = borderColor;
                Radius = radius;
                GroupBoxMode = groupBoxMode;
                Handler = DecorPaintHandler;
            }

            private static void DecorPaintHandler(object sender, PaintEventArgs e)
            {
                var ctl = sender as Control;
                DecorState state;
                if (ctl == null || e == null || !fDecorTable.TryGetValue(ctl, out state)) return;

                if (state.GroupBoxMode) {
                    PaintGroupBox(state, ctl, e.Graphics);
                } else {
                    PaintGradient(state, ctl, e.Graphics);
                }
            }
        }

        private static void ApplyDecor(Control ctl, DecorState decor)
        {
            if (ctl == null) return;

            DecorState existing;
            if (fDecorTable.TryGetValue(ctl, out existing)) {
                ctl.Paint -= existing.Handler;
                fDecorTable.Remove(ctl);
            }

            if (decor != null) {
                fDecorTable.Add(ctl, decor);
                ctl.Paint += decor.Handler;
                SetDoubleBuffered(ctl);
            }

            ctl.Invalidate();
        }

        private static void SetDoubleBuffered(Control ctl)
        {
            try {
                PropertyInfo prop = typeof(Control).GetProperty("DoubleBuffered",
                    BindingFlags.Instance | BindingFlags.NonPublic);
                if (prop != null) {
                    prop.SetValue(ctl, true, null);
                }
            } catch {
                // non-critical
            }
        }

        private static GraphicsPath CreateRoundedRectPath(Rectangle rt, int radius)
        {
            var path = new GraphicsPath();
            if (radius <= 0) {
                path.AddRectangle(rt);
                return path;
            }

            int d = radius * 2;
            path.AddArc(rt.X, rt.Y, d, d, 180, 90);
            path.AddArc(rt.Right - d - 1, rt.Y, d, d, 270, 90);
            path.AddArc(rt.Right - d - 1, rt.Bottom - d - 1, d, d, 0, 90);
            path.AddArc(rt.X, rt.Bottom - d - 1, d, d, 90, 90);
            path.CloseFigure();
            return path;
        }

        private static void PaintGradient(DecorState state, Control ctl, Graphics gfx)
        {
            Rectangle rt = ctl.ClientRectangle;
            if (rt.Width <= 0 || rt.Height <= 0) return;

            using (var brush = new LinearGradientBrush(rt, state.FaceTop, state.FaceBottom, LinearGradientMode.Vertical)) {
                gfx.FillRectangle(brush, rt);
            }
        }

        private static void PaintGroupBox(DecorState state, Control ctl, Graphics gfx)
        {
            Rectangle rt = ctl.ClientRectangle;
            if (rt.Width <= 4 || rt.Height <= 4) return;

            Color parentBack = (ctl.Parent != null) ? ctl.Parent.BackColor : ctl.BackColor;

            // wipe native border and legend
            using (var brush = new SolidBrush(parentBack)) {
                gfx.FillRectangle(brush, rt);
            }

            Rectangle inner = new Rectangle(rt.X + 1, rt.Y + 1, rt.Width - 2, rt.Height - 2);

            using (var path = CreateRoundedRectPath(inner, state.Radius)) {
                using (var grad = new LinearGradientBrush(rt, state.FaceTop, state.FaceBottom, LinearGradientMode.Vertical)) {
                    gfx.FillPath(grad, path);
                }
                using (var pen = new Pen(state.BorderColor)) {
                    gfx.DrawPath(pen, path);
                }
            }

            // clear the border segment behind the legend, like the native GroupBox
            Size textSize = TextRenderer.MeasureText(ctl.Text, ctl.Font);
            int textX = rt.X + 8;
            int textY = rt.Y + 2;
            Rectangle gap = new Rectangle(textX - 6, textY - 2, textSize.Width + 12, Math.Min(textSize.Height + 4, 18));
            using (var brush = new SolidBrush(parentBack)) {
                gfx.FillRectangle(brush, gap);
            }

            TextRenderer.DrawText(gfx, ctl.Text, ctl.Font, new Point(textX, textY), ctl.ForeColor, parentBack,
                TextFormatFlags.Default);
        }

        #endregion

        #region Helpers

        private class TSRenderer : ToolStripProfessionalRenderer
        {
            private readonly Theme fTheme;

            public TSRenderer(Theme theme) : base(new TMColors(theme))
            {
                fTheme = theme;
            }

            private Color GetThemeColor(ThemeElement element)
            {
                object elemValue;
                if (fTheme.Elements.TryGetValue(element, out elemValue) && elemValue is Color) {
                    return (Color)elemValue;
                }

                return Color.Black;
            }

            private void RenderSeparatorInternal(Graphics g, ToolStripItem item, Rectangle bounds, bool vertical)
            {
                Color separatorDark = GetThemeColor(ThemeElement.MenuBorder);
                Color separatorLight = GetThemeColor(ThemeElement.MenuBorder);
                using (Pen pen = new Pen(separatorDark))
                using (Pen pen2 = new Pen(separatorLight)) {
                    bool isSeparator = item is ToolStripSeparator;
                    bool isNotDropdown = false;
                    if (isSeparator) {
                        if (vertical) {
                            if (!item.IsOnDropDown) {
                                bounds.Y += 3;
                                bounds.Height = Math.Max(0, bounds.Height - 6);
                            }
                        } else {
                            ToolStripDropDownMenu toolStripDropDownMenu = item.GetCurrentParent() as ToolStripDropDownMenu;
                            if (toolStripDropDownMenu != null) {
                                if (toolStripDropDownMenu.RightToLeft == RightToLeft.No) {
                                    bounds.X += toolStripDropDownMenu.Padding.Left - 2;
                                    bounds.Width = toolStripDropDownMenu.Width - bounds.X;
                                } else {
                                    bounds.X += 2;
                                    bounds.Width = toolStripDropDownMenu.Width - bounds.X - toolStripDropDownMenu.Padding.Right;
                                }
                            } else {
                                isNotDropdown = true;
                            }
                        }
                    }

                    if (vertical) {
                        if (bounds.Height >= 4) {
                            bounds.Inflate(0, -2);
                        }

                        bool rtl = item.RightToLeft == RightToLeft.Yes;
                        Pen pen3 = (rtl ? pen2 : pen);
                        Pen pen4 = (rtl ? pen : pen2);
                        int num = bounds.Width / 2;
                        g.DrawLine(pen3, num, bounds.Top, num, bounds.Bottom - 1);
                        num++;
                        g.DrawLine(pen4, num, bounds.Top + 1, num, bounds.Bottom);
                    } else {
                        if (isNotDropdown && bounds.Width >= 4) {
                            bounds.Inflate(-2, 0);
                        }

                        int num2 = bounds.Height / 2;
                        g.DrawLine(pen, bounds.Left, num2, bounds.Right - 1, num2);
                        if (!isSeparator || isNotDropdown) {
                            num2++;
                            g.DrawLine(pen2, bounds.Left + 1, num2, bounds.Right - 1, num2);
                        }
                    }
                }
            }

            protected override void OnRenderSeparator(ToolStripSeparatorRenderEventArgs e)
            {
                RenderSeparatorInternal(e.Graphics, e.Item, e.Item.Bounds, e.Vertical);
            }

            protected override void OnRenderArrow(ToolStripArrowRenderEventArgs e)
            {
                var tsMenuItem = e.Item as ToolStripMenuItem;
                if (tsMenuItem != null)
                    e.ArrowColor = GetThemeColor(ThemeElement.MenuBorder);
                base.OnRenderArrow(e);
            }

            protected override void OnRenderToolStripBorder(ToolStripRenderEventArgs e)
            {
                if (e.ToolStrip is ToolStripDropDown) {
                    base.OnRenderToolStripBorder(e);
                } else {
                    // strips: single brass hairline at the bottom edge instead of the full frame
                    Color lineColor;
                    if (!fTheme.Elements.TryGetValue(ThemeElement.StripBorder, out object elemValue) || !(elemValue is Color)) {
                        lineColor = GetThemeColor(ThemeElement.MenuBorder);
                    } else {
                        lineColor = (Color)elemValue;
                    }

                    Rectangle rt = new Rectangle(0, e.ToolStrip.Height - 1, e.ToolStrip.Width, 1);
                    using (var brush = new SolidBrush(lineColor)) {
                        e.Graphics.FillRectangle(brush, rt);
                    }
                }
            }
        }

        public class TMColors : ProfessionalColorTable
        {
            private readonly Theme fTheme;

            public TMColors(Theme theme)
            {
                fTheme = theme;
            }

            private Color GetThemeColor(ThemeElement element)
            {
                object elemValue;
                if (fTheme.Elements.TryGetValue(element, out elemValue) && elemValue is Color) {
                    return (Color)elemValue;
                }

                return Color.Black;
            }

            private Color GetThemeColor(ThemeElement element, Color fallback)
            {
                object elemValue;
                if (fTheme.Elements.TryGetValue(element, out elemValue) && elemValue is Color) {
                    return (Color)elemValue;
                }

                return fallback;
            }

            private Color GetStripBorder()
            {
                return GetThemeColor(ThemeElement.StripBorder, GetThemeColor(ThemeElement.MenuBorder));
            }

            private Color GetMenuSelected()
            {
                return GetThemeColor(ThemeElement.MenuItemSelected, GetThemeColor(ThemeElement.Dropdown));
            }

            public override Color ImageMarginGradientBegin
            {
                get { return GetThemeColor(ThemeElement.Dropdown); }
            }
            public override Color ImageMarginGradientMiddle
            {
                get { return GetThemeColor(ThemeElement.Dropdown); }
            }
            public override Color ImageMarginGradientEnd
            {
                get { return GetThemeColor(ThemeElement.Dropdown); }
            }

            public override Color MenuBorder
            {
                get { return GetThemeColor(ThemeElement.MenuBorder); }
            }

            public override Color MenuItemBorder
            {
                get { return GetThemeColor(ThemeElement.MenuBorder); }
            }

            public override Color MenuItemPressedGradientBegin
            {
                get { return GetThemeColor(ThemeElement.Dropdown); }
            }
            public override Color MenuItemPressedGradientMiddle
            {
                get { return GetThemeColor(ThemeElement.Dropdown); }
            }
            public override Color MenuItemPressedGradientEnd
            {
                get { return GetThemeColor(ThemeElement.Dropdown); }
            }

            public override Color MenuItemSelected
            {
                get { return GetMenuSelected(); }
            }

            public override Color MenuItemSelectedGradientBegin
            {
                get { return GetMenuSelected(); }
            }
            public override Color MenuItemSelectedGradientEnd
            {
                get { return GetMenuSelected(); }
            }

            public override Color MenuStripGradientBegin
            {
                get { return GetThemeColor(ThemeElement.Strip); }
            }
            public override Color MenuStripGradientEnd
            {
                get { return GetThemeColor(ThemeElement.Strip); }
            }

            public override Color SeparatorDark
            {
                get { return GetThemeColor(ThemeElement.MenuBorder); }
            }
            public override Color SeparatorLight
            {
                get { return GetThemeColor(ThemeElement.MenuBorder); }
            }

            public override Color ToolStripBorder
            {
                get { return GetStripBorder(); }
            }

            public override Color ToolStripContentPanelGradientBegin
            {
                get { return GetThemeColor(ThemeElement.Strip); }
            }
            public override Color ToolStripContentPanelGradientEnd
            {
                get { return GetThemeColor(ThemeElement.Strip); }
            }

            public override Color ToolStripDropDownBackground
            {
                get { return GetThemeColor(ThemeElement.Dropdown); }
            }

            public override Color ToolStripGradientBegin
            {
                get { return GetThemeColor(ThemeElement.Strip); }
            }
            public override Color ToolStripGradientMiddle
            {
                get { return GetThemeColor(ThemeElement.Strip); }
            }
            public override Color ToolStripGradientEnd
            {
                get { return GetThemeColor(ThemeElement.Strip); }
            }

            public override Color StatusStripGradientBegin
            {
                get { return GetThemeColor(ThemeElement.Strip); }
            }
            public override Color StatusStripGradientEnd
            {
                get { return GetThemeColor(ThemeElement.Strip); }
            }

            public override Color ToolStripPanelGradientBegin
            {
                get { return GetThemeColor(ThemeElement.Strip); }
            }
            public override Color ToolStripPanelGradientEnd
            {
                get { return GetThemeColor(ThemeElement.Strip); }
            }

            public override Color GripDark
            {
                get { return GetStripBorder(); }
            }
            public override Color GripLight
            {
                get { return GetThemeColor(ThemeElement.Strip); }
            }

            public override Color OverflowButtonGradientBegin
            {
                get { return GetThemeColor(ThemeElement.Strip); }
            }
            public override Color OverflowButtonGradientMiddle
            {
                get { return GetThemeColor(ThemeElement.Strip); }
            }
            public override Color OverflowButtonGradientEnd
            {
                get { return GetStripBorder(); }
            }

            public override Color ButtonSelectedGradientBegin
            {
                get { return GetMenuSelected(); }
            }
            public override Color ButtonSelectedGradientMiddle
            {
                get { return GetMenuSelected(); }
            }
            public override Color ButtonSelectedGradientEnd
            {
                get { return GetMenuSelected(); }
            }
            public override Color ButtonSelectedHighlight
            {
                get { return GetMenuSelected(); }
            }

            public override Color ButtonPressedGradientBegin
            {
                get { return GetMenuSelected(); }
            }
            public override Color ButtonPressedGradientMiddle
            {
                get { return GetMenuSelected(); }
            }
            public override Color ButtonPressedGradientEnd
            {
                get { return GetMenuSelected(); }
            }
            public override Color ButtonPressedHighlight
            {
                get { return GetMenuSelected(); }
            }

            public override Color ButtonSelectedBorder
            {
                get { return GetThemeColor(ThemeElement.MenuBorder); }
            }
            public override Color ButtonPressedBorder
            {
                get { return GetThemeColor(ThemeElement.MenuBorder); }
            }

            public override Color CheckBackground
            {
                get { return GetMenuSelected(); }
            }
            public override Color CheckSelectedBackground
            {
                get { return GetMenuSelected(); }
            }
            public override Color CheckPressedBackground
            {
                get { return GetMenuSelected(); }
            }
        }

        #endregion
    }
}
