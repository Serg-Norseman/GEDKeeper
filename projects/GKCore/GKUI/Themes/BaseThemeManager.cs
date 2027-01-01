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
using System.Linq;
using BSLib;
using GKCore;
using GKCore.Design.Graphics;
using GKCore.Options;
using GKCore.Utilities;

namespace GKUI.Themes
{
    public abstract class BaseThemeManager : IThemeManager
    {
        public const string DefaultThemeName = "Default";

        protected static ThemeElementType[] fThemeElementTypes;

        protected static Theme fCurrentTheme;

        protected Dictionary<string, Theme> fThemes = new Dictionary<string, Theme>();

        public List<Theme> Themes
        {
            get { return fThemes.Values.ToList(); }
        }

        public Theme CurrentTheme
        {
            get { return fCurrentTheme; }
        }

        public BaseThemeManager()
        {
            fThemeElementTypes = new ThemeElementType[] {
                ThemeElementType.String, // ThemeElement.None

                ThemeElementType.String, // ThemeElement.Font
                ThemeElementType.Float,  // ThemeElement.FontSize

                ThemeElementType.Color, // ThemeElement.Editor
                ThemeElementType.Color, // ThemeElement.EditorText

                ThemeElementType.Color, // ThemeElement.Control
                ThemeElementType.Color, // ThemeElement.ControlText

                ThemeElementType.Color, // ThemeElement.Window
                ThemeElementType.Color, // ThemeElement.WindowText

                ThemeElementType.Color, // ThemeElement.Dialog
                ThemeElementType.Color, // ThemeElement.DialogText

                ThemeElementType.Color, // ThemeElement.ButtonFace
                ThemeElementType.Color, // ThemeElement.AccentButtonFace
                ThemeElementType.Color, // ThemeElement.ButtonBorder
                ThemeElementType.Color, // ThemeElement.ButtonText

                ThemeElementType.Color, // ThemeElement.Strip
                ThemeElementType.Color, // ThemeElement.Dropdown
                ThemeElementType.Color, // ThemeElement.MenuBorder
                ThemeElementType.Color, // ThemeElement.MenuItemSelected

                ThemeElementType.Color, // ThemeElement.Link

                ThemeElementType.Color, // ThemeElement.Grid
                ThemeElementType.Color, // ThemeElement.GridHeader
                ThemeElementType.Color, // ThemeElement.GridHeaderText
                ThemeElementType.Color, // ThemeElement.GridText

                ThemeElementType.Color, // ThemeElement.Tab
                ThemeElementType.Color, // ThemeElement.TabHighlight
                ThemeElementType.Color, // ThemeElement.TabSelected

                ThemeElementType.Color, // ThemeElement.HighlightReadabilityRows
                ThemeElementType.Color, // ThemeElement.HighlightUnparentedIndi
                ThemeElementType.Color, // ThemeElement.HighlightUnmarriedIndi
                ThemeElementType.Color, // ThemeElement.HighlightInaccessibleFiles

                ThemeElementType.Integer, // ThemeElement.ToolItemsImageSize

                ThemeElementType.Image, // ThemeElement.Glyph_FileNew
                ThemeElementType.Image, // ThemeElement.Glyph_FileLoad
                ThemeElementType.Image, // ThemeElement.Glyph_FileSave
                ThemeElementType.Image, // ThemeElement.Glyph_FileProperties
                ThemeElementType.Image, // ThemeElement.Glyph_Export
                ThemeElementType.Image, // ThemeElement.Glyph_ExportTable
                ThemeElementType.Image, // ThemeElement.Glyph_Exit

                ThemeElementType.Image, // ThemeElement.Glyph_RecordAdd
                ThemeElementType.Image, // ThemeElement.Glyph_RecordEdit
                ThemeElementType.Image, // ThemeElement.Glyph_RecordDelete
                ThemeElementType.Image, // ThemeElement.Glyph_Search
                ThemeElementType.Image, // ThemeElement.Glyph_Filter

                ThemeElementType.Image, // ThemeElement.Glyph_TreeAncestors
                ThemeElementType.Image, // ThemeElement.Glyph_TreeDescendants
                ThemeElementType.Image, // ThemeElement.Glyph_TreeBoth
                ThemeElementType.Image, // ThemeElement.Glyph_Pedigree
                ThemeElementType.Image, // ThemeElement.Glyph_Maps
                ThemeElementType.Image, // ThemeElement.Glyph_Stats

                ThemeElementType.Image, // ThemeElement.Glyph_Organizer
                ThemeElementType.Image, // ThemeElement.Glyph_Slideshow
                ThemeElementType.Image, // ThemeElement.Glyph_Settings

                ThemeElementType.Image, // ThemeElement.Glyph_Help
                ThemeElementType.Image, // ThemeElement.Glyph_About

                ThemeElementType.Image, // ThemeElement.Glyph_Prev
                ThemeElementType.Image, // ThemeElement.Glyph_Next
                ThemeElementType.Image, // ThemeElement.Glyph_SendMail
                ThemeElementType.Image, // ThemeElement.Glyph_PartialView

                ThemeElementType.Image, // ThemeElement.Glyph_Accept
                ThemeElementType.Image, // ThemeElement.Glyph_Cancel

                ThemeElementType.Image, // ThemeElement.Glyph_ItemAdd
                ThemeElementType.Image, // ThemeElement.Glyph_ItemEdit
                ThemeElementType.Image, // ThemeElement.Glyph_ItemDelete
                ThemeElementType.Image, // ThemeElement.Glyph_LinkJump
                ThemeElementType.Image, // ThemeElement.Glyph_MoveUp
                ThemeElementType.Image, // ThemeElement.Glyph_MoveDown
                ThemeElementType.Image, // ThemeElement.Glyph_Copy
                ThemeElementType.Image, // ThemeElement.Glyph_Cut
                ThemeElementType.Image, // ThemeElement.Glyph_Paste

                ThemeElementType.Image, // ThemeElement.Glyph_ImageSave
                ThemeElementType.Image, // ThemeElement.Glyph_DocPrint
                ThemeElementType.Image, // ThemeElement.Glyph_DocPreview

                ThemeElementType.Image, // ThemeElement.Glyph_Start
                ThemeElementType.Image, // ThemeElement.Glyph_Stop

                ThemeElementType.Image, // ThemeElement.Glyph_Undo
                ThemeElementType.Image, // ThemeElement.Glyph_Redo

                ThemeElementType.Image, // ThemeElement.Glyph_Attach
                ThemeElementType.Image, // ThemeElement.Glyph_Detach

                ThemeElementType.Image, // ThemeElement.Glyph_SizeToFit
                ThemeElementType.Image, // ThemeElement.Glyph_ZoomIn
                ThemeElementType.Image, // ThemeElement.Glyph_ZoomOut
                ThemeElementType.Image, // ThemeElement.Glyph_SetPortrait
                ThemeElementType.Image, // ThemeElement.Glyph_CopyName

                ThemeElementType.Image, // ThemeElement.Glyph_GenderFemale
                ThemeElementType.Image, // ThemeElement.Glyph_GenderMale
                ThemeElementType.Image, // ThemeElement.Glyph_Info
                ThemeElementType.Image, // ThemeElement.Glyph_Bookmark
                ThemeElementType.Image, // ThemeElement.Glyph_Expand
                ThemeElementType.Image, // ThemeElement.Glyph_Expand2

                ThemeElementType.Image, // ThemeElement.Glyph_ShieldNone
                ThemeElementType.Image, // ThemeElement.Glyph_ShieldMid
                ThemeElementType.Image, // ThemeElement.Glyph_ShieldMax

                ThemeElementType.Image, // ThemeElement.Glyph_GEDNew
                ThemeElementType.Image, // ThemeElement.Glyph_GEDLoad
                ThemeElementType.Image, // ThemeElement.Glyph_GEDSave

                ThemeElementType.Image, // ThemeElement.Glyph_CircleAncestors
                ThemeElementType.Image, // ThemeElement.Glyph_CircleDescendants

                ThemeElementType.Image, // ThemeElement.Glyph_Scripts
                ThemeElementType.Image, // ThemeElement.Glyph_FindAndReplace
                ThemeElementType.Image, // ThemeElement.Glyph_View
                ThemeElementType.Image, // ThemeElement.Glyph_Tools

                ThemeElementType.Image, // ThemeElement.Glyph_FamilyBook
                ThemeElementType.Image, // ThemeElement.Glyph_RelationshipCalculator

                ThemeElementType.Image, // ThemeElement.Glyph_Calculator
                ThemeElementType.Image, // ThemeElement.Glyph_Calendar

                ThemeElementType.Image, // ThemeElement.Glyph_SlideExpand
                ThemeElementType.Image, // ThemeElement.Glyph_SlideCollapse

                ThemeElementType.Color, // ThemeElement.Highlight
                ThemeElementType.Color, // ThemeElement.HighlightText

                ThemeElementType.Color, // ThemeElement.ButtonFaceTop
                ThemeElementType.Color, // ThemeElement.ButtonFaceBottom
                ThemeElementType.Color, // ThemeElement.ButtonFaceHot
                ThemeElementType.Color, // ThemeElement.ButtonFaceDown
                ThemeElementType.Color, // ThemeElement.AccentButtonText
                ThemeElementType.Color, // ThemeElement.AccentText

                ThemeElementType.Color, // ThemeElement.ControlFaceTop
                ThemeElementType.Color, // ThemeElement.ControlFaceBottom
                ThemeElementType.Color, // ThemeElement.ControlBorder

                ThemeElementType.Color, // ThemeElement.StripBorder
                ThemeElementType.Color, // ThemeElement.Glow

                ThemeElementType.Color, // ThemeElement.GridSelection
                ThemeElementType.Color, // ThemeElement.GridSelectionText

                ThemeElementType.Integer, // ThemeElement.DarkTitleBar

                ThemeElementType.Integer, // ThemeElement.TreeColorsOverride

                ThemeElementType.Color, // ThemeElement.TreeBackground
                ThemeElementType.Color, // ThemeElement.TreeLine
                ThemeElementType.Color, // ThemeElement.TreeLineShadow
                ThemeElementType.Color, // ThemeElement.TreeSelection

                ThemeElementType.Color, // ThemeElement.TreeMaleFace
                ThemeElementType.Color, // ThemeElement.TreeMaleBorder
                ThemeElementType.Color, // ThemeElement.TreeFemaleFace
                ThemeElementType.Color, // ThemeElement.TreeFemaleBorder
                ThemeElementType.Color, // ThemeElement.TreeUnkFace
                ThemeElementType.Color, // ThemeElement.TreeUnkBorder
                ThemeElementType.Color, // ThemeElement.TreeUnHusbandFace
                ThemeElementType.Color, // ThemeElement.TreeUnWifeFace

                ThemeElementType.Color, // ThemeElement.TreeText
                ThemeElementType.Color, // ThemeElement.TreeTextMale
                ThemeElementType.Color, // ThemeElement.TreeTextFemale
                ThemeElementType.Color, // ThemeElement.TreeTrackYes
                ThemeElementType.Color, // ThemeElement.TreeTrackNo
                ThemeElementType.Color, // ThemeElement.TreeDeceasedMark
                ThemeElementType.Color, // ThemeElement.TreeDupFace
                ThemeElementType.Color, // ThemeElement.TreeBridgeLine

                ThemeElementType.String, // ThemeElement.TreeFont
                ThemeElementType.Float,  // ThemeElement.TreeFontSize

                ThemeElementType.Color, // ThemeElement.CircleBackground
                ThemeElementType.Color, // ThemeElement.CircleLine
                ThemeElementType.Color, // ThemeElement.CircleText
                ThemeElementType.Color, // ThemeElement.CircleSegmentA
                ThemeElementType.Color, // ThemeElement.CircleSegmentB
                ThemeElementType.Color, // ThemeElement.CircleGroup
            };
        }

        protected static string GetThemesPath()
        {
            return GKUtils.GetAppPath() + "themes" + Path.DirectorySeparatorChar;
        }

        public void LoadThemes()
        {
            string path = GetThemesPath();
            if (!Directory.Exists(path)) return;

            try {
                string[] themeFiles = Directory.GetFiles(path, "*.yaml");
                foreach (string fn in themeFiles) {
                    Load(fn);
                }
            } catch (Exception ex) {
                Logger.WriteError("ThemeManager.LoadThemes(" + path + ")", ex);
            }
        }

        protected void Load(string fileName)
        {
            if (!File.Exists(fileName)) return;

            try {
                ThemeFile themeFile;
                using (var reader = new StreamReader(fileName)) {
                    string content = reader.ReadToEnd();
                    themeFile = YamlHelper.Deserialize<ThemeFile>(content);
                }

                var themeElements = new ThemeElementsDictionary();
                for (int i = 0; i < themeFile.Elements.Length; i++) {
                    var tfc = themeFile.Elements[i];
                    var telem = EnumHelper.Parse<ThemeElement>(tfc.Element);
                    var telType = fThemeElementTypes[(int)telem];

                    object tcVal;
                    switch (telType) {
                        case ThemeElementType.Float:
                            tcVal = (float)ConvertHelper.ParseFloat(tfc.Value, 8, true);
                            break;

                        case ThemeElementType.Integer:
                            tcVal = ConvertHelper.ParseInt(tfc.Value, 0);
                            break;

                        case ThemeElementType.Color:
                            tcVal = SysUtils.ParseColor(tfc.Value);
                            break;

                        case ThemeElementType.Image:
                        case ThemeElementType.String:
                        default:
                            tcVal = tfc.Value;
                            break;
                    }

                    themeElements.Add(telem, tcVal);
                }

                if (!IsThemeCompatible(themeFile.Implementations)) {
                    // skip silently: a theme incompatible with the current
                    // implementation must not appear anywhere in the program
                    return;
                }

                RegisterTheme(themeFile.Name, themeElements, false);
            } catch (Exception ex) {
                Logger.WriteError("ThemeManager.Load()", ex);
            }
        }

        /// <summary>
        /// Identifier of the current implementation ("v2", "v3", "vX"), used
        /// by the optional compatibility signature of themes
        /// (ThemeFile.Implementations); empty means no signature checking.
        /// </summary>
        public virtual string ImplementationId
        {
            get { return string.Empty; }
        }

        private bool IsThemeCompatible(string implementations)
        {
            if (string.IsNullOrWhiteSpace(implementations)) return true;

            string implId = ImplementationId;
            if (string.IsNullOrEmpty(implId)) return true;

            string[] tokens = implementations.Split(',');
            for (int i = 0; i < tokens.Length; i++) {
                if (string.Equals(tokens[i].Trim(), implId, StringComparison.OrdinalIgnoreCase)) {
                    return true;
                }
            }
            return false;
        }

        protected abstract object PreProcessElement(object telVal, ThemeElementType telType);

        private ThemeElementsDictionary PreProcessElements(ThemeElementsDictionary elements, bool sysDefault)
        {
            var result = new ThemeElementsDictionary();
            foreach (var kvp in elements) {
                var telem = kvp.Key;
                var telType = fThemeElementTypes[(int)telem];
                object telVal = kvp.Value;

                if (telType == ThemeElementType.Image) {
                    try {
                        string imgName = telVal.ToString();
                        if (!string.IsNullOrEmpty(imgName)) {
                            if (sysDefault || imgName.StartsWith("Resources.")) {
                                telVal = AppHost.GfxProvider.LoadResourceImage(imgName, ImageTarget.UI);
                            } else {
                                telVal = AppHost.GfxProvider.LoadImage(GetThemesPath() + imgName);
                            }
                        }
                    } catch (Exception ex) {
                        Logger.WriteError("PreProcessElements()", ex);
                        telVal = null;
                    }
                } else if (telType == ThemeElementType.Color) {
                    //Logger.WriteInfo(string.Format("{0} = {1}", telem, telVal));
                    telVal = PreProcessElement(telVal, telType);
                }

                result.Add(telem, telVal);
            }
            return result;
        }

        protected void RegisterTheme(string name, ThemeElementsDictionary elements, bool sysDefault = false)
        {
            fThemes.Add(name, new Theme(name, PreProcessElements(elements, sysDefault), sysDefault));
        }

        public virtual bool SetTheme(string name)
        {
            Theme theme;
            if (fThemes.TryGetValue(name, out theme)) {
                fCurrentTheme = theme;
                return true;
            }
            return false;
        }

        public abstract void ApplyTheme(IThemedView view);

        public abstract void ApplyTheme(IThemedView view, object component);

        protected void DefineFont(out string fontName, out float fontSize)
        {
            var opts = GlobalOptions.Instance;
            if (opts.OverrideThemesFont) {
                fontName = opts.DefFontName;
                fontSize = opts.DefFontSize;
            } else {
                fontName = GetThemeStr(fCurrentTheme, ThemeElement.Font);
                fontSize = GetThemeFloat(fCurrentTheme, ThemeElement.FontSize);
            }
        }

        private static IImage GetThemeImageInt(Theme theme, ThemeElement element)
        {
            object elemValue;
            if (theme != null && theme.Elements.TryGetValue(element, out elemValue) && elemValue is IImage) {
                return (IImage)elemValue;
            }
            return null;
        }

        public IImage GetThemeImage(ThemeElement element, bool require = false)
        {
            IImage result = GetThemeImageInt(fCurrentTheme, element);

            if (result == null /*&& require*/ && fThemes.TryGetValue(DefaultThemeName, out Theme defTheme)) {
                result = GetThemeImageInt(defTheme, element);
            }

            return result;
        }

        protected static string GetThemeStr(Theme theme, ThemeElement element)
        {
            object elemValue;
            if (theme != null && theme.Elements.TryGetValue(element, out elemValue) && elemValue is string) {
                return (string)elemValue;
            }
            return string.Empty;
        }

        protected static float GetThemeFloat(Theme theme, ThemeElement element)
        {
            object elemValue;
            if (theme != null && theme.Elements.TryGetValue(element, out elemValue) && elemValue is float) {
                return (float)elemValue;
            }
            return 0.0f;
        }

        protected static int GetThemeInt(Theme theme, ThemeElement element)
        {
            object elemValue;
            if (theme != null && theme.Elements.TryGetValue(element, out elemValue) && elemValue is int) {
                return (int)elemValue;
            }
            return 0;
        }

        public static int GetThemeInt(ThemeElement element)
        {
            return GetThemeInt(fCurrentTheme, element);
        }
    }
}
