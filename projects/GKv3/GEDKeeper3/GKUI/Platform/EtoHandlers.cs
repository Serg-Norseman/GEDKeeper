#pragma warning disable CA1416

using Eto.Drawing;

#if OS_MSWIN
using Eto.Wpf;
using Eto.Wpf.Drawing;
using Eto.Wpf.Forms.Controls;
using Eto.Wpf.Forms.Menu;
using Eto.Wpf.Forms.ToolBar;
#endif

#if OS_LINUX || OS_FREEBSD
using System;
using Eto.GtkSharp;
using Eto.GtkSharp.Drawing;
using Eto.GtkSharp.Forms.Controls;
using Eto.GtkSharp.Forms.Menu;
using Eto.GtkSharp.Forms.ToolBar;
using Gtk;
#endif

#if OS_MACOS
using Eto.Mac.Drawing;
using Eto.Mac.Forms.Controls;
using Eto.Mac.Forms.Menu;
using Eto.Mac.Forms.ToolBar;
#endif

namespace GKUI.Platform
{
#if OS_MSWIN

    public class GKToolBarHandler : ToolBarHandler, GKToolBar.IHandler
    {
        public Color BackgroundColor
        {
            get { return Control.Background.ToEtoColor(); }
            set { Control.Background = value.ToWpfBrush(Control.Background); }
        }

        static readonly object FontKey = new object();

        public Font Font
        {
            get {
                return Widget.Properties.Create<Font>(FontKey, () => new Font(new FontHandler(Control)));
            }
            set {
                if (Widget.Properties.Get<Font>(FontKey) != value) {
                    Widget.Properties[FontKey] = value;
                    if (value != null) {
                        ((FontHandler)value.Handler).Apply(Control, null);
                    }
                }
            }
        }

        public Color TextColor
        {
            get { return Control.Foreground.ToEtoColor(); }
            set { Control.Foreground = value.ToWpfBrush(Control.Foreground); }
        }
    }


    public class GKContextMenuHandler : ContextMenuHandler, GKContextMenu.IHandler
    {
        public Color BackgroundColor
        {
            get { return Control.Background.ToEtoColor(); }
            set { Control.Background = value.ToWpfBrush(Control.Background); }
        }

        static readonly object FontKey = new object();

        public Font Font
        {
            get {
                return Widget.Properties.Create<Font>(FontKey, () => new Font(new FontHandler(Control)));
            }
            set {
                if (Widget.Properties.Get<Font>(FontKey) != value) {
                    Widget.Properties[FontKey] = value;
                    if (value != null) {
                        ((FontHandler)value.Handler).Apply(Control, null);
                    }
                }
            }
        }

        public Color TextColor
        {
            get { return Control.Foreground.ToEtoColor(); }
            set { Control.Foreground = value.ToWpfBrush(Control.Foreground); }
        }
    }


    public class GKMenuBarHandler : MenuBarHandler, GKMenuBar.IHandler
    {
        public Color BackgroundColor
        {
            get { return Control.Background.ToEtoColor(); }
            set { Control.Background = value.ToWpfBrush(Control.Background); }
        }

        static readonly object FontKey = new object();

        public Font Font
        {
            get {
                return Widget.Properties.Create<Font>(FontKey, () => new Font(new FontHandler(Control)));
            }
            set {
                if (Widget.Properties.Get<Font>(FontKey) != value) {
                    Widget.Properties[FontKey] = value;
                    if (value != null) {
                        ((FontHandler)value.Handler).Apply(Control, null);
                    }
                }
            }
        }

        public Color TextColor
        {
            get { return Control.Foreground.ToEtoColor(); }
            set { Control.Foreground = value.ToWpfBrush(Control.Foreground); }
        }
    }


    public class GKTabControlHandler : TabControlHandler, GKTabControl.IHandler
    {
        static readonly object FontKey = new object();

        public Font Font
        {
            get {
                return Widget.Properties.Create<Font>(FontKey, () => new Font(new FontHandler(Control)));
            }
            set {
                if (Widget.Properties.Get<Font>(FontKey) != value) {
                    Widget.Properties[FontKey] = value;
                    if (value != null) {
                        ((FontHandler)value.Handler).Apply(Control, null);
                    }
                }
            }
        }
    }


    public class GKButtonToolItemHandler : ButtonToolItemHandler
    {
    }

#endif

#if OS_LINUX || OS_FREEBSD

    public class GKToolBarHandler : ToolBarHandler, GKToolBar.IHandler
    {
        public Color BackgroundColor
        {
            get { return Control.GetBase(); }
            set { Control.SetBase(value); }
        }

        public Font Font
        {
            get { return null; }
            set { }
        }

        public Color TextColor
        {
            get { return Control.GetForeground(); }
            set { Control.SetForeground(value); }
        }
    }


    public class GKContextMenuHandler : ContextMenuHandler, GKContextMenu.IHandler
    {
        public Color BackgroundColor
        {
            get { return Control.GetBase(); }
            set { Control.SetBase(value); }
        }

        public Font Font
        {
            get { return null; }
            set { }
        }

        public Color TextColor
        {
            get { return Control.GetForeground(); }
            set { Control.SetForeground(value); }
        }
    }


    public class GKMenuBarHandler : MenuBarHandler, GKMenuBar.IHandler
    {
        public Color BackgroundColor
        {
            get { return Control.GetBase(); }
            set { Control.SetBase(value); }
        }

        public Font Font
        {
            get { return null; }
            set { }
        }

        public Color TextColor
        {
            get { return Control.GetForeground(); }
            set { Control.SetForeground(value); }
        }
    }


    public class GKTabControlHandler : TabControlHandler, GKTabControl.IHandler
    {
        /*public Font Font
        {
            get { return null; }
            set { }
        }*/
    }


    // The stock Gtk ToolItemHandler on Image assignment updates only the internal GtkImage cache,
    // but not the icon of the already created tool button. This base handler replaces the icon widget,
    // so themed glyphs are applied both before creation (from xeto) and after it (on theme change).
    public abstract class GKToolButtonHandler<TWidget> : ToolItemHandler<Gtk.ToolButton, TWidget> where TWidget : Eto.Forms.ToolItem
    {
        Eto.Drawing.Image image;

        protected virtual void SetImage()
        {
            if (Control is Gtk.ToolButton button) {
                GtkImage?.Show();
                button.IconWidget = GtkImage;
            }
        }

        public new Eto.Drawing.Image Image
        {
            get { return image; }
            set {
                if (image != value) {
                    image = value;
                    GtkImage = image?.ToGtk(Gtk.IconSize.Button);
                    SetImage();
                }
            }
        }
    }


    public class GKButtonToolItemHandler : GKToolButtonHandler<Eto.Forms.ButtonToolItem>, GKButtonToolItem.IHandler
    {
        protected class GKButtonToolItemHandlerConnector : WeakConnector
        {
            public new GKButtonToolItemHandler Handler => (GKButtonToolItemHandler)base.Handler;

            public void HandleClicked(object sender, EventArgs e)
            {
                Handler?.Widget.OnClick(e);
            }
        }

        protected new GKButtonToolItemHandlerConnector Connector => (GKButtonToolItemHandlerConnector)base.Connector;

        public override void CreateControl(ToolBarHandler handler, int index)
        {
            Toolbar toolbar = handler.Control;
            base.Control = new ToolButton(base.GtkImage, base.Text);
            base.Control.IsImportant = true;
            base.Control.Sensitive = base.Enabled;
            base.Control.TooltipText = ToolTip;
            base.Control.ShowAll();
            base.Control.NoShowAll = true;
            base.Control.Visible = base.Visible;
            toolbar.Insert(base.Control, index);
            base.Control.Clicked += Connector.HandleClicked;
        }

        protected override WeakConnector CreateConnector()
        {
            return new GKButtonToolItemHandlerConnector();
        }
    }

#endif

#if OS_MACOS

    public class GKFontHandler : FontHandler, Font.IHandler
    {
        /// <remarks>
        /// When Font is disposed it disposes underlying handler, which in turn disposes system NSFont.
        /// This renders all fonts using the same font family to become unusable.
        /// </remarks>
        protected override bool DisposeControl
        {
            get { return false; }
        }
    }

    public class GKToolBarHandler : ToolBarHandler, GKToolBar.IHandler
    {
        public Color BackgroundColor
        {
            get { return Colors.Transparent; }
            set { }
        }

        public Font Font
        {
            get { return null; }
            set { }
        }

        public Color TextColor
        {
            get { return Colors.Transparent; }
            set { }
        }
    }


    public class GKContextMenuHandler : ContextMenuHandler, GKContextMenu.IHandler
    {
        public Color BackgroundColor
        {
            get { return Colors.Transparent; }
            set {  }
        }

        public Font Font
        {
            get { return null; }
            set { }
        }

        public Color TextColor
        {
            get { return Colors.Transparent; }
            set { }
        }
    }


    public class GKMenuBarHandler : MenuBarHandler, GKMenuBar.IHandler
    {
        public Color BackgroundColor
        {
            get { return Colors.Transparent; }
            set { }
        }

        public Font Font
        {
            get { return null; }
            set { }
        }

        public Color TextColor
        {
            get { return Colors.Transparent; }
            set { }
        }
    }


    public class GKTabControlHandler : TabControlHandler, GKTabControl.IHandler
    {
        public Font Font
        {
            get { return null; }
            set { }
        }
    }


    public class GKButtonToolItemHandler : ButtonToolItemHandler
    {
    }

#endif
}
