/*
 *  GEDKeeper, the personal genealogical database editor.
 *  Copyright (C) 2009-2026 by Sergey V. Zhdanovskih.
 *
 *  Licensed under the GNU General Public License (GPL) v3.
 *  See LICENSE file in the project root for full license information.
 */

using System;
using GKCore.Design.Controls;
using GKUI.ExtControls;
using Microsoft.Maui.Controls;

namespace GKUI.Components
{
    /// <summary>
    ///
    /// </summary>
    public class GKTreeNode : TreeViewNode, ITVNode
    {
        public object Tag { get; set; }

        public string Text { get; set; }

        public GKTreeNode(string text, object tag) : base()
        {
            Text = text;
            Tag = tag;
        }
    }


    public class GKTreeView : TreeView
    {
        public event EventHandler MouseDoubleClick;


        public GKTreeView()
        {
            NodeDoubleClicked += (sender, e) => MouseDoubleClick?.Invoke(this, e);
        }

        public GKTreeNode CreateTreeViewNode(string text, object tag)
        {
            var label = new Label {
                VerticalOptions = LayoutOptions.Center
            };
            label.SetBinding(Label.TextProperty, "Text");

            var node = new GKTreeNode(text, tag);
            node.BindingContext = node;
            node.Content = label;

            return node;
        }
    }
}
