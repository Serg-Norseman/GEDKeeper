/*
 * Simplified rework for MAUI of the abandoned Adapt.Presentation TreeView
 * (the original Xamarin Forms port, previously a NuGet dependency).
 * Only the API surface used by GKvX is kept.
 */

using System;
using System.Collections.Generic;
using System.Collections.ObjectModel;
using System.Collections.Specialized;
using Microsoft.Maui.Controls;
using Microsoft.Maui.Graphics;

namespace GKUI.ExtControls
{
    /// <summary>
    /// A node is a header row (indent spacer + expander glyph + content)
    /// and a collapsible host of child nodes.
    /// </summary>
    public class TreeViewNode : StackLayout
    {
        private const int SpacerWidth = 30;
        private const int ExpanderWidth = 24;

        private TreeViewNode _ParentTreeViewItem;

        private readonly BoxView _SpacerBoxView = new BoxView();

        private readonly Label _ExpanderLabel = new Label {
            WidthRequest = ExpanderWidth,
            VerticalOptions = LayoutOptions.Center,
            HorizontalOptions = LayoutOptions.Start
        };

        private readonly ContentView _ContentView = new ContentView {
            HorizontalOptions = LayoutOptions.FillAndExpand,
            VerticalOptions = LayoutOptions.Center
        };

        private readonly StackLayout _HeaderLayout = new StackLayout {
            Orientation = StackOrientation.Horizontal,
            Spacing = 0,
            HorizontalOptions = LayoutOptions.FillAndExpand,
            VerticalOptions = LayoutOptions.Start
        };

        private readonly StackLayout _ChildrenHost = new StackLayout {
            Orientation = StackOrientation.Vertical,
            Spacing = 0,
            IsVisible = false
        };

        private readonly ObservableCollection<TreeViewNode> _Children = new ObservableCollection<TreeViewNode>();

        public TreeViewNode()
        {
            Orientation = StackOrientation.Vertical;
            Spacing = 0;
            VerticalOptions = LayoutOptions.Start;
            HorizontalOptions = LayoutOptions.FillAndExpand;

            _HeaderLayout.Children.Add(_SpacerBoxView);
            _HeaderLayout.Children.Add(_ExpanderLabel);
            _HeaderLayout.Children.Add(_ContentView);

            base.Children.Add(_HeaderLayout);
            base.Children.Add(_ChildrenHost);

            var tapGestureRecognizer = new TapGestureRecognizer();
            tapGestureRecognizer.Tapped += TapGestureRecognizer_Tapped;
            _ContentView.GestureRecognizers.Add(tapGestureRecognizer);

            var doubleClickGestureRecognizer = new TapGestureRecognizer { NumberOfTapsRequired = 2 };
            doubleClickGestureRecognizer.Tapped += DoubleClickGestureRecognizer_Tapped;
            _ContentView.GestureRecognizers.Add(doubleClickGestureRecognizer);

            var expandButtonGestureRecognizer = new TapGestureRecognizer();
            expandButtonGestureRecognizer.Tapped += ExpandButton_Tapped;
            _ExpanderLabel.GestureRecognizers.Add(expandButtonGestureRecognizer);

            _Children.CollectionChanged += Children_CollectionChanged;

            UpdateExpander();
        }

        #region Events

        public event EventHandler Expanded;

        public event EventHandler DoubleClicked;

        #endregion

        #region Properties

        public IList<TreeViewNode> Children
        {
            get { return _Children; }
        }

        public View Content
        {
            get { return _ContentView.Content; }
            set { _ContentView.Content = value; }
        }

        public bool IsExpanded
        {
            get { return _ChildrenHost.IsVisible; }
            set {
                if (_ChildrenHost.IsVisible == value) return;
                _ChildrenHost.IsVisible = value;
                UpdateExpander();
                if (value) {
                    Expanded?.Invoke(this, EventArgs.Empty);
                }
            }
        }

        public bool IsSelected
        {
            get { return _HeaderLayout.BackgroundColor != default(Color); }
            set { _HeaderLayout.BackgroundColor = value ? Color.FromRgba(0, 0, 255, 128) : default(Color); }
        }

        public TreeViewNode ParentTreeViewItem
        {
            get { return _ParentTreeViewItem; }
            set {
                if (_ParentTreeViewItem == value) return;
                _ParentTreeViewItem = value;
                UpdateIndent();
            }
        }

        internal TreeView OwnerTreeView { get; set; }

        private int Depth
        {
            get { return _ParentTreeViewItem != null ? _ParentTreeViewItem.Depth + 1 : 0; }
        }

        #endregion

        #region Private Methods

        internal void AttachTo(StackLayout container, TreeView owner)
        {
            OwnerTreeView = owner;
            if (!ReferenceEquals(Parent, container)) {
                container.Children.Add(this);
            }
            UpdateIndent();
        }

        private void UpdateIndent()
        {
            _SpacerBoxView.WidthRequest = Depth * SpacerWidth;
        }

        private void UpdateExpander()
        {
            _ExpanderLabel.Text = (_Children.Count == 0) ? string.Empty : (IsExpanded ? "\u25BC" : "\u25B6");
        }

        #endregion

        #region Event Handlers

        private void Children_CollectionChanged(object sender, NotifyCollectionChangedEventArgs e)
        {
            switch (e.Action) {
                case NotifyCollectionChangedAction.Add:
                    if (e.NewItems != null) {
                        foreach (TreeViewNode node in e.NewItems) {
                            node.ParentTreeViewItem = this;
                            node.AttachTo(_ChildrenHost, OwnerTreeView);
                        }
                    }
                    UpdateExpander();
                    break;

                case NotifyCollectionChangedAction.Reset:
                    _ChildrenHost.Children.Clear();
                    UpdateExpander();
                    break;

                case NotifyCollectionChangedAction.Remove:
                    if (e.OldItems != null) {
                        foreach (TreeViewNode node in e.OldItems) {
                            _ChildrenHost.Children.Remove(node);
                        }
                    }
                    UpdateExpander();
                    break;
            }
        }

        private void TapGestureRecognizer_Tapped(object sender, EventArgs e)
        {
            OwnerTreeView?.SelectNode(this);
        }

        private void DoubleClickGestureRecognizer_Tapped(object sender, EventArgs e)
        {
            DoubleClicked?.Invoke(this, EventArgs.Empty);
            OwnerTreeView?.HandleNodeDoubleTapped(this);
        }

        private void ExpandButton_Tapped(object sender, EventArgs e)
        {
            IsExpanded = !IsExpanded;
        }

        #endregion
    }
}
