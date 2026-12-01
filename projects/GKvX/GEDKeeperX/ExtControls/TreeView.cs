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

namespace GKUI.ExtControls
{
    public class TreeView : ScrollView
    {
        private readonly StackLayout _StackLayout = new StackLayout {
            Orientation = StackOrientation.Vertical,
            Spacing = 0
        };

        private IList<TreeViewNode> _RootNodes = new ObservableCollection<TreeViewNode>();
        private TreeViewNode _SelectedItem;

        internal event EventHandler NodeDoubleClicked;

        public event EventHandler SelectedItemChanged;

        public TreeView()
        {
            Content = _StackLayout;
            SubscribeRootNodes();
        }

        #region Properties

        public TreeViewNode SelectedItem
        {
            get { return _SelectedItem; }
            set {
                if (_SelectedItem == value) return;
                if (_SelectedItem != null) {
                    _SelectedItem.IsSelected = false;
                }
                _SelectedItem = value;
                if (_SelectedItem != null) {
                    _SelectedItem.IsSelected = true;
                }
                SelectedItemChanged?.Invoke(this, EventArgs.Empty);
            }
        }

        public IList<TreeViewNode> RootNodes
        {
            get { return _RootNodes; }
            set {
                if (ReferenceEquals(_RootNodes, value)) return;
                UnsubscribeRootNodes();
                _RootNodes = value ?? new ObservableCollection<TreeViewNode>();
                SubscribeRootNodes();
                RebuildVisuals();
            }
        }

        #endregion

        #region Private Methods

        private void SubscribeRootNodes()
        {
            if (_RootNodes is INotifyCollectionChanged notifyCollectionChanged) {
                notifyCollectionChanged.CollectionChanged += RootNodes_CollectionChanged;
            }
        }

        private void UnsubscribeRootNodes()
        {
            if (_RootNodes is INotifyCollectionChanged notifyCollectionChanged) {
                notifyCollectionChanged.CollectionChanged -= RootNodes_CollectionChanged;
            }
        }

        private void RootNodes_CollectionChanged(object sender, NotifyCollectionChangedEventArgs e)
        {
            switch (e.Action) {
                case NotifyCollectionChangedAction.Add:
                    if (e.NewItems != null) {
                        foreach (TreeViewNode node in e.NewItems) {
                            node.ParentTreeViewItem = null;
                            node.AttachTo(_StackLayout, this);
                        }
                    }
                    break;

                case NotifyCollectionChangedAction.Reset:
                case NotifyCollectionChangedAction.Remove:
                    RebuildVisuals();
                    break;
            }
        }

        private void RebuildVisuals()
        {
            _SelectedItem = null;
            _StackLayout.Children.Clear();
            foreach (TreeViewNode node in _RootNodes) {
                node.ParentTreeViewItem = null;
                node.AttachTo(_StackLayout, this);
            }
        }

        #endregion

        #region Internal Methods

        internal void SelectNode(TreeViewNode node)
        {
            SelectedItem = node;
        }

        internal void HandleNodeDoubleTapped(TreeViewNode node)
        {
            NodeDoubleClicked?.Invoke(this, EventArgs.Empty);
        }

        #endregion
    }
}
