/*
 *  GEDKeeper, the personal genealogical database editor.
 *  Copyright (C) 2009-2026 by Sergey V. Zhdanovskih.
 *
 *  Licensed under the GNU General Public License (GPL) v3.
 *  See LICENSE file in the project root for full license information.
 */

//#define DEBUG_IMAGE

using System;
using System.Collections.Generic;
using BSLib;
using GDModel;
using GKCore;
using GKCore.Charts;
using GKCore.Design;
using GKCore.Options;
using GKUI.Platform;
using Microsoft.Maui.Graphics;

namespace GKUI.Components
{
    /// <summary>
    /// 
    /// </summary>
    public class TreeChartBox : CustomChart, ITreeChart
    {
        #region Private fields

        // the chain of fragment models of the composite canvas: every fragment
        // of the composition is one more model here, the first item is the
        // current (main) model
        private readonly List<TreeChartModel> fModels;

        /// <summary>
        ///   The current fragment model: the first item of the model chain.
        ///   With a single item in the chain it is the plain single model.
        /// </summary>
        private TreeChartModel fModel
        {
            get { return fModels[0]; }
        }

        private readonly TCMiniMapControl fMiniMapControl;
        private readonly TreeControlsList<ITreeControl> fTreeControls;
        private readonly TweenLibrary fTween;
        private TreeFragmentSet fMosaicSet;

        // the deferred zoom sync of the composition: one re-layout burst
        // after the scale gesture stops (the packing never re-runs on the
        // zoom)
        private ITimer fZoomSyncTimer;

        private ITreeControl fActiveControl;
        private ChartControlMode fMode = ChartControlMode.Default;
        private int fMouseX;
        private int fMouseY;
        private TreeChartOptions fOptions;
        private bool fPendingRecalc;
        private TreeChartPerson fSelected;
        private GDMIndividualRecord fSaveSelection;
        private ITimer fTimer;
        private bool fTraceKinships;
        private bool fTraceSelected;

        #endregion

        #region Public properties

        public event PersonModifyEventHandler PersonModify;

        public event RootChangedEventHandler RootChanged;

        public event EventHandler PersonProperties;

        public event EventHandler ZoomChanged;

        public event InfoRequestEventHandler InfoRequest;


        public IBaseWindow Base
        {
            get { return fModel.Base; }
            set { fModel.Base = value; }
        }

        public bool CertaintyIndex
        {
            get {
                return fModel.CertaintyIndex;
            }
            set {
                fModel.CertaintyIndex = value;
                Invalidate();
            }
        }

        public int DepthLimitAncestors
        {
            get { return fModel.DepthLimitAncestors; }
            set { fModel.DepthLimitAncestors = value; }
        }

        public int DepthLimitDescendants
        {
            get { return fModel.DepthLimitDescendants; }
            set { fModel.DepthLimitDescendants = value; }
        }

        public int IndividualsCount
        {
            get { return fModel.PreparedIndividuals.Count; }
        }

        public new int Height // FIXME: resolve
        {
            get { return (int)base.Height; }
            set {  }
        }

        public new int Width // FIXME: resolve
        {
            get { return (int)base.Width; }
            set { }
        }

        public TreeChartKind Kind
        {
            get { return fModel.Kind; }
            set { fModel.Kind = value; }
        }

        public TreeChartModel Model
        {
            get { return fModel; }
        }

        /// <summary>
        ///   The composition set of the atlas (mosaic) mode: the central
        ///   fragment and the satellites; without satellites in the plain
        ///   mode.
        /// </summary>
        public TreeFragmentSet FragmentSet
        {
            get { return fMosaicSet; }
        }

        public TreeChartOptions Options
        {
            get {
                return fOptions;
            }
            set {
                fOptions = value;
                fModel.Options = value;
                if (value.SaveScale) {
                    fModel.Scale = value.DefaultScale;
                }
            }
        }

        public override float Scale
        {
            get { return fModel.Scale; }
        }

        public TreeChartPerson Selected
        {
            get { return fSelected; }
            set { SetSelected(value); }
        }

        public bool TraceSelected
        {
            get { return fTraceSelected; }
            set { fTraceSelected = value; }
        }

        public bool TraceKinships
        {
            get { return fTraceKinships; }
            set { fTraceKinships = value; }
        }

        public bool XRefVisible
        {
            get {
                return fModel.XRefVisible;
            }
            set {
                fModel.XRefVisible = value;
                Invalidate();
            }
        }

        #endregion

        #region Instance control

        public TreeChartBox()
        {
            BackgroundColor = Colors.White;

            fModels = new List<TreeChartModel>();
            fModels.Add(new TreeChartModel(this));
            fRenderer = null;
            fSelected = null;
            fTraceSelected = true;

            fTreeControls = new TreeControlsList<ITreeControl>();
            //fTreeControls.Add(new TCScaleControl(this));
            //fTreeControls.Add(new TCGenerationsControl(this, TreeChartKind.ckDescendants));
            fMiniMapControl = new TCMiniMapControl(this);
            fTreeControls.Add(fMiniMapControl);
            //fPersonControl = new PersonControl(this);

            fTween = new TweenLibrary();
        }

        public TreeChartBox(ChartRenderer renderer) : this()
        {
            SetRenderer(renderer);
        }

        /*protected override void Dispose(bool disposing)
        {
            if (disposing) {
                fTween.Dispose();

                if (fMosaicSet != null) fMosaicSet.Dispose();

                for (int i = 0; i < fModels.Count; i++) {
                    fModels[i].Dispose();
                }

                if (fTimer != null) fTimer.Dispose();
                if (fTreeControls != null) fTreeControls.Dispose();
            }
            base.Dispose(disposing);
        }*/

        public void Invalidate()
        {
            base.InvalidateContent();
        }

        public override void SetRenderer(ChartRenderer renderer)
        {
            base.SetRenderer(renderer);
            fModel.SetRenderer(renderer);
        }

        public override void SetScale(float value)
        {
            fModel.Scale = value;

            if (fOptions != null && fOptions.SaveScale) {
                fOptions.DefaultScale = fModel.Scale;
            }

            RecalcChart();

            // the satellites follow the common scale with the deferred sync:
            // the constellation shape is preserved, the heavy re-layout runs
            // once after the zoom gesture stops (see SyncZoom)
            UpdateZoomSyncTimer();

            if (fTraceSelected && fSelected != null) {
                CenterPerson(fSelected, false);
            }

            fTreeControls.UpdateState();

            DoZoomChanged();
        }

        public void GenChart(bool rootCenter)
        {
            GenChart(fModel.Root.Rec, fModel.Kind, rootCenter);
        }

        public void GenChart(GDMIndividualRecord iRec, TreeChartKind kind, bool rootCenter)
        {
            if (iRec == null) return;

            try {
                GenChartInt(iRec, kind, rootCenter);

                NavAdd(new TreeChartNavItem(iRec, kind));
            } catch (Exception ex) {
                Logger.WriteError("TreeChartBox.GenChart()", ex);
            }
        }

        private void GenChartInt(GDMIndividualRecord iRec, TreeChartKind kind, bool rootCenter)
        {
            if (iRec == null) return;

            try {
                fSelected = null;

                fModel.GenChart(iRec, kind);

                RecalcChart();

                UpdateMosaic();

                fTreeControls.UpdateState();

                if (rootCenter) CenterPerson(fModel.Root, false);

                DoRootChanged(fModel.Root);
            } catch (Exception ex) {
                Logger.WriteError("TreeChartBox.GenChartInt()", ex);
            }
        }

        public void RefreshTree()
        {
            try {
                if (fModel.Root == null) return;

                GDMIndividualRecord rootRec = fModel.Root.Rec;

                SaveSelection();
                GenChart(rootRec, fModel.Kind, false);
                RestoreSelection();
            } catch (Exception ex) {
                Logger.WriteError("TreeChartBox.RefreshTree()", ex);
            }
        }

        public void SaveSelection()
        {
            fSaveSelection = (fSelected == null) ? null : fSelected.Rec;
        }

        public void RestoreSelection()
        {
            SelectByRec(fSaveSelection);
        }

        public void RebuildKinships(bool noRedraw = false)
        {
            if (!fOptions.Kinship || fSelected == null) return;

            try {
                fModel.KinRoot = fSelected;
                RecalcChart(noRedraw);
            } catch (Exception ex) {
                Logger.WriteError("TreeChartBox.RebuildKinships()", ex);
            }
        }

        #endregion

        #region Drawing routines

        public ExtPoint GetOffsets()
        {
            return fModel.GetOffsets();
        }

        public void ResetBackground()
        {
            //fBackgroundImage = null;
        }

        private void DrawBackground(RenderTarget target, BackgroundMode background, int width, int height)
        {
            /*switch (background) {
                case BackgroundMode.bmNone:
                    break;

                case BackgroundMode.bmImage:
                case BackgroundMode.bmFill:
                case BackgroundMode.bmAny:
                    int width, height;
                    if (target == RenderTarget.Screen) {
                        var rect = CanvasRectangle;
                        width = rect.Width;
                        height = rect.Height;
                    } else {
                        // when rendering goes to a file, the fill should be on the entire area
                        width = fModel.ImageWidth;
                        height = fModel.ImageHeight;
                    }
                    if (BackgroundImage != null) {
                        // when printing, sheet filling is not needed
                        if (target != RenderTarget.Printer) {
                            using (Brush textureBrush = new TextureBrush(BackgroundImage)) {
                                fRenderer.FillRectangle(new BrushHandler(textureBrush), 0, 0, width, height);
                            }
                        }
                    } else {
                        fRenderer.DrawRectangle(null, UIHelper.ConvertColor(BackgroundColor), 0, 0, width, height);
                    }
                    break;
            }*/
        }

        private void InternalDraw(RenderTarget target, ChartDrawMode drawMode, BackgroundMode background)
        {
            fModel.PrepareDraw(drawMode);

            int width, height;
            if (target == RenderTarget.Screen) {
                var rect = CanvasRectangle;
                width = rect.Width;
                height = rect.Height;
            } else {
                // when rendering goes to a file, the fill should be on the
                // entire area (the whole composition of the mosaic mode)
                ExtSize imageSize = GetImageSize();
                width = imageSize.Width;
                height = imageSize.Height;
            }

            DrawBackground(target, background, width, height);
            fModel.Draw(drawMode);
        }

        #endregion

        #region Sizes and adjustment routines

        public ExtRect GetClientRect()
        {
            return UIHelper.Rt2Rt(base.ClientRectangle);
        }

        public ExtPoint GetDrawOrigin()
        {
            var viewport = base.Viewport;
            return new ExtPoint(viewport.Left, viewport.Top);
        }

        /// <summary>
        /// <summary>
        ///   The mosaic mode of this chart window: a deliberate per-window
        ///   toggle (the item of the modes menu), not a shared option — the
        ///   new tree windows always start in the plain mode.
        /// </summary>
        public bool Mosaic { get; set; }

        /// Rebuilds or drops the mosaic composition after the central model
        /// changed (a non-persistent session mode, the item of the modes menu).
        /// </summary>
        public void UpdateMosaic()
        {
            var xfgRenderer = fRenderer as XFGfxRenderer;
            bool enable = (Mosaic && fRenderer != null && fModel.Root != null
                && xfgRenderer != null && xfgRenderer.HasTarget);

            // the composition is rebuilt at the fresh placements: the pending
            // zoom sync of the old constellation is stale
            StopZoomSyncTimer();

            if (!enable) {
                if (fMosaicSet != null) {
                    fMosaicSet.Dispose();
                    fMosaicSet = null;
                }
            } else {
                if (fMosaicSet == null) fMosaicSet = new TreeFragmentSet();

                try {
                    fMosaicSet.Rebuild(fModel, fRenderer);
                } catch (Exception ex) {
                    Logger.WriteError("TreeChartBox.UpdateMosaic()", ex);
                }
            }

            SetImageSize(GetImageSize(), true);
        }

        /// <summary>
        ///   The deferred zoom sync of the mosaic: while the scale gesture
        ///   runs, the satellites keep their last synced geometry (the chart
        ///   stays responsive); after the gesture stops, the satellite
        ///   models re-layout at the new scale in one burst, the placement
        ///   anchors scale proportionally (the packing never re-runs on the
        ///   zoom) and the bridges are re-routed.
        /// </summary>
        private void UpdateZoomSyncTimer()
        {
            if (fMosaicSet == null || !fMosaicSet.HasFragments) {
                StopZoomSyncTimer();
                return;
            }

            if (fZoomSyncTimer == null) {
                fZoomSyncTimer = AppHost.Instance.CreateTimer(400, ZoomSyncTimerTick);
            }

            // restart the one-shot window of the gesture
            fZoomSyncTimer.Enabled = false;
            fZoomSyncTimer.Enabled = true;
        }

        private void ZoomSyncTimerTick(object sender, EventArgs e)
        {
            fZoomSyncTimer.Enabled = false;

            var xfgRenderer = fRenderer as XFGfxRenderer;
            if (xfgRenderer == null || !xfgRenderer.HasTarget) {
                // the measurement requires the live canvas: the next scale
                // change re-arms the sync
                return;
            }

            try {
                fMosaicSet.SyncZoom(fModel);
                SetImageSize(GetImageSize(), true);
                Invalidate();
            } catch (Exception ex) {
                Logger.WriteError("TreeChartBox.ZoomSyncTimerTick()", ex);
            }
        }

        private void StopZoomSyncTimer()
        {
            if (fZoomSyncTimer != null) {
                fZoomSyncTimer.Dispose();
                fZoomSyncTimer = null;
            }
        }

        public void RecalcChart(bool noRedraw = false)
        {
            var xfgRenderer = fRenderer as XFGfxRenderer;
            if (xfgRenderer == null || !xfgRenderer.HasTarget) {
                // the measurement requires the live canvas (the first open
                // before the first draw pass): defer until OnDraw
                fPendingRecalc = true;
                return;
            }

            fModel.RecalcChart();

            var imageSize = GetImageSize();
            SetImageSize(imageSize, noRedraw);
        }

        public void ToggleCollapse(TreeChartPerson person)
        {
            try {
                if (person != null) {
                    fModel.ToggleCollapse(person);

                    SaveSelection();
                    RecalcChart(false);
                    RestoreSelection();
                }
            } catch (Exception ex) {
                Logger.WriteError("TreeChartBox.ToggleCollapse()", ex);
            }
        }

        public void ToggleCollapse()
        {
            ToggleCollapse(fSelected);
        }

        #endregion

        #region Event processing

        private void DoPersonModify(PersonModifyEventArgs eArgs)
        {
            PersonModify?.Invoke(this, eArgs);
        }

        private void DoRootChanged(TreeChartPerson person)
        {
            RootChanged?.Invoke(this, person);
        }

        private void DoInfoRequest(TreeChartPerson person)
        {
            InfoRequest?.Invoke(this, person);
        }

        private void DoPersonProperties(EventArgs eArgs)
        {
            PersonProperties?.Invoke(this, eArgs);
        }

        private void DoZoomChanged()
        {
            ZoomChanged?.Invoke(this, new EventArgs());
        }

        protected override void OnSizeAllocated(double width, double height)
        {
            base.OnSizeAllocated(width, height);

            SaveSelection();

            var imageSize = GetImageSize();
            SetImageSize(imageSize);
            if (fTreeControls != null) fTreeControls.UpdateView();

            RestoreSelection();
        }

        /*protected override void OnScroll(ScrollEventArgs e)
        {
            base.OnScroll(e);

            //SaveSelection();
            //var imageSize = GetImageSize();
            //SetImageSize(imageSize);
            fTreeControls.UpdateView();
            //RestoreSelection();
        }*/

        protected override void OnDraw(ICanvas canvas, RectF dirtyRect)
        {
            fRenderer.SetTarget(canvas);

            if (fPendingRecalc) {
                // the canvas became available: run the deferred recalc (it may
                // resize the inner canvas, the next draw pass paints the final
                // view)
                fPendingRecalc = false;
                RecalcChart();
            }

            InternalDraw(RenderTarget.Screen, ChartDrawMode.dmInteractive, BackgroundMode.bmAny);

            // mosaic composition: satellites above the central tree,
            // the bridge lines above both
            if (fMosaicSet != null && fMosaicSet.HasFragments) {
                fMosaicSet.Draw(fRenderer, ChartDrawMode.dmInteractive, fModel.GetOffsets(), Viewport, VirtualCanvas);
                fMosaicSet.DrawBridges(fRenderer, fModel.GetOffsets(), Viewport, VirtualCanvas);
            }

            // interactive controls
            fTreeControls.Draw(fRenderer);

            base.OnDraw(canvas, dirtyRect);
        }

        protected override void OnMouseDoubleClick(EventArgs e)
        {
            TreeChartPerson p = fSelected;
            DoPersonModify(new PersonModifyEventArgs(p));

            //e.Handled = true;
            base.OnMouseDoubleClick(e);
        }

        internal override void OnZoom(ZoomEventArgs e)
        {
            // the pinch ratio is cumulative since the gesture start; the
            // composition with the current scale keeps the zoom between
            // the pinch gestures
            SetScale(fModel.Scale * e.Scale);
        }

        private MouseAction GetMouseAction(MouseEventArgs e, MouseEvent mouseEvent, out TreeChartPerson person)
        {
            var result = MouseAction.None;
            person = null;

            Point irPt = GetImageRelativeLocation(e.Location, e.Buttons != GKMouseButton.Unknown);
            int aX = (int)irPt.X;
            int aY = (int)irPt.Y;

            int num = fModel.Persons.Count;
            for (int i = 0; i < num; i++) {
                TreeChartPerson p = fModel.Persons[i];
                if (!p.IsVisible) continue;
                ExtRect persRt = p.Rect;

                if (persRt.Contains(aX, aY)) {
                    person = p;

                    if (e.Buttons == GKMouseButton.Left && mouseEvent == MouseEvent.meDown) {
                        result = MouseAction.Select;
                        break;
                    } else if (e.Buttons == GKMouseButton.Right && mouseEvent == MouseEvent.meUp) {
                        result = MouseAction.Properties;
                        break;
                    } else if (mouseEvent == MouseEvent.meMove) {
                        result = MouseAction.Highlight;
                        break;
                    }
                }

                ExtRect expRt = fModel.GetExpanderRect(persRt);
                if (e.Buttons == GKMouseButton.Left && mouseEvent == MouseEvent.meUp && expRt.Contains(aX, aY)) {
                    person = p;
                    result = MouseAction.Expand;
                    break;
                }

                expRt = fModel.GetCollapseRect(p);
                if (e.Buttons == GKMouseButton.Left && mouseEvent == MouseEvent.meUp && expRt.Contains(aX, aY)) {
                    person = p;
                    result = MouseAction.CollapseBranch;
                    break;
                }

                ExtRect infoRt = fModel.GetInfoRect(persRt);
                if (e.Buttons == GKMouseButton.Left && mouseEvent == MouseEvent.meUp && infoRt.Contains(aX, aY)) {
                    person = p;
                    result = MouseAction.Info;
                    break;
                }
            }

            if (result == MouseAction.None && person == null) {
                if (e.Buttons == GKMouseButton.Right && mouseEvent == MouseEvent.meDown) {
                    result = MouseAction.Drag;
                }
            }

            return result;
        }

        protected override void OnMouseDown(MouseEventArgs e)
        {
            Point evtPt = e.Location;
            fMouseX = (int)evtPt.X;
            fMouseY = (int)evtPt.Y;

            // mini-map handles its clicks before the default chart actions
            // (touch coordinates are content-relative, the same space as controls)
            if (fMiniMapControl.Visible && fMiniMapControl.Contains((int)evtPt.X, (int)evtPt.Y)) {
                fMiniMapControl.MouseDown((int)evtPt.X, (int)evtPt.Y);
                InvalidateContent();

                e.Handled = true;
                base.OnMouseDown(e);
                return;
            }

            switch (fMode) {
                case ChartControlMode.Default:
                    TreeChartPerson mPers;
                    MouseAction mAct = GetMouseAction(e, MouseEvent.meDown, out mPers);

                    switch (mAct) {
                        case MouseAction.Select:
                            SelectBy(mPers, true);
                            break;

                        case MouseAction.Drag:
                            fMode = ChartControlMode.DragImage;
                            break;
                    }
                    break;

                case ChartControlMode.DragImage:
                    break;

                case ChartControlMode.ControlsVisible:
                    // unused
                    break;
            }

            e.Handled = true;
            base.OnMouseDown(e);
        }

        protected override void OnMouseMove(MouseEventArgs e)
        {
            Point evtPt = e.Location;

            // while dragging the mini-map, the default chart actions are suspended
            if (fMiniMapControl.MouseCaptured) {
                fMiniMapControl.MouseMove((int)evtPt.X, (int)evtPt.Y);
                InvalidateContent();

                e.Handled = true;
                base.OnMouseMove(e);
                return;
            }

            switch (fMode) {
                case ChartControlMode.Default:
                    TreeChartPerson mPers;
                    MouseAction mAct = GetMouseAction(e, MouseEvent.meMove, out mPers);

                    if (mAct == MouseAction.Highlight) {
                        SetHighlight(mPers);
                    } else {
                        SetHighlight(null);
                    }
                    break;

                case ChartControlMode.DragImage:
                    // unused
                    break;

                case ChartControlMode.ControlsVisible:
                    // unused
                    break;
            }

            InvalidateContent();

            e.Handled = true;
            base.OnMouseMove(e);
        }

        protected override void OnMouseUp(MouseEventArgs e)
        {
            Point evtPt = e.Location;
            var ctlPoint = GetControlRelativeLocation(e.Location, e.Buttons != GKMouseButton.Unknown);

            // release the captured mini-map before the default chart actions
            if (fMiniMapControl.MouseCaptured) {
                fMiniMapControl.MouseUp((int)evtPt.X, (int)evtPt.Y);
                InvalidateContent();

                e.Handled = true;
                base.OnMouseUp(e);
                return;
            }

            switch (fMode) {
                case ChartControlMode.Default:
                    TreeChartPerson mPers;
                    MouseAction mAct = GetMouseAction(e, MouseEvent.meUp, out mPers);

                    switch (mAct) {
                        case MouseAction.None:
                            break;

                        case MouseAction.Properties:
                            SelectBy(mPers, false);
                            if (fSelected == mPers && fSelected.Rec != null) {
                                DoPersonProperties(new MouseEventArgs(e.Buttons/*, Keys.None*/, ctlPoint));
                            }
                            break;

                        case MouseAction.Expand:
                            GenChart(mPers.Rec, TreeChartKind.ckBoth, true);
                            DoRootChanged(mPers);
                            break;

                        case MouseAction.CollapseBranch:
                            ToggleCollapse(mPers);
                            break;

                        case MouseAction.Info:
                            DoInfoRequest(mPers);
                            break;
                    }
                    break;

                case ChartControlMode.DragImage:
                    fMode = ChartControlMode.Default;
                    break;

                case ChartControlMode.ControlsVisible:
                    // unused
                    break;
            }

            e.Handled = true;
            base.OnMouseUp(e);
        }

        #endregion

        #region Navigation

        protected override void SetNavObject(object obj)
        {
            var navItem = obj as TreeChartNavItem;
            if (navItem == null) return;

            GenChartInt(navItem.IndiRec, navItem.ChartKind, true);
        }

        private void SetSelected(TreeChartPerson value)
        {
            if (fSelected != null) fSelected.Selected = false;
            fSelected = value;
            if (fSelected != null) fSelected.Selected = true;

            Invalidate();
        }

        private void SetHighlight(TreeChartPerson person)
        {
            if (fModel.HighlightedPerson == person) return;

            fModel.HighlightedPerson = person;

            /*if (person == null) {
                //fPersonControl.Visible = false;
            } else {
                //fPersonControl.SetPerson(person);
            }*/

            Invalidate();
        }

        public void SelectBy(TreeChartPerson person, bool needCenter)
        {
            if (person == null) return;

            SetSelected(person);

            //if (fTraceKinships && fOptions.Kinship) RebuildKinships(true);

            if (needCenter && fTraceSelected) CenterPerson(person);
        }

        public void SelectByRec(GDMIndividualRecord iRec)
        {
            if (iRec == null) return;

            int num = fModel.Persons.Count;
            for (int i = 0; i < num; i++) {
                TreeChartPerson p = fModel.Persons[i];
                if (p.Rec == iRec) {
                    SetSelected(p);

                    if (fTraceSelected) CenterPerson(p);

                    return;
                }
            }

            SetSelected(null);
        }

        public void CenterPerson(TreeChartPerson person, bool animation = true)
        {
            if (person == null || fTween.Busy) return;

            var viewport = this.Viewport;
            int widthMax = fModel.ImageWidth - viewport.Width;
            int heightMax = fModel.ImageHeight - viewport.Height;

            int srcX = viewport.Left;
            int srcY = viewport.Top;
            int dstX = Algorithms.CheckBounds(((person.PtX) - (viewport.Width / 2)), 0, widthMax);
            int dstY = Algorithms.CheckBounds(((person.PtY + (person.Height / 2)) - (viewport.Height / 2)), 0, heightMax);

            if ((srcX != dstX) || (srcY != dstY)) {
                int timeInterval = animation ? 20 : 1;
                fTween.StartTween(UpdateScrollPosition, srcX, srcY, dstX, dstY, TweenAnimation.EaseInOutQuad, timeInterval);
            }
        }

        /// <summary>
        /// Centers the viewport on the given point of the diagram (model coordinates);
        /// unlike CenterPerson, without animation and for arbitrary points.
        /// </summary>
        public void SetViewportCenter(int x, int y)
        {
            var viewport = this.Viewport;

            // the real canvas: the composition of the mosaic mode, or the
            // central model image in the plain mode
            ExtSize canvasSize = GetImageSize();
            int widthMax = canvasSize.Width - viewport.Width;
            int heightMax = canvasSize.Height - viewport.Height;

            int dstX = Algorithms.CheckBounds(x - (viewport.Width / 2), 0, widthMax);
            int dstY = Algorithms.CheckBounds(y - (viewport.Height / 2), 0, heightMax);

            UpdateScrollPosition(dstX, dstY);
        }

        #endregion

        #region Print support

        public override ExtSize GetImageSize()
        {
            if (fMosaicSet != null && fMosaicSet.HasFragments) {
                return fMosaicSet.CompositionSize;
            }

            return (fModel != null) ? fModel.ImageSize : ExtSize.Empty;
        }

        /// <summary>
        ///   The size of the exported image: the mosaic composition carries
        ///   the placement gap as the page margins on every side.
        /// </summary>
        public override ExtSize GetSnapshotSize()
        {
            ExtSize imageSize = GetImageSize();

            if (fMosaicSet != null && fMosaicSet.HasFragments) {
                return new ExtSize(imageSize.Width + fMosaicSet.Gap * 2,
                    imageSize.Height + fMosaicSet.Gap * 2);
            }

            return imageSize;
        }

        public override void RenderImage(RenderTarget target, bool forciblyCentered = false)
        {
            BackgroundMode bgMode = (target == RenderTarget.Printer) ? BackgroundMode.bmNone : BackgroundMode.bmAny;
            ChartDrawMode drawMode = (!forciblyCentered) ? ChartDrawMode.dmStatic : ChartDrawMode.dmStaticCentered;

            // the exported composition carries the placement gap as the page
            // margins on every side
            if (fMosaicSet == null || !fMosaicSet.HasFragments) {
                InternalDraw(target, drawMode, bgMode);
                return;
            }

            int margin = fMosaicSet.Gap;
            ExtSize imageSize = GetSnapshotSize();

            fModel.PrepareDraw(drawMode);

            // the content shifts inside the margins
            ExtPoint offs = fModel.GetOffsets();
            fModel.SetOffsets(offs.X + margin, offs.Y + margin);

            DrawBackground(target, bgMode, imageSize.Width, imageSize.Height);

            fModel.Draw(drawMode);

            // the satellites above the central tree, the bridge lines above
            // both
            var canvasRect = ExtRect.CreateBounds(0, 0, imageSize.Width, imageSize.Height);
            var contentOffs = new ExtPoint(offs.X + margin, offs.Y + margin);
            fMosaicSet.Draw(fRenderer, drawMode, contentOffs, canvasRect, false);
            fMosaicSet.DrawBridges(fRenderer, contentOffs, canvasRect, true);
        }

        #endregion
    }
}
