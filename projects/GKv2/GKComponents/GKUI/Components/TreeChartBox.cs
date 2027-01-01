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
using System.Drawing;
using System.IO;
using System.Windows.Forms;
using BSLib;
using GDModel;
using GKCore;
using GKCore.Charts;
using GKCore.Design;
using GKCore.Design.Graphics;
using GKCore.Options;
using GKUI.Platform;
using GKUI.Platform.Handlers;
using GKUI.Themes;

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

        private readonly ToolTip fToolTip;
        private readonly TCMiniMapControl fMiniMapControl;
        private readonly TreeControlsList<ITreeControl> fTreeControls;
        private readonly TweenLibrary fTween;

        // the composition set: the facade over the central fragment and the
        // satellites (the flat no-mosaic mode is this set with the central
        // fragment only); it lives as long as the box
        private readonly TreeFragmentSet fMosaicSet;

        // the animation of the composition: the marching ants of the
        // selected bridge line and the tracked sources lines of the
        // satellite fragments
        private ITimer fAnimTimer;

        // the deferred zoom sync of the composition: one re-layout burst
        // after the scale gesture stops (the packing never re-runs on the
        // zoom)
        private ITimer fZoomSyncTimer;

        // the viewport position at the drag start: the pan that did not
        // move the view is processed as a click
        private int fDragScrollX;
        private int fDragScrollY;

        private ITreeControl fActiveControl;
        private Image fBackgroundImage;
        private ChartControlMode fMode = ChartControlMode.Default;
        private int fMouseX;
        private int fMouseY;
        private TreeChartOptions fOptions;
        private TreeChartPerson fSelected;
        private GDMIndividualRecord fSaveSelection;
        private bool fTraceKinships;
        private bool fTraceSelected;

        #endregion

        #region Public properties

        public event PersonModifyEventHandler PersonModify;

        public event RootChangedEventHandler RootChanged;

        public event MouseEventHandler PersonProperties;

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
                InvalidateContent();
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

        /// <summary>
        ///   The highlighted person of a satellite fragment (read-only
        ///   selection: highlight, centering and the limited context menu);
        ///   null when no satellite person is pointed.
        /// </summary>
        public TreeChartPerson SatSelected
        {
            get { return fMosaicSet.SatSelected; }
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
                InvalidateContent();
            }
        }

        #endregion

        #region Instance control

        public TreeChartBox()
        {
            fBackgroundImage = null;

            fModels = new List<TreeChartModel>();
            fModels.Add(new TreeChartModel(this));
            fRenderer = null;
            fSelected = null;
            fToolTip = new ToolTip();
            fTraceSelected = true;

            fTreeControls = new TreeControlsList<ITreeControl>();
            fTreeControls.Add(new TCScaleControl(this));
            fTreeControls.Add(new TCGenerationsControl(this, TreeChartKind.ckDescendants));
            fMiniMapControl = new TCMiniMapControl(this);
            fTreeControls.Add(fMiniMapControl);
            //fPersonControl = new PersonControl(this);

            fTween = new TweenLibrary();

            // the composition set lives as long as the box: the flat mode
            // (the mosaic off) is this set with the central fragment only
            fMosaicSet = new TreeFragmentSet();
            fMosaicSet.SetCentral(fModel);
        }

        public TreeChartBox(ChartRenderer renderer) : this()
        {
            SetRenderer(renderer);
        }

        protected override void Dispose(bool disposing)
        {
            if (disposing) {
                fTween.Dispose();

                StopAnimTimer();

                StopZoomSyncTimer();

                fMosaicSet.Dispose();

                for (int i = 0; i < fModels.Count; i++) {
                    fModels[i].Dispose();
                }

                if (fTreeControls != null) fTreeControls.Dispose();
            }
            base.Dispose(disposing);
        }

        public override void SetLayout(IChartLayout layout)
        {
            base.SetLayout(layout);
            fModel.SetLayout(layout);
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

                // the composition is rebuilt on the new central root
                fMosaicSet.ClearSatSelection();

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
            fBackgroundImage = null;
        }

        private void DrawBackground(RenderTarget target, BackgroundMode background, int width, int height)
        {
            switch (background) {
                case BackgroundMode.bmNone:
                    break;

                case BackgroundMode.bmImage:
                case BackgroundMode.bmFill:
                case BackgroundMode.bmAny: {
                        // when printing, sheet filling is not needed
                        if (target == RenderTarget.Printer) {
                            fRenderer.DrawRectangle(null, UIHelper.ConvertColor(Color.White), 0, 0, width, height);
                        } else {
                            var opts = GlobalOptions.Instance.TreeChartOptions;

                            if (!string.IsNullOrEmpty(opts.BackgroundImage) && fBackgroundImage == null && File.Exists(opts.BackgroundImage)) {
                                fBackgroundImage = new Bitmap(opts.BackgroundImage);
                            }

                            if (fBackgroundImage != null) {
                                using (Brush textureBrush = new TextureBrush(fBackgroundImage)) {
                                    fRenderer.FillRectangle(new BrushHandler(textureBrush), 0, 0, width, height);
                                }
                            } else {
                                IColor backColor = opts.BackgroundColor;
                                if (backColor.ToArgb() == GKColors.BlackA)
                                    backColor = UIHelper.ConvertColor(WFThemeManager.GetThemeColor(ThemeElement.Control));

                                // theme override for interactive screen rendering only
                                if (target == RenderTarget.Screen && ChartThemeProvider.ChartOverrideEnabled) {
                                    IColor themedBack;
                                    if (ChartThemeProvider.TryGetColor(ThemeElement.TreeBackground, out themedBack)) {
                                        backColor = themedBack;
                                    }
                                }

                                fRenderer.DrawRectangle(null, backColor, 0, 0, width, height);
                            }
                        }
                    }
                    break;
            }
        }

        private void InternalDraw(RenderTarget target, ChartDrawMode drawMode, BackgroundMode background)
        {
            fModel.PrepareDraw(drawMode);

            int width, height;
            if (target == RenderTarget.Screen) {
                var rect = ClientRectangle;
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
            // For a component without a large nested canvas,
            // the render origin is independent of the viewport.
            return new ExtPoint(0, 0);
        }

        /// <summary>
        ///   The mosaic mode of this chart window: a deliberate per-window
        ///   toggle (the item of the modes menu), not a shared option — the
        ///   new tree windows always start in the plain mode.
        /// </summary>
        public bool Mosaic { get; set; }

        /// <summary>
        /// Rebuilds or drops the mosaic composition after the central model
        /// changed (a non-persistent session mode, the item of the modes menu).
        /// </summary>
        public void UpdateMosaic()
        {
            bool enable = (Mosaic && fRenderer != null && fModel.Root != null);

            // the composition is rebuilt at the fresh placements: the pending
            // zoom sync of the old constellation is stale
            StopZoomSyncTimer();

            // the composition is rebuilt: the satellite selection is stale
            fMosaicSet.ClearSatSelection();

            if (!enable) {
                // the flat mode: the set keeps the central fragment only
                fMosaicSet.ClearSatellites();
            } else {
                // the satellite recalc needs the live renderer target (the same
                // requirement as the central RecalcChart on WinForms)
                Graphics gfx = null;
                if (fRenderer is WFGfxRenderer) {
                    gfx = CreateGraphics();
                    fRenderer.SetTarget(gfx);
                }

                try {
                    fMosaicSet.Rebuild(fModel, fRenderer);
                } catch (Exception ex) {
                    Logger.WriteError("TreeChartBox.UpdateMosaic()", ex);
                } finally {
                    if (fRenderer is WFGfxRenderer && gfx != null) {
                        gfx.Dispose();
                    }
                }
            }

            UpdateAnimTimer();
            SetImageSize(GetImageSize(), true);
            Invalidate();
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

            // the satellite recalc needs the live renderer target (the same
            // requirement as the central RecalcChart on WinForms)
            Graphics gfx = null;
            try {
                if (fRenderer is WFGfxRenderer) {
                    gfx = CreateGraphics();
                    fRenderer.SetTarget(gfx);
                }

                fMosaicSet.SyncZoom(fModel);

                UpdateAnimTimer();
                SetImageSize(GetImageSize(), true);
                Invalidate();
            } catch (Exception ex) {
                Logger.WriteError("TreeChartBox.ZoomSyncTimerTick()", ex);
            } finally {
                if (gfx != null) {
                    gfx.Dispose();
                }
            }
        }

        private void StopZoomSyncTimer()
        {
            if (fZoomSyncTimer != null) {
                fZoomSyncTimer.Dispose();
                fZoomSyncTimer = null;
            }
        }

        /// <summary>
        ///   The animation timer of the composition: the marching ants of
        ///   the selected bridge and the tracked sources lines of the
        ///   satellite fragments; runs only while something is animated.
        /// </summary>
        private void UpdateAnimTimer()
        {
            bool need = fMosaicSet.NeedsTick;

            if (need && fAnimTimer == null) {
                fAnimTimer = AppHost.Instance.CreateTimer(100, AnimTickTimer);
                fAnimTimer.Enabled = true;
            } else if (!need && fAnimTimer != null) {
                fAnimTimer.Dispose();
                fAnimTimer = null;
            }
        }

        private void AnimTickTimer(object sender, EventArgs e)
        {
            if (fMosaicSet.Tick()) {
                InvalidateContent();
            }
        }

        private void StopAnimTimer()
        {
            if (fAnimTimer != null) {
                fAnimTimer.Dispose();
                fAnimTimer = null;
            }
        }

        public void RecalcChart(bool noRedraw = false)
        {
            Graphics gfx = null;
            if (fRenderer is WFGfxRenderer) {
                gfx = CreateGraphics();
                fRenderer.SetTarget(gfx);
            }

            try {
                fModel.RecalcChart();
            } finally {
                if (fRenderer is WFGfxRenderer && gfx != null) {
                    gfx.Dispose();
                }
            }

            // the composition size follows the central fragment (the flat
            // mode is the set without satellites)
            fMosaicSet.SetCentral(fModel);

            var imageSize = GetImageSize();
            SetImageSize(imageSize, noRedraw);
        }

        /// <summary>
        /// Notification from the theme engine: switch on/off the themed
        /// decorations (colors and font) of the interactive chart.
        /// </summary>
        public void OnThemeChanged()
        {
            fModel.UseThemeFont = ChartThemeProvider.ChartOverrideEnabled;
            RecalcChart(true);

            // the satellites pick up the theme font and the re-packed
            // geometry (the card sizes change with the theme font); the
            // themed bridge pens are re-created lazily on the next draw
            fMosaicSet.ResetThemedPens();
            if (fMosaicSet.HasFragments) {
                int num = fMosaicSet.Fragments.Count;
                for (int i = 0; i < num; i++) {
                    fMosaicSet.Fragments[i].Model.UseThemeFont = fModel.UseThemeFont;
                }

                fMosaicSet.SyncZoom(fModel);
            }

            InvalidateContent();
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

        private void DoPersonProperties(MouseEventArgs eArgs)
        {
            PersonProperties?.Invoke(this, eArgs);
        }

        private void DoZoomChanged()
        {
            ZoomChanged?.Invoke(this, new EventArgs());
        }

        protected override void OnKeyDown(KeyEventArgs e)
        {
            switch (e.KeyCode) {
                case Keys.F4:
                    ToggleCollapse();
                    break;

                case Keys.Add:
                case Keys.Oemplus:
                    SetScale(fModel.Scale + 0.05f);
                    e.Handled = true;
                    break;

                case Keys.Subtract:
                case Keys.OemMinus:
                    SetScale(fModel.Scale - 0.05f);
                    e.Handled = true;
                    break;
            }

            base.OnKeyDown(e);
        }

        protected override void OnSizeChanged(EventArgs e)
        {
            SaveSelection();

            var imageSize = GetImageSize();
            SetImageSize(imageSize);
            fTreeControls.UpdateView();

            RestoreSelection();

            base.OnSizeChanged(e);
        }

        protected override void OnScroll(ScrollEventArgs e)
        {
            base.OnScroll(e);

            fTreeControls.UpdateView();
        }

        protected override void OnPaint(PaintEventArgs e)
        {
            // WinForms repaints only the clip rectangle after the scroll blit;
            // a partial paint leaves the blit-shifted pixels outside the exposed
            // region (the mini-map tears, glyphs accumulate artifacts). Reset the
            // clip: every paint redraws the whole client (cheap for the virtual
            // canvas, culled and double-buffered), so any paint is a clean one.
            e.Graphics.ResetClip();

            fRenderer.SetTarget(e.Graphics);

            InternalDraw(RenderTarget.Screen, ChartDrawMode.dmInteractive, BackgroundMode.bmAny);

            // mosaic composition: satellites above the central tree,
            // the bridge lines above both
            if (fMosaicSet.HasFragments) {
                fMosaicSet.Draw(fRenderer, ChartDrawMode.dmInteractive, fModel.GetOffsets(), Viewport, VirtualCanvas);
                fMosaicSet.DrawBridges(fRenderer, fModel.GetOffsets(), Viewport, VirtualCanvas);
            }

            // interactive controls
            fTreeControls.Draw(fRenderer);

            base.OnPaint(e);
        }

        protected override void OnDoubleClick(EventArgs e)
        {
            // the satellite fragment persons are read-only: no editing
            // procedures on them (the cursor position is the only reliable
            // point of the double click in WinForms)
            Point dblPt = PointToClient(Cursor.Position);
            ExtPoint modelPt = GetModelPoint(new MouseEventArgs(MouseButtons.None, 0, dblPt.X, dblPt.Y, 0));
            ChartHit dblHit = fMosaicSet.HitTest(modelPt.X, modelPt.Y, MouseEvent.meDown, false, false);
            if (dblHit == null || dblHit.IsCentral) {
                TreeChartPerson p = fSelected;
                DoPersonModify(new PersonModifyEventArgs(p));
            }

            base.OnDoubleClick(e);
        }

        protected override void OnMouseWheel(MouseEventArgs e)
        {
            if (ModifierKeys == Keys.Control) {
                float newScale = (e.Delta > 0) ? fModel.Scale + 0.05f : fModel.Scale - 0.05f;
                SetScale(newScale);
            } else base.OnMouseWheel(e);
        }

        /// <summary>
        ///   The model-space point of a mouse event: the event coordinates
        ///   minus the drawing offsets of the central model (the offsets
        ///   handle both the scroll and the centering; the composition
        ///   coordinates of the satellites come out of the same mapping).
        /// </summary>
        private ExtPoint GetModelPoint(MouseEventArgs e)
        {
            ExtPoint offsets = fModel.GetOffsets();
            return new ExtPoint(e.X - offsets.X, e.Y - offsets.Y);
        }

        /// <summary>
        ///   The common mouse-up path of the Default mode: the unified
        ///   hit-test of the composition resolves the person and the
        ///   action; the actions are applied by the fragment rules (the
        ///   central fragment in full, the satellite fragments read-only).
        /// </summary>
        private void ProcessChartMouseUp(MouseEventArgs e)
        {
            ExtPoint modelPt = GetModelPoint(e);
            ChartHit hit = fMosaicSet.HitTest(modelPt.X, modelPt.Y, MouseEvent.meUp,
                e.Button == MouseButtons.Left, e.Button == MouseButtons.Right);
            if (hit == null) return;

            if (!hit.IsCentral) {
                // the satellite fragments are read-only: the selection, the
                // brief info, the limited context menu
                switch (hit.Action) {
                    case MouseAction.Properties:
                        fMosaicSet.SelectSatellite(hit.Person);
                        DoPersonProperties(new MouseEventArgs(e.Button, 1, e.X, e.Y, 0));
                        break;

                    case MouseAction.Info:
                        fMosaicSet.SelectSatellite(hit.Person);
                        DoInfoRequest(hit.Person);
                        break;

                    case MouseAction.Select:
                        // the click selects the card and moves the view to
                        // it: the animated centering (the instant jump of
                        // the press looks unpleasant)
                        fMosaicSet.SelectSatellite(hit.Person);
                        CenterViewAnimated(hit.View.Placement.Left + hit.Person.Rect.Left + hit.Person.Rect.Width / 2,
                            hit.View.Placement.Top + hit.Person.Rect.Top + hit.Person.Rect.Height / 2);
                        Invalidate();
                        break;
                }
                return;
            }

            switch (hit.Action) {
                case MouseAction.Properties:
                    // the selections are exclusive: the central menu is
                    // always full, whatever was selected before
                    fMosaicSet.ClearSatSelection();
                    SelectBy(hit.Person, false);
                    if (fSelected == hit.Person && fSelected.Rec != null) {
                        DoPersonProperties(new MouseEventArgs(e.Button, 1, e.X, e.Y, 0));
                    }
                    break;

                case MouseAction.Expand:
                    GenChart(hit.Person.Rec, TreeChartKind.ckBoth, true);
                    DoRootChanged(hit.Person);
                    break;

                case MouseAction.CollapseBranch:
                    ToggleCollapse(hit.Person);
                    break;

                case MouseAction.Info:
                    DoInfoRequest(hit.Person);
                    break;
            }
        }

        protected override void OnMouseDown(MouseEventArgs e)
        {
            Point evtPt = e.Location;
            fMouseX = evtPt.X;
            fMouseY = evtPt.Y;

            // mini-map handles its clicks before the default chart actions
            if (fMiniMapControl.Visible && fMiniMapControl.Contains(evtPt.X, evtPt.Y)) {
                ScrollLocked(delegate {
                    fMiniMapControl.MouseDown(evtPt.X, evtPt.Y);
                });

                base.OnMouseDown(e);
                return;
            }

            switch (fMode) {
                case ChartControlMode.Default:
                    // hit-testing of the routed auxiliary lines (associations,
                    // reduction) goes before the selection of persons;
                    // a click off the lines drops the selection
                    if (e.Button == MouseButtons.Left) {
                        ExtPoint linePt = GetModelPoint(e);
                        RoutedLine routedLine = fModel.FindRoutedLineAt(linePt.X, linePt.Y);
                        fModel.SelectRoutedLine(routedLine);
                        if (routedLine != null) {
                            fMosaicSet.ClearSatSelection();
                            base.OnMouseDown(e);
                            return;
                        }
                    }

                    // the interactive bridge lines go before the persons: a
                    // click selects the bridge (the marching ants), a click
                    // elsewhere drops the selection
                    if (e.Button == MouseButtons.Left && fMosaicSet.HasFragments) {
                        ExtPoint bridgePt = GetModelPoint(e);
                        FragmentLine bridge = fMosaicSet.FindBridgeAt(bridgePt.X, bridgePt.Y);
                        fMosaicSet.SelectBridge(bridge);
                        if (bridge != null) {
                            fMosaicSet.ClearSatSelection();
                            UpdateAnimTimer();
                            Invalidate();
                            base.OnMouseDown(e);
                            return;
                        }
                    }

                    // the unified hit-test of the composition: the central
                    // fragment persons get the full set of the actions, the
                    // satellite fragment persons are read-only
                    ExtPoint modelPt = GetModelPoint(e);
                    ChartHit hit = fMosaicSet.HitTest(modelPt.X, modelPt.Y, MouseEvent.meDown,
                        e.Button == MouseButtons.Left, e.Button == MouseButtons.Right);

                    if (hit != null && hit.Action == MouseAction.Select) {
                        if (hit.IsCentral) {
                            // the selections are exclusive
                            fMosaicSet.ClearSatSelection();
                            SelectBy(hit.Person, true);
                        } else {
                            // the satellite selection is read-only: the
                            // highlight only, the view moves to the card on
                            // the release (animated)
                            SetSelected(null);
                            fMosaicSet.SelectSatellite(hit.Person);
                            Invalidate();
                        }
                    } else if (hit == null) {
                        // a click off the persons drops the satellite selection
                        fMosaicSet.ClearSatSelection();

                        // the pan: the right button drag; the release without
                        // the scroll change is processed as a click
                        if (e.Button == MouseButtons.Right) {
                            Cursor = Cursors.SizeAll;
                            fMode = ChartControlMode.DragImage;
                            fDragScrollX = Viewport.Left;
                            fDragScrollY = Viewport.Top;
                        }
                    }
                    break;

                case ChartControlMode.DragImage:
                    break;

                case ChartControlMode.ControlsVisible:
                    fTreeControls.MouseDown(evtPt.X, evtPt.Y);
                    break;
            }

            base.OnMouseDown(e);
        }

        protected override void OnMouseMove(MouseEventArgs e)
        {
            Point evtPt = e.Location;

            // while dragging the mini-map, the default chart actions are suspended
            if (fMiniMapControl.MouseCaptured) {
                ScrollLocked(delegate {
                    fMiniMapControl.MouseMove(evtPt.X, evtPt.Y);
                });

                base.OnMouseMove(e);
                return;
            }

            switch (fMode) {
                case ChartControlMode.Default:
                    // the hover highlight is a feature of the central fragment
                    ExtPoint movePt = GetModelPoint(e);
                    ChartHit hit = fMosaicSet.HitTest(movePt.X, movePt.Y, MouseEvent.meMove, false, false);

                    if (hit != null && hit.IsCentral && hit.Action == MouseAction.Highlight) {
                        SetHighlight(hit.Person);
                    } else {
                        SetHighlight(null);

                        if (GlobalOptions.Instance.TreeChartOptions.UseExtraControls) {
                            ITreeControl ctl = fTreeControls.Contains(evtPt.X, evtPt.Y);

                            if (ctl != null) {
                                fMode = ChartControlMode.ControlsVisible;
                                ctl.UpdateState();
                                ctl.Visible = true;
                                ctl.MouseMove(evtPt.X, evtPt.Y);
                                fActiveControl = ctl;

                                fToolTip.Show(ctl.Tip, this, e.X + Left, e.Y + Top, 1500);
                            }
                        }
                    }
                    break;

                case ChartControlMode.DragImage:
                    // keep the mini-map viewport-stationary and its viewport frame
                    // current during the pan (see the WndProc remark)
                    ScrollLocked(delegate {
                        AdjustScroll(-(evtPt.X - fMouseX), -(evtPt.Y - fMouseY));
                    });

                    fMouseX = evtPt.X;
                    fMouseY = evtPt.Y;
                    break;

                case ChartControlMode.ControlsVisible:
                    if (fActiveControl != null) {
                        if (!(fActiveControl.Contains(evtPt.X, evtPt.Y) || fActiveControl.MouseCaptured)) {
                            fMode = ChartControlMode.Default;
                            fActiveControl.Visible = false;
                            fToolTip.Hide(this);
                            fActiveControl = null;
                        } else {
                            fActiveControl.MouseMove(evtPt.X, evtPt.Y);
                        }
                    }
                    break;
            }

            base.OnMouseMove(e);
        }

        protected override void OnMouseUp(MouseEventArgs e)
        {
            Point evtPt = e.Location;

            // release the captured mini-map before the default chart actions
            if (fMiniMapControl.MouseCaptured) {
                fMiniMapControl.MouseUp(evtPt.X, evtPt.Y);
                InvalidateContent();

                base.OnMouseUp(e);
                return;
            }

            switch (fMode) {
                case ChartControlMode.Default:
                    ProcessChartMouseUp(e);
                    break;

                case ChartControlMode.DragImage:
                    Cursor = Cursors.Default;
                    fMode = ChartControlMode.Default;

                    // the pan that did not move the view is a click: process
                    // it by the common path (the menu of the card under the
                    // cursor, or nothing on the empty place)
                    if (Viewport.Left == fDragScrollX && Viewport.Top == fDragScrollY) {
                        ProcessChartMouseUp(e);
                    }
                    break;

                case ChartControlMode.ControlsVisible:
                    fTreeControls.MouseUp(evtPt.X, evtPt.Y);
                    break;
            }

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

            InvalidateContent();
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

            InvalidateContent();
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
                fTween.StartTween(TweenScroll, srcX, srcY, dstX, dstY, TweenAnimation.EaseInOutQuad, timeInterval);
            }
        }

        private void TweenScroll(int x, int y)
        {
            // keep the mini-map viewport-stationary and its viewport frame current
            // during the animated centering (see the WndProc remark)
            ScrollLocked(delegate {
                UpdateScrollPosition(x, y);
            });
        }

        /// <summary>
        /// Centers the viewport on the given point of the diagram (composition
        /// coordinates; model coordinates in the plain mode); unlike
        /// CenterPerson, without animation and for arbitrary points.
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

        /// <summary>
        /// The animated centering of the viewport on the given point of the
        /// composition canvas (the satellite navigation): unlike the
        /// instant SetViewportCenter, the tween moves the view smoothly;
        /// a running tween is replaced.
        /// </summary>
        private void CenterViewAnimated(int x, int y)
        {
            var viewport = this.Viewport;

            // the real canvas: the composition of the mosaic mode, or the
            // central model image in the plain mode
            ExtSize canvasSize = GetImageSize();
            int widthMax = canvasSize.Width - viewport.Width;
            int heightMax = canvasSize.Height - viewport.Height;

            int srcX = viewport.Left;
            int srcY = viewport.Top;
            int dstX = Algorithms.CheckBounds(x - (viewport.Width / 2), 0, widthMax);
            int dstY = Algorithms.CheckBounds(y - (viewport.Height / 2), 0, heightMax);

            if ((srcX != dstX) || (srcY != dstY)) {
                fTween.StopTween();
                fTween.StartTween(TweenScroll, srcX, srcY, dstX, dstY, TweenAnimation.EaseInOutQuad, 20);
            }
        }

        #endregion

        #region Print support

        public override ExtSize GetImageSize()
        {
            if (fMosaicSet.HasComposition) {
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

            if (fMosaicSet.HasFragments) {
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
            if (!fMosaicSet.HasFragments) {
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
