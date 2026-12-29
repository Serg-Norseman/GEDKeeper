/*
 *  GEDKeeper, the personal genealogical database editor.
 *  Copyright (C) 2009-2026 by Sergey V. Zhdanovskih.
 *
 *  Licensed under the GNU General Public License (GPL) v3.
 *  See LICENSE file in the project root for full license information.
 */

//#define DEBUG_IMAGE

using System;
using System.IO;
using BSLib;
using Eto.Drawing;
using Eto.Forms;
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

        private readonly TreeChartModel fModel;
        private readonly TCMiniMapControl fMiniMapControl;
        private readonly TreeControlsList<ITreeControl> fTreeControls;
        private readonly TweenLibrary fTween;

        private ITreeControl fActiveControl;
        private Image fBackgroundImage;
        private ChartControlMode fMode = ChartControlMode.Default;
        private int fMouseX;
        private int fMouseY;
        private TreeChartOptions fOptions;
        private TreeChartPerson fSelected;
        private GDMIndividualRecord fSaveSelection;
        //private bool fNeedsInitialCentering;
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

        public TreeChartKind Kind
        {
            get { return fModel.Kind; }
            set { fModel.Kind = value; }
        }

        public TreeChartModel Model
        {
            get { return fModel; }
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
            fBackgroundImage = null;

            fModel = new TreeChartModel(this);
            fRenderer = null;
            fSelected = null;
            fTraceSelected = true;

            fTreeControls = new TreeControlsList<ITreeControl>();
            fTreeControls.Add(new TCScaleControl(this));
            fTreeControls.Add(new TCGenerationsControl(this, TreeChartKind.ckDescendants));
            fMiniMapControl = new TCMiniMapControl(this);
            fTreeControls.Add(fMiniMapControl);
            //fPersonControl = new PersonControl(this);

            fTween = new TweenLibrary();
        }

        public TreeChartBox(ChartRenderer renderer) : this()
        {
            SetRenderer(renderer);
        }

        protected override void Dispose(bool disposing)
        {
            if (disposing) {
                fTween.Dispose();
                fModel.Dispose();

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

                fTreeControls.UpdateState();

                if (rootCenter) {
                    CenterPerson(fModel.Root, false);

                    // Eto/Wpf: this runs before the window is realized, so the viewport
                    // is still empty and the tween's scroll assignments may be discarded
                    // by the first layout (every tree window but the first in a session
                    // opened uncentered). Arm the one-shot re-centering on the first
                    // real viewport (see OnSizeChanged); on realized windows it is off.
                    //fNeedsInitialCentering = !Loaded;
                }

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

        private void DrawBackground(RenderTarget target, BackgroundMode background)
        {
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

            switch (background) {
                case BackgroundMode.bmNone:
                    // EtoForms/WPF: black background of image's area
                    if (target == RenderTarget.Printer) {
                        fRenderer.DrawRectangle(null, UIHelper.ConvertColor(Colors.White), 0, 0, width, height);
                    }
                    break;

                case BackgroundMode.bmImage:
                case BackgroundMode.bmFill:
                case BackgroundMode.bmAny: {
                        // when printing, sheet filling is not needed
                        if (target == RenderTarget.Printer) {
                            fRenderer.DrawRectangle(null, UIHelper.ConvertColor(Colors.White), 0, 0, width, height);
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

                                int backInt = backColor.ToArgb();
                                //Logger.WriteInfo("backColor: " + backInt);
                                if (backInt == GKColors.BlackA)
                                    backColor = UIHelper.ConvertColor(EtoThemeManager.GetThemeColor(ThemeElement.Control));

                                // theme override for interactive screen rendering only
                                if (target == RenderTarget.Screen && ChartThemeProvider.ChartOverrideEnabled) {
                                    IColor themedBack;
                                    if (ChartThemeProvider.TryGetColor(ThemeElement.TreeBackground, out themedBack)) {
                                        backColor = themedBack;
                                    }
                                }

                                // FIXME: some weird stuff in Linux
                                backInt = backColor.ToArgb();
                                if (backInt == GKColors.BlackA)
                                    backColor = UIHelper.ConvertColor(Colors.White);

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
            DrawBackground(target, background);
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

        public void RecalcChart(bool noRedraw = false)
        {
            Graphics gfx = null;
            if (fRenderer is EtoGfxRenderer) {
                //gfx = CreateGraphics();
                //fRenderer.SetTarget(gfx, false);
            }

            try {
                fModel.RecalcChart();
            } finally {
                if (fRenderer is EtoGfxRenderer && gfx != null) {
                    gfx.Dispose();
                }
            }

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
            switch (e.Key) {
                case Keys.F4:
                    ToggleCollapse();
                    e.Handled = true;
                    break;

                case Keys.Add:
                    SetScale(fModel.Scale + 0.05f);
                    e.Handled = true;
                    break;

                case Keys.Subtract:
                    SetScale(fModel.Scale - 0.05f);
                    e.Handled = true;
                    break;

                default:
                    base.OnKeyDown(e);
                    break;
            }
        }

        protected override void OnLoadComplete(EventArgs e)
        {
            base.OnLoadComplete(e);

#if OS_LINUX
            // Eto/Gtk: the opening centering from GenChartInt runs before the window
            // is realized: the viewport is still empty, and the pre-layout scroll
            // assignments are discarded by the first layout, so every tree window
            // but the first in a session opened uncentered. Re-run the centering
            // with an animation long enough to survive the first layout.
            if (fModel.Root != null) {
                fTween.StopTween();
                CenterPerson(fSelected ?? fModel.Root, true);
            }
#endif
        }

        protected override void OnSizeChanged(EventArgs e)
        {
            base.OnSizeChanged(e);

            SaveSelection();

            var imageSize = GetImageSize();
            SetImageSize(imageSize);
            fTreeControls.UpdateView();

            RestoreSelection();

            // Eto/Wpf: the opening centering from GenChartInt ran before the window was
            // realized; the viewport was still empty and the pre-layout scroll
            // assignments are discarded by the first layout. When the real viewport
            // arrives (the first size change), re-run the opening centering - the
            // animation ticks keep re-applying the target until the layout settles.
            /*if (fNeedsInitialCentering && !Viewport.IsEmpty()) {
                fNeedsInitialCentering = false;
                fTween.StopTween();
                CenterPerson(fSelected ?? fModel.Root, true);
            }*/
        }

        protected override void OnScroll(ScrollEventArgs e)
        {
            base.OnScroll(e);

            fTreeControls.UpdateView();
        }

        protected override void OnPaint(PaintEventArgs e)
        {
            // blocking drawing while renderer switched to output to files
            if (fPaintLock) return;

            fRenderer.SetTarget(e.Graphics);

            InternalDraw(RenderTarget.Screen, ChartDrawMode.dmInteractive, BackgroundMode.bmAny);

            // interactive controls
            fTreeControls.Draw(fRenderer);

            base.OnPaint(e);
        }

        protected override void OnMouseDoubleClick(MouseEventArgs e)
        {
            TreeChartPerson p = fSelected;
            DoPersonModify(new PersonModifyEventArgs(p));

            e.Handled = true;
            base.OnMouseDoubleClick(e);
        }

        protected override void OnMouseWheel(MouseEventArgs e)
        {
            //Console.WriteLine("TreeChartBox.OnMouseWheel()");

            if (e.Modifiers == Keys.Control) {
                float newScale = (e.Delta.Height > 0) ? fModel.Scale + 0.05f : fModel.Scale - 0.05f;
                //Console.WriteLine(string.Format("{0} - {1} - {2}", e.Delta.Height, fModel.Scale, newScale));
                SetScale(newScale);

                e.Handled = true;
            } else base.OnMouseWheel(e);
        }

        private MouseAction GetMouseAction(MouseEventArgs e, MouseEvent mouseEvent, out TreeChartPerson person)
        {
            var result = MouseAction.None;
            person = null;

            Point irPt = GetImageRelativeLocation(e.Location, e.Buttons != MouseButtons.None);
            int aX = irPt.X;
            int aY = irPt.Y;

            int num = fModel.Persons.Count;
            for (int i = 0; i < num; i++) {
                TreeChartPerson p = fModel.Persons[i];
                if (!p.IsVisible) continue;
                ExtRect persRt = p.Rect;

                if (persRt.Contains(aX, aY)) {
                    person = p;

                    if (e.Buttons == MouseButtons.Primary && mouseEvent == MouseEvent.meDown) {
                        result = MouseAction.Select;
                        break;
                    } else if (e.Buttons == MouseButtons.Alternate && mouseEvent == MouseEvent.meUp) {
                        result = MouseAction.Properties;
                        break;
                    } else if (mouseEvent == MouseEvent.meMove) {
                        result = MouseAction.Highlight;
                        break;
                    }
                }

                ExtRect expRt = fModel.GetExpanderRect(persRt);
                if ((e.Buttons == MouseButtons.Primary && mouseEvent == MouseEvent.meUp) && expRt.Contains(aX, aY)) {
                    person = p;
                    result = MouseAction.Expand;
                    break;
                }

                expRt = fModel.GetCollapseRect(p);
                if ((e.Buttons == MouseButtons.Primary && mouseEvent == MouseEvent.meUp) && expRt.Contains(aX, aY)) {
                    person = p;
                    result = MouseAction.CollapseBranch;
                    break;
                }

                ExtRect infoRt = fModel.GetInfoRect(persRt);
                if ((e.Buttons == MouseButtons.Primary && mouseEvent == MouseEvent.meUp) && infoRt.Contains(aX, aY)) {
                    person = p;
                    result = MouseAction.Info;
                    break;
                }
            }

            if (result == MouseAction.None && person == null) {
                if (e.Buttons == MouseButtons.Alternate && mouseEvent == MouseEvent.meDown) {
                    result = MouseAction.Drag;
                }
            }

            return result;
        }

        protected override void OnMouseDown(MouseEventArgs e)
        {
            Point evtPt = new Point(e.Location);
            var ctlPoint = GetControlRelativeLocation(e.Location, e.Buttons != MouseButtons.None);
            fMouseX = evtPt.X;
            fMouseY = evtPt.Y;

            // mini-map handles its clicks before the default chart actions
            if (fMiniMapControl.Visible && fMiniMapControl.Contains((int)ctlPoint.X, (int)ctlPoint.Y)) {
                fMiniMapControl.MouseDown((int)ctlPoint.X, (int)ctlPoint.Y);
                InvalidateContent();

                e.Handled = true;
                base.OnMouseDown(e);
                return;
            }

            switch (fMode) {
                case ChartControlMode.Default:
                    // hit-testing of the routed auxiliary lines (associations,
                    // reduction) goes before the selection of persons;
                    // a click off the lines drops the selection
                    if (e.Buttons == MouseButtons.Primary) {
                        Point linePt = GetImageRelativeLocation(e.Location, true);
                        RoutedLine routedLine = fModel.FindRoutedLineAt(linePt.X, linePt.Y);
                        fModel.SelectRoutedLine(routedLine);
                        if (routedLine != null) {
                            e.Handled = true;
                            base.OnMouseDown(e);
                            return;
                        }
                    }

                    TreeChartPerson mPers;
                    MouseAction mAct = GetMouseAction(e, MouseEvent.meDown, out mPers);

                    switch (mAct) {
                        case MouseAction.Select:
                            SelectBy(mPers, true);
                            break;

                        case MouseAction.Drag:
                            Cursor = Cursors.Move;
                            fMode = ChartControlMode.DragImage;
                            break;
                    }
                    break;

                case ChartControlMode.DragImage:
                    break;

                case ChartControlMode.ControlsVisible:
                    fTreeControls.MouseDown((int)ctlPoint.X, (int)ctlPoint.Y);
                    break;
            }

            e.Handled = true;
            base.OnMouseDown(e);
        }

        protected override void OnMouseMove(MouseEventArgs e)
        {
            Point evtPt = new Point(e.Location);
            var ctlPoint = GetControlRelativeLocation(e.Location, e.Buttons != MouseButtons.None);

            // while dragging the mini-map, the default chart actions are suspended
            if (fMiniMapControl.MouseCaptured) {
                fMiniMapControl.MouseMove((int)ctlPoint.X, (int)ctlPoint.Y);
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

                        if (GlobalOptions.Instance.TreeChartOptions.UseExtraControls) {
                            ITreeControl ctl = fTreeControls.Contains((int)ctlPoint.X, (int)ctlPoint.Y);

                            if (ctl != null) {
                                fMode = ChartControlMode.ControlsVisible;
                                ctl.UpdateState();
                                ctl.Visible = true;
                                ctl.MouseMove((int)ctlPoint.X, (int)ctlPoint.Y);
                                fActiveControl = ctl;

                                //pt = new Point(pt.X + Left, pt.Y + Top);
                                //fToolTip.Show(ctl.Tip, this, pt, 1500);
                                ToolTip = ctl.Tip;
                            }
                        }
                    }
                    break;

                case ChartControlMode.DragImage:
                    AdjustScroll(-(evtPt.X - fMouseX), -(evtPt.Y - fMouseY));
#if !OS_LINUX
                    fMouseX = evtPt.X;
                    fMouseY = evtPt.Y;
#endif
                    break;

                case ChartControlMode.ControlsVisible:
                    if (fActiveControl != null) {
                        if (!(fActiveControl.Contains((int)ctlPoint.X, (int)ctlPoint.Y) || fActiveControl.MouseCaptured)) {
                            fMode = ChartControlMode.Default;
                            fActiveControl.Visible = false;
                            //fToolTip.Hide(this);
                            ToolTip = "";
                            fActiveControl = null;
                        } else {
                            fActiveControl.MouseMove((int)ctlPoint.X, (int)ctlPoint.Y);
                        }
                    }
                    break;
            }

#if OS_LINUX
            InvalidateContent();
#endif

            e.Handled = true;
            base.OnMouseMove(e);
        }

        protected override void OnMouseUp(MouseEventArgs e)
        {
            Point evtPt = new Point(e.Location);
            PointF ctlPoint = GetControlRelativeLocation(e.Location, e.Buttons != MouseButtons.None);

            // release the captured mini-map before the default chart actions
            if (fMiniMapControl.MouseCaptured) {
                fMiniMapControl.MouseUp((int)ctlPoint.X, (int)ctlPoint.Y);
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
                                DoPersonProperties(new MouseEventArgs(e.Buttons, Keys.None, ctlPoint));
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
                    Cursor = Cursors.Default;
                    fMode = ChartControlMode.Default;
                    break;

                case ChartControlMode.ControlsVisible:
                    fTreeControls.MouseUp((int)ctlPoint.X, (int)ctlPoint.Y);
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
            var viewport = UIHelper.Rt2Rt(this.VisibleRect);

            if (person == null || viewport.IsEmpty() || fTween.Busy) return;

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
            int widthMax = fModel.ImageWidth - viewport.Width;
            int heightMax = fModel.ImageHeight - viewport.Height;

            int dstX = Algorithms.CheckBounds(x - (viewport.Width / 2), 0, widthMax);
            int dstY = Algorithms.CheckBounds(y - (viewport.Height / 2), 0, heightMax);

            UpdateScrollPosition(dstX, dstY);
        }

        #endregion

        #region Print support

        public override ExtSize GetImageSize()
        {
            return (fModel != null) ? fModel.ImageSize : ExtSize.Empty;
        }

        public override void RenderImage(RenderTarget target, bool forciblyCentered = false)
        {
            BackgroundMode bgMode = (target == RenderTarget.Printer) ? BackgroundMode.bmNone : BackgroundMode.bmAny;
            ChartDrawMode drawMode = (!forciblyCentered) ? ChartDrawMode.dmStatic : ChartDrawMode.dmStaticCentered;
            InternalDraw(target, drawMode, bgMode);
        }

        #endregion
    }
}
