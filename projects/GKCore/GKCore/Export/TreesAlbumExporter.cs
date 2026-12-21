/*
 *  GEDKeeper, the personal genealogical database editor.
 *  Copyright (C) 2009-2026 by Sergey V. Zhdanovskih.
 *
 *  Licensed under the GNU General Public License (GPL) v3.
 *  See LICENSE file in the project root for full license information.
 */

using System;
using System.Collections.Generic;
using BSLib;
using GDModel;
using GKCore.Charts;
using GKCore.Design;
using GKCore.Design.Graphics;
using GKCore.Export.Formats;
using GKCore.Locales;
using GKCore.Options;
using GKCore.Tools;
using GKCore.Utilities;

namespace GKCore.Export
{
    public sealed class TreesAlbumExporter : ReportExporter
    {
        private const float WidthOverflowTolerance = 1.0f;
        private const float FitTolerance = 0.005f;
        private const int LabelGap = 1;
        private const int BorderPad = 4;

        // Experimental "old photo album" placement: when a fragment fills its slot so
        // densely that the leftover of the free rect cannot host even a minimal
        // fragment (one person of one generation), the fragment is centered in that
        // dimension and the leftover is spread evenly, staying the white space of
        // the page (deliberate slight irregularity instead of equal intervals).
        // Compile-time switch (no option): toggle to compare the layouts.
        private const bool IrregularFragmentPlacement = true;

        // a text label related to a fragment; the coordinates are local to the fragment
        private sealed class LabelDraw
        {
            public readonly string Text;
            public readonly string Anchor;
            public readonly IFont Font;
            public readonly int X;
            public readonly int Y;

            public LabelDraw(string text, string anchor, IFont font, int x, int y)
            {
                Text = text;
                Anchor = anchor;
                Font = font;
                X = x;
                Y = y;
            }
        }

        private sealed class FragmentInfo
        {
            public readonly object Template;
            public readonly ExtSize Size;
            public readonly List<LabelDraw> Anchors;
            public readonly List<LabelDraw> Links;

            public FragmentInfo(object template, ExtSize size)
            {
                Template = template;
                Size = size;
                Anchors = new List<LabelDraw>();
                Links = new List<LabelDraw>();
            }
        }

        private sealed class PlacedFragment
        {
            public readonly FragmentInfo Fragment;
            // the position of the fragment on the page, screen coordinates
            public readonly ExtRectF Place;

            public PlacedFragment(FragmentInfo fragment, ExtRectF place)
            {
                Fragment = fragment;
                Place = place;
            }
        }

        private sealed class AlbumPage
        {
            public readonly List<ExtRectF> FreeRects;
            public readonly List<PlacedFragment> Fragments;

            public AlbumPage()
            {
                FreeRects = new List<ExtRectF>();
                Fragments = new List<PlacedFragment>();
            }
        }

        private readonly Queue<IndiObj> fIndiQueue;
        private readonly HashSet<string> fProcessed;
        private readonly GKVarCache<GDMIndividualRecord, int> fIndiIndex;
        private readonly List<AlbumPage> fPages;

        private IList<PatriarchObj> fPatList;
        private ExtRectF fPageSize;
        private ChartRenderer fRenderer;
        private ChartRenderer fFragmentRenderer;
        private IFont fLinkFont;
        private IFont fTextFont;
        private bool fPackFragments;
        private GfxBorderStyle fBorderStyle;

        public TreesAlbumExporter(IBaseWindow baseWin) : base(baseWin, true)
        {
            fPDFOnly = true;
            fIndiQueue = new Queue<IndiObj>();
            fProcessed = new HashSet<string>();
            fIndiIndex = new GKVarCache<GDMIndividualRecord, int>();
            fPages = new List<AlbumPage>();
            fPackFragments = GlobalOptions.Instance.TreesAlbumOptions.PackFragments;
            fBorderStyle = GlobalOptions.Instance.TreesAlbumOptions.BorderStyle;
            fTitle = LangMan.LS(LSID.TreesAlbum);
        }

        /// <summary>
        /// Pack the fragments of trees, placing several of them on one page
        /// (TreesAlbumOptions.PackFragments; the property allows a runtime
        /// override).
        /// </summary>
        public bool PackFragments
        {
            get { return fPackFragments; }
            set { fPackFragments = value; }
        }

        protected override void InternalGenerate()
        {
            try {
                IColor clrBlack = AppHost.GfxProvider.CreateColor(0x000000);
                IColor clrBlue = AppHost.GfxProvider.CreateColor(0x0000FF);

                fLinkFont = fWriter.CreateFont("", 8f, false, true, clrBlue);
                fTextFont = fWriter.CreateFont("", 8f, false, false, clrBlack);

                fWriter.EnablePageNumbers();

                fRenderer = fWriter.GetPageRenderer();
                if (fRenderer == null) {
                    Logger.WriteError("TreesAlbumExporter.InternalGenerate(): renderer is null");
                    return;
                }
                fFragmentRenderer = fWriter.GetPageRenderer();

                IFont titleFont = fWriter.CreateFont("", 30f, true, false, clrBlack);
                fPageSize = fWriter.GetPageSize();
                float pageHeight = fPageSize.GetHeight();
                float pageWidth = fPageSize.GetWidth();
                float halfpage = (pageHeight - titleFont.Height) / 2f;
                fWriter.NewLine(0.0f, halfpage);
                fWriter.AddParagraph(fTitle, titleFont, TextAlignment.taCenter);

                var chartOptions = new TreeChartOptions();
                chartOptions.Assign(GlobalOptions.Instance.TreeChartOptions);
                chartOptions.DefaultPortraits = false;
                chartOptions.HideChildSpouses = false;
                chartOptions.HideUnknownSpouses = true;
                chartOptions.InvertedTree = false;
                chartOptions.Kinship = false;
                chartOptions.ShowPlaces = false;
                // the border of the fragments is drawn by the exporter itself
                // (TreesAlbumOptions.BorderStyle), not by the chart model
                chartOptions.BorderStyle = GfxBorderStyle.None;

                var treeBox = AppHost.Container.Resolve<ITreeChart>();
                treeBox.Base = fBase;
                treeBox.Options = chartOptions;
                treeBox.Height = (int)pageHeight;
                treeBox.Width = (int)pageWidth;

                var treeModel = treeBox.Model;
                treeModel.ScaleLimits = false;

                AppHost.Instance.ExecuteWork((controller) => {
                    fPatList = PatriarchsMan.GetPatriarchsList(fBase.Context, GlobalOptions.Instance.TreesAlbumOptions.GensMin, false, controller, true);
                });

                SortHelper.QuickSort(fPatList, PatriarchsCompare);

                // the fragment pipeline is moved off the UI thread: on large bases it
                // takes minutes, and the UI thread only serves the progress dialog here
                AppHost.Instance.ExecuteWork((controller) => {
                    // Note: the renderer must be set here, on the worker thread, not on
                    // the UI one: InitSigns() creates all the model images (person signs,
                    // service glyphs), and WPF bitmaps are thread-affine, so they have to
                    // be owned by the rendering thread (otherwise PDFRenderer.ConvertImage
                    // fails with VerifyAccess errors).
                    treeBox.SetRenderer(fRenderer);

                    controller.Begin(LangMan.LS(LSID.TreesAlbum), fPatList.Count);

                    // phase A: rendering of fragments into the separate templates
                    for (int i = 0, num = fPatList.Count; i < num; i++) {
                        var patriarch = fPatList[i].IRec;
                        controller.SetText(patriarch.XRef);

                        fIndiQueue.Clear();
                        fIndiQueue.Enqueue(new IndiObj(patriarch, TreeChartKind.ckDescendants));

                        while (fIndiQueue.Count > 0) {
                            TryRenderTreeSlice(treeBox, treeModel, chartOptions, patriarch);
                        }

                        controller.StepTo(i + 1);
                    }

                    // phase B: the packing of fragments into the pages is performed while rendering

                    // phase C: stamping of the templates and labels onto the pages
                    WritePages(treeBox);

                    controller.End();
                });
            } catch (Exception ex) {
                Logger.WriteError("TreesAlbumExporter.InternalGenerate()", ex);
                throw;
            }
        }

        private sealed class IndiObj
        {
            public GDMIndividualRecord IRec;
            public TreeChartKind TreeKind;

            public IndiObj(GDMIndividualRecord iRec, TreeChartKind treeKind)
            {
                IRec = iRec;
                TreeKind = treeKind;
            }
        }

        private enum RenderStage { Normal, Grow, Shrink, Break }

        private void TryRenderTreeSlice(ITreeChart treeBox, TreeChartModel treeModel, TreeChartOptions chartOptions, GDMIndividualRecord currentPatriarch)
        {
            IndiObj indi = fIndiQueue.Dequeue();
            fProcessed.Add(indi.IRec.XRef);

            // the flags are reset for every fragment: the child spouses are hidden and
            // the staggered layout is applied only on demand
            chartOptions.HideChildSpouses = false;
            chartOptions.DescStaggeredLayout = false;

            ExtSize imageSize = FitTreeSlice(treeBox, treeModel, indi, out int fitDepth);

            if (imageSize.Width > fPageSize.GetWidth() + WidthOverflowTolerance) {
                // the fragment is still too wide: refit without the spouses of descendants
                chartOptions.HideChildSpouses = true;
                imageSize = FitTreeSlice(treeBox, treeModel, indi, out fitDepth);

                if (imageSize.Width > fPageSize.GetWidth() + WidthOverflowTolerance && fitDepth == 1) {
                    // the fragment is still too wide and shows only one generation of
                    // descendants: the last resort is the staggered ("chessboard") layout
                    // of the children row
                    chartOptions.DescStaggeredLayout = true;
                    imageSize = FitTreeSlice(treeBox, treeModel, indi, out _, 1);
                }
            }

            // the buffer zone around the fragment keeps the labels of its nodes inside the template
            int labelPad = (int)fTextFont.Height + LabelGap;

            // the padding under the border frame keeps the frame lines off the very
            // edge of the template (the stroke would be clipped) and away from the content
            int borderPad = (fBorderStyle != GfxBorderStyle.None) ? BorderPad : 0;
            int templateWidth = imageSize.Width + borderPad * 2;
            int templateHeight = imageSize.Height + labelPad * 2 + borderPad * 2;

            // render the fragment into a separate template (form XObject)
            object template = fRenderer.CreateTemplate(templateWidth, templateHeight);

            fFragmentRenderer.SetPageSize(new ExtSize(templateWidth, templateHeight));
            fFragmentRenderer.SetTarget(template);
            fFragmentRenderer.SaveTransform();
            fFragmentRenderer.TranslateTransform(borderPad, labelPad + borderPad);
            treeBox.SetRenderer(fFragmentRenderer);
            treeBox.RenderImage(RenderTarget.Printer, false);
            fFragmentRenderer.RestoreTransform();

            if (borderPad != 0) {
                BorderPainter.DrawBorder(fFragmentRenderer, ExtRect.CreateBounds(1, 1, templateWidth - 2, templateHeight - 2), fBorderStyle);
            }

            var fragment = new FragmentInfo(template, new ExtSize(templateWidth, templateHeight));

            var offset = treeModel.GetOffsets(); // (0, 0) for dmStatic
            var treePersons = treeModel.Persons;
            int textHeight = (int)fTextFont.Height;
            for (int i = 0; i < treePersons.Count; i++) {
                TreeChartPerson person = treePersons[i];
                GDMIndividualRecord indiRec = person.Rec;
                if (indiRec == null) continue;

                int iNum = fIndiIndex[indiRec];
                int ix = offset.X + person.Rect.Left + borderPad;
                int iy = offset.Y + person.Rect.Top - textHeight - LabelGap + labelPad + borderPad;
                string iRef = indiRec.XRef + "#" + iNum;
                fragment.Anchors.Add(new LabelDraw(iRef, iRef, fTextFont, ix, iy));

                iNum += 1;
                fIndiIndex[indiRec] = iNum;

                // Does the person have any undisplayed ancestors or descendants?
                if (!person.HasFlag(PersonFlag.pfCanExpand)) continue;

                bool hasNext = false;
                if (person.HasFlag(PersonFlag.pfAncWalk)) {
                    if (person.HasFlag(PersonFlag.pfHasInvAnc) && !IsPatriarchsDescendant(indiRec, currentPatriarch)) {
                        hasNext = CheckQueue(indiRec, TreeChartKind.ckAncestors);
                    }
                } else if (person.HasFlag(PersonFlag.pfDescWalk)) {
                    if (person.HasFlag(PersonFlag.pfSpouse)) {
                        if (person.HasFlag(PersonFlag.pfHasInvAnc) && !IsPatriarchsDescendant(indiRec, currentPatriarch)) {
                            hasNext = CheckQueue(indiRec, TreeChartKind.ckAncestors);
                        }
                    } else {
                        if (person.HasFlag(PersonFlag.pfHasInvDesc) && TreeTools.PL_SearchAnc(fTree, indiRec, currentPatriarch, true)) {
                            hasNext = CheckQueue(indiRec, TreeChartKind.ckDescendants);
                        }
                    }
                }

                if (hasNext) {
                    ix = offset.X + person.Rect.Left + borderPad;
                    iy = offset.Y + person.Rect.Bottom + (LabelGap * 2) + labelPad + borderPad;
                    iRef = indiRec.XRef + "#" + iNum;
                    fragment.Links.Add(new LabelDraw(iRef, iRef, fLinkFont, ix, iy));
                }
            }

            // the minimal fragment size: one person of one generation (the root
            // card of the slice) plus the chart margins and the template paddings;
            // a leftover of a free slot smaller than this cannot host any fragment
            int rootW = treeModel.Root.Width;
            int rootH = treeModel.Root.Height;
            int margins = treeModel.Margins;
            int minFragWidth = rootW + margins * 2 + borderPad * 2;
            int minFragHeight = rootH + margins * 2 + labelPad * 2 + borderPad * 2;

            PlaceFragment(fragment, minFragWidth, minFragHeight);
        }

        private ExtSize FitTreeSlice(ITreeChart treeBox, TreeChartModel treeModel, IndiObj indi, out int fitDepth, int fixedDepthLimit = 0)
        {
            // fixedDepthLimit > 0 pins the depth of the slice (scale-only fit);
            // otherwise the depth is adaptive: it starts at 3 and can both shrink and grow
            int depthLimit = (fixedDepthLimit > 0) ? fixedDepthLimit : 3;
            float scaleFactor = 1.0f;
            int tries = 0;
            RenderStage stage = RenderStage.Normal;

            // the best fitting attempt, with the minimal overflow of the page;
            // it protects against the oscillation of the scale factor
            float bestOverflow = float.MaxValue;
            int bestDepth = depthLimit;
            float bestScale = scaleFactor;

            while (stage != RenderStage.Break && tries <= 10) {
                treeModel.DepthLimitAncestors = depthLimit;
                treeModel.DepthLimitDescendants = depthLimit;
                treeModel.Scale = scaleFactor;
                // the model is driven directly, bypassing treeBox.GenChart(): the control
                // method performs widget updates (invalidation, scroll sizes) that are
                // useless for an offscreen chart and unsafe from the worker thread
                treeModel.GenChart(indi.IRec, indi.TreeKind);
                treeModel.RecalcChart();
                tries += 1;

                ExtSize imageSize = treeBox.GetImageSize();
                float sf = GfxHelper.ZoomToFit(imageSize.Width, imageSize.Height, fPageSize.GetWidth(), fPageSize.GetHeight());

                float overflow = Math.Max(imageSize.Width / fPageSize.GetWidth(), imageSize.Height / fPageSize.GetHeight());
                if (overflow < bestOverflow) {
                    bestOverflow = overflow;
                    bestDepth = depthLimit;
                    bestScale = scaleFactor;
                }

                if (sf < 1.0f - FitTolerance) {
                    // need to reduce image's size
                    switch (stage) {
                        case RenderStage.Normal:
                        case RenderStage.Shrink:
                            if (depthLimit > 1) {
                                depthLimit -= 1;
                                stage = RenderStage.Shrink;
                            } else {
                                // multiplicative reduction of the scale, prevents oscillation
                                scaleFactor = scaleFactor * sf;
                            }
                            break;

                        case RenderStage.Grow:
                            depthLimit -= 1;
                            stage = RenderStage.Break;
                            break;
                    }
                } else {
                    // the image fits into the page
                    if (stage == RenderStage.Shrink) {
                        stage = RenderStage.Break;
                    } else if (fixedDepthLimit > 0) {
                        stage = RenderStage.Break;
                    } else {
                        // Normal or Grow: there is spare room, try one more generation level
                        depthLimit += 1;
                        stage = RenderStage.Grow;
                    }
                }
            }

            // the final generation with the best found configuration
            bestScale = Math.Min(1.0f, bestScale);
            treeModel.DepthLimitAncestors = bestDepth;
            treeModel.DepthLimitDescendants = bestDepth;
            treeModel.Scale = bestScale;
            treeModel.GenChart(indi.IRec, indi.TreeKind);
            treeModel.RecalcChart();
            fitDepth = bestDepth;

            return treeBox.GetImageSize();
        }

        private void PlaceFragment(FragmentInfo fragment, int minFragWidth, int minFragHeight)
        {
            float fragWidth = fragment.Size.Width;
            float fragHeight = fragment.Size.Height;

            if (!fPackFragments) {
                // a separate page for each fragment, in the center of the page
                var newPage = new AlbumPage();
                float centerX = Math.Max(0f, (fPageSize.GetWidth() - fragWidth) / 2f);
                float centerY = Math.Max(0f, (fPageSize.GetHeight() - fragHeight) / 2f);
                newPage.Fragments.Add(new PlacedFragment(fragment, ExtRectF.CreateBounds(centerX, centerY, fragWidth, fragHeight)));
                fPages.Add(newPage);
                return;
            }

            AlbumPage page = null;
            ExtRectF rect = default(ExtRectF);
            int rectIndex = -1;

            for (int i = 0; i < fPages.Count && page == null; i++) {
                AlbumPage candidate = fPages[i];
                for (int j = 0; j < candidate.FreeRects.Count; j++) {
                    ExtRectF freeRect = candidate.FreeRects[j];
                    if (freeRect.GetWidth() >= fragWidth && freeRect.GetHeight() >= fragHeight) {
                        page = candidate;
                        rect = freeRect;
                        rectIndex = j;
                        break;
                    }
                }
            }

            if (page == null) {
                // a new page with one full free area
                page = new AlbumPage();
                fPages.Add(page);
                rect = ExtRectF.CreateBounds(0f, 0f, fPageSize.GetWidth(), fPageSize.GetHeight());
                rectIndex = 0;
                page.FreeRects.Add(rect);
            }

            float px = rect.Left;
            float py = rect.Top;

            if (IrregularFragmentPlacement) {
                // the "old photo album" placement: when the fragment fills its slot so
                // densely that the leftover of the slot cannot host even a minimal
                // fragment, center the fragment in that dimension - the leftover is
                // spread evenly and stays the white space of the page
                float slackW = rect.GetWidth() - fragWidth;
                float slackH = rect.GetHeight() - fragHeight;

                if (slackW < minFragWidth) {
                    px += slackW / 2f;
                }
                if (slackH < minFragHeight) {
                    py += slackH / 2f;
                }
            }

            var place = ExtRectF.CreateBounds(px, py, fragWidth, fragHeight);
            SplitFreeRect(page, rectIndex, rect, px, py, fragWidth, fragHeight, minFragWidth, minFragHeight);
            page.Fragments.Add(new PlacedFragment(fragment, place));
        }

        private static void SplitFreeRect(AlbumPage page, int index, ExtRectF rect,
            float px, float py, float fragWidth, float fragHeight, int minFragWidth, int minFragHeight)
        {
            page.FreeRects.RemoveAt(index);

            float rectWidth = rect.GetWidth();
            float rectHeight = rect.GetHeight();
            float rectRight = rect.Left + rectWidth;
            float rectBottom = rect.Top + rectHeight;
            float restWidth = rectRight - (px + fragWidth);
            float restHeight = rectBottom - (py + fragHeight);

            if (fragHeight <= rectHeight / 2f) {
                // a wide low fragment: the remaining space below spans the full width of the page
                if (restHeight > 0 && (!IrregularFragmentPlacement || restHeight >= minFragHeight)) {
                    page.FreeRects.Add(ExtRectF.CreateBounds(rect.Left, py + fragHeight, rectWidth, restHeight));
                }
                if (restWidth > 0 && (!IrregularFragmentPlacement || restWidth >= minFragWidth)) {
                    page.FreeRects.Add(ExtRectF.CreateBounds(px + fragWidth, rect.Top, restWidth, fragHeight));
                }
            } else {
                // a tall narrow fragment: the remaining space to the right spans the full height of the page
                if (restWidth > 0 && (!IrregularFragmentPlacement || restWidth >= minFragWidth)) {
                    page.FreeRects.Add(ExtRectF.CreateBounds(px + fragWidth, rect.Top, restWidth, rectHeight));
                }
                if (restHeight > 0 && (!IrregularFragmentPlacement || restHeight >= minFragHeight)) {
                    page.FreeRects.Add(ExtRectF.CreateBounds(rect.Left, py + fragHeight, fragWidth, restHeight));
                }
            }
        }

        private void WritePages(ITreeChart treeBox)
        {
            // restore the page renderer after the rendering of fragments
            treeBox.SetRenderer(fRenderer);

            for (int i = 0; i < fPages.Count; i++) {
                AlbumPage page = fPages[i];
                fWriter.NewPage();

                for (int j = 0; j < page.Fragments.Count; j++) {
                    PlacedFragment placed = page.Fragments[j];
                    FragmentInfo fragment = placed.Fragment;
                    float px = placed.Place.Left;
                    float py = placed.Place.Top;

                    fRenderer.DrawTemplate(fragment.Template, px, py, fragment.Size.Width, fragment.Size.Height);

                    for (int k = 0; k < fragment.Anchors.Count; k++) {
                        LabelDraw anchor = fragment.Anchors[k];
                        fRenderer.DrawAnchor(anchor.Text, anchor.Anchor, anchor.Font, null, px + anchor.X, py + anchor.Y);
                    }

                    for (int k = 0; k < fragment.Links.Count; k++) {
                        LabelDraw link = fragment.Links[k];
                        fRenderer.DrawHyperlink(link.Text, link.Anchor, link.Font, null, px + link.X, py + link.Y);
                    }
                }
            }
        }

        private bool CheckQueue(GDMIndividualRecord iRec, TreeChartKind treeKind)
        {
            if (!fProcessed.Contains(iRec.XRef)) {
                fIndiQueue.Enqueue(new IndiObj(iRec, treeKind));
                return true;
            }
            return false;
        }

        private bool IsPatriarchsDescendant(GDMIndividualRecord iRec, GDMIndividualRecord currentPatriarch)
        {
            bool result = false;

            for (int i = 0, num = fPatList.Count; i < num; i++) {
                var patriarch = fPatList[i].IRec;

                if ((patriarch != currentPatriarch) && TreeTools.PL_SearchAnc(fTree, iRec, patriarch, true)) {
                    result = true;
                    break;
                }
            }

            return result;
        }

        private static int PatriarchsCompare(PatriarchObj item1, PatriarchObj item2)
        {
            return item2.DescendantsCount - item1.DescendantsCount;
        }
    }
}
