/*
 *  "Word Cloud (Tag Cloud)".
 *  Copyright (C) 2011 by George Mamaladze.
 *  http://sourcecodecloud.codeplex.com/
 *  https://www.codeproject.com/Articles/224231/Word-Cloud-Tag-Cloud-Generator-Control-for-NET-Win
 *
 *  This licensed under The Code Project Open License (CPOL).
 *
 *  Adapted for the GEDKeeper project by Sergey V. Zhdanovskih in September 2017.
 */

using System;
using System.Collections.Generic;
using System.Linq;
using BSLib;

namespace GKWordsCloudPlugin.WordsCloud
{
    /// <summary>
    ///   Placement of a cloud item: the item itself with the geometry resolved by the model.
    /// </summary>
    public sealed class CloudPlacement<T> : IQuadObject where T : class
    {
        public T Item { get; private set; }
        public ExtRectF Rectangle { get; internal set; }
        public bool IsExposed { get; internal set; }

        internal CloudPlacement(T item)
        {
            Item = item;
            Rectangle = ExtRectF.Empty;
            IsExposed = false;
        }
    }

    /// <summary>
    ///   Rendering seam of the cloud: weight and size procurement for arbitrary items
    ///   and their drawing. Provided by the top-level component (viewer); an item which
    ///   does not carry its own size gets it from <see cref="Measure" />.
    /// </summary>
    public interface ICloudRenderer<T> where T : class
    {
        int GetWeight(T item);
        ExtSizeF Measure(T item);
        void Draw(CloudPlacement<T> placement, bool highlight);
    }

    /// <summary>
    ///   The cloud engine: places weighted items of arbitrary type without overlaps,
    ///   radially from the center, heavier items first.
    /// </summary>
    public class CloudModel<T> where T : class
    {
        private readonly List<T> fItems;
        private readonly List<CloudPlacement<T>> fPlacements;
        private readonly ICloudRenderer<T> fRenderer;

        private ExtPointF fCenter;
        private QuadTree<CloudPlacement<T>> fQuadTree;
        private ExtRectF fSurface;
        private int fMaxItemWeight;
        private int fMinItemWeight;
        private bool fHasWeights;
        private bool fArranged;

        public CloudPlacement<T> ItemUnderMouse { get; set; }
        public int MaxItemWeight { get { return fMaxItemWeight; } }
        public int MinItemWeight { get { return fMinItemWeight; } }
        public IList<CloudPlacement<T>> Placements { get { return fPlacements; } }


        public CloudModel(ICloudRenderer<T> renderer)
        {
            fRenderer = renderer;

            fItems = new List<T>();
            fPlacements = new List<CloudPlacement<T>>();

            fMaxItemWeight = 0;
            fMinItemWeight = 0;
        }

        public float NormalizeWeight(int weight)
        {
            if (!fHasWeights) return 0.0f;

            int range = fMaxItemWeight - fMinItemWeight;
            return (range == 0) ? 0.0f : (float)(weight - fMinItemWeight) / range;
        }

        public void Render(ExtRectF area)
        {
            var placementsToRedraw = GetItemsInArea(area);
            foreach (CloudPlacement<T> placement in placementsToRedraw) {
                if (placement.IsExposed) {
                    fRenderer.Draw(placement, (ItemUnderMouse == placement));
                }
            }
        }

        /// <summary>
        ///   Sets the whole batch of items. The model orders them by weight descending
        ///   (stable: equal weights keep input order), so the caller does not need to sort.
        /// </summary>
        public void SetItems(IEnumerable<T> items)
        {
            if (items == null)
                throw new ArgumentNullException(nameof(items));

            fItems.Clear();
            fItems.AddRange(items.OrderByDescending(rdr => fRenderer.GetWeight(rdr)));

            ResetWeightRange();
            foreach (T item in fItems) {
                IncludeWeight(item);
            }
        }

        /// <summary>
        ///   Places one more item incrementally; heavier-first ordering is the caller's
        ///   duty in this mode. Returns true when the item got a free place.
        /// </summary>
        public bool AddItem(T item)
        {
            if (item == null)
                throw new ArgumentNullException(nameof(item));

            fItems.Add(item);
            IncludeWeight(item);

            return fArranged && TryPlace(item);
        }

        public void Arrange(float sizeWidth, float sizeHeight)
        {
            fSurface = new ExtRectF(0, 0, sizeWidth, sizeHeight);
            fQuadTree = new QuadTree<CloudPlacement<T>>(fSurface);
            fCenter = new ExtPointF(fSurface.Left + sizeWidth / 2, fSurface.Top + sizeHeight / 2);

            fPlacements.Clear();
            ItemUnderMouse = null;
            fArranged = true;

            int count = fItems.Count;
            for (int i = 0; i < count; i++) {
                TryPlace(fItems[i]);
            }
        }

        public IEnumerable<CloudPlacement<T>> GetItemsInArea(ExtRectF area)
        {
            return (fQuadTree == null) ? Enumerable.Empty<CloudPlacement<T>>() : fQuadTree.Query(area);
        }

        public CloudPlacement<T> GetItemAtLocation(int locX, int locY)
        {
            var area = new ExtRectF(locX, locY, 0, 0);
            return GetItemsInArea(area).FirstOrDefault();
        }

        private void ResetWeightRange()
        {
            fHasWeights = false;
            fMaxItemWeight = 0;
            fMinItemWeight = 0;
        }

        private void IncludeWeight(T item)
        {
            int weight = fRenderer.GetWeight(item);

            if (!fHasWeights) {
                fMaxItemWeight = weight;
                fMinItemWeight = weight;
                fHasWeights = true;
            } else {
                if (weight > fMaxItemWeight) fMaxItemWeight = weight;
                if (weight < fMinItemWeight) fMinItemWeight = weight;
            }
        }

        private bool TryPlace(T item)
        {
            var size = fRenderer.Measure(item);
            var placement = new CloudPlacement<T>(item);
            fPlacements.Add(placement);

            ExtRectF freeRectangle;
            if (TryFindFreeRectangle(size, out freeRectangle)) {
                placement.Rectangle = freeRectangle;
                placement.IsExposed = true;
                fQuadTree.Insert(placement);
                return true;
            }

            return false;
        }

        private bool IsInsideSurface(ExtRectF target)
        {
            return target.Left >= fSurface.Left && target.Top >= fSurface.Top && target.Bottom <= fSurface.Bottom && target.Right <= fSurface.Right;
        }

        public bool TryFindFreeRectangle(ExtSizeF size, out ExtRectF foundRectangle)
        {
            foundRectangle = ExtRectF.Empty;
            double alpha = GetStartPseudoAngle(size);
            const double stepAlpha = Math.PI / 60;

            const double pointsOnSpital = 500;

            for (int pointIndex = 0; pointIndex < pointsOnSpital; pointIndex++) {
                double dX = pointIndex / pointsOnSpital * Math.Sin(alpha) * fCenter.X;
                double dY = pointIndex / pointsOnSpital * Math.Cos(alpha) * fCenter.Y;
                foundRectangle = new ExtRectF((float)(fCenter.X + dX) - size.Width / 2.0f, (float)(fCenter.Y + dY) - size.Height / 2.0f, size.Width, size.Height);

                alpha += stepAlpha;
                if (!IsInsideSurface(foundRectangle)) {
                    return false;
                }

                if (!fQuadTree.HasContent(foundRectangle)) {
                    return true;
                }
            }

            return false;
        }

        private static float GetStartPseudoAngle(ExtSizeF size)
        {
            return size.Height * size.Width;
        }
    }
}
