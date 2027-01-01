/*
 *  GEDKeeper, the personal genealogical database editor.
 *  Copyright (C) 2009-2026 by Sergey V. Zhdanovskih.
 *
 *  Licensed under the GNU General Public License (GPL) v3.
 *  See LICENSE file in the project root for full license information.
 */

/*
 * Tests of the generalized cloud model (BSLib.DataViz.WordCloud): weighted items
 * of an arbitrary type are placed radially without overlaps, heavier first;
 * the arrangement is deterministic and incremental adding matches the batch one.
 */

using System;
using System.Collections.Generic;
using BSLib;
using NUnit.Framework;

namespace BSLib.DataViz.WordCloud
{
    public sealed class TestCloudItem
    {
        public readonly string Caption;
        public readonly int Weight;

        public TestCloudItem(string caption, int weight)
        {
            Caption = caption;
            Weight = weight;
        }
    }

    public sealed class TestCloudRenderer : ICloudRenderer<TestCloudItem>
    {
        public int GetWeight(TestCloudItem item)
        {
            return item.Weight;
        }

        public ExtSizeF Measure(TestCloudItem item)
        {
            return new ExtSizeF(20 + item.Weight, 10 + item.Weight / 2);
        }

        public void Draw(CloudPlacement<TestCloudItem> placement, bool highlight)
        {
        }
    }

    [TestFixture]
    public class WordsCloudModelTests
    {
        private static List<TestCloudItem> CreateItems()
        {
            var result = new List<TestCloudItem>();
            result.Add(new TestCloudItem("e", 10));
            result.Add(new TestCloudItem("a", 50));
            result.Add(new TestCloudItem("c", 30));
            result.Add(new TestCloudItem("b", 40));
            result.Add(new TestCloudItem("d", 20));
            return result;
        }

        private static List<TestCloudItem> CreateItemsOrderedByWeightDesc()
        {
            var result = new List<TestCloudItem>();
            result.Add(new TestCloudItem("a", 50));
            result.Add(new TestCloudItem("b", 40));
            result.Add(new TestCloudItem("c", 30));
            result.Add(new TestCloudItem("d", 20));
            result.Add(new TestCloudItem("e", 10));
            return result;
        }

        private static bool SameRect(CloudPlacement<TestCloudItem> p1, CloudPlacement<TestCloudItem> p2)
        {
            const float eps = 0.001f;
            return Math.Abs(p1.Rectangle.Left - p2.Rectangle.Left) < eps
                && Math.Abs(p1.Rectangle.Top - p2.Rectangle.Top) < eps
                && Math.Abs(p1.Rectangle.Width - p2.Rectangle.Width) < eps
                && Math.Abs(p1.Rectangle.Height - p2.Rectangle.Height) < eps;
        }

        [Test]
        public void Test_ItemsOrderedByWeightDesc()
        {
            var model = new CloudModel<TestCloudItem>(new TestCloudRenderer());
            model.SetItems(CreateItems());
            model.Arrange(400, 300);

            var placements = model.Placements;
            Assert.AreEqual(5, placements.Count);
            Assert.AreEqual(50, model.MaxItemWeight);
            Assert.AreEqual(10, model.MinItemWeight);
            // heavier items are placed first, closer to the center
            Assert.AreEqual(50, placements[0].Item.Weight);
            Assert.AreEqual(40, placements[1].Item.Weight);
            Assert.AreEqual(30, placements[2].Item.Weight);
            Assert.AreEqual(20, placements[3].Item.Weight);
            Assert.AreEqual(10, placements[4].Item.Weight);
            foreach (var placement in placements) {
                Assert.IsTrue(placement.IsExposed);
            }
        }

        [Test]
        public void Test_PlacedItemsDoNotOverlap()
        {
            var model = new CloudModel<TestCloudItem>(new TestCloudRenderer());
            var items = new List<TestCloudItem>();
            for (int i = 1; i <= 30; i++) {
                items.Add(new TestCloudItem("item" + i, i * 3));
            }
            model.SetItems(items);
            model.Arrange(800, 600);

            var exposed = new List<CloudPlacement<TestCloudItem>>();
            foreach (var placement in model.Placements) {
                if (placement.IsExposed) exposed.Add(placement);
            }
            Assert.AreEqual(30, exposed.Count, "all items should be placed on the ample surface");

            for (int i = 0; i < exposed.Count; i++) {
                for (int j = i + 1; j < exposed.Count; j++) {
                    Assert.IsFalse(exposed[i].Rectangle.IntersectsWith(exposed[j].Rectangle),
                        string.Format("placements {0} and {1} overlap", i, j));
                }
            }
        }

        [Test]
        public void Test_DeterministicArrangement()
        {
            var model1 = new CloudModel<TestCloudItem>(new TestCloudRenderer());
            model1.SetItems(CreateItems());
            model1.Arrange(400, 300);

            var model2 = new CloudModel<TestCloudItem>(new TestCloudRenderer());
            model2.SetItems(CreateItems());
            model2.Arrange(400, 300);

            var p1 = model1.Placements;
            var p2 = model2.Placements;
            Assert.AreEqual(p1.Count, p2.Count);
            for (int i = 0; i < p1.Count; i++) {
                Assert.AreEqual(p1[i].Item.Caption, p2[i].Item.Caption);
                Assert.IsTrue(SameRect(p1[i], p2[i]), "arrangement must be deterministic");
            }
        }

        [Test]
        public void Test_IncrementalAddMatchesBatch()
        {
            var batch = new CloudModel<TestCloudItem>(new TestCloudRenderer());
            batch.SetItems(CreateItems());
            batch.Arrange(400, 300);

            var incremental = new CloudModel<TestCloudItem>(new TestCloudRenderer());
            incremental.Arrange(400, 300);
            foreach (TestCloudItem item in CreateItemsOrderedByWeightDesc()) {
                incremental.AddItem(item);
            }

            var p1 = batch.Placements;
            var p2 = incremental.Placements;
            Assert.AreEqual(p1.Count, p2.Count);
            for (int i = 0; i < p1.Count; i++) {
                Assert.AreEqual(p1[i].Item.Caption, p2[i].Item.Caption);
                Assert.IsTrue(SameRect(p1[i], p2[i]), "incremental placement must match the batch one");
            }
        }

        [Test]
        public void Test_OverflowSurfaceKeepsUnplacedItems()
        {
            var model = new CloudModel<TestCloudItem>(new TestCloudRenderer());
            var items = new List<TestCloudItem>();
            for (int i = 0; i < 10; i++) {
                items.Add(new TestCloudItem("big" + i, 100));
            }
            model.SetItems(items);
            model.Arrange(200, 100);

            int exposed = 0;
            foreach (var placement in model.Placements) {
                if (placement.IsExposed) exposed++;
            }
            Assert.AreEqual(10, model.Placements.Count);
            Assert.IsTrue(exposed > 0, "some items must be placed");
            Assert.IsTrue(exposed < 10, "not all oversized items can fit the small surface");
        }

        [Test]
        public void Test_UnboundedArrangementNoOverlaps()
        {
            var model = new CloudModel<TestCloudItem>(new TestCloudRenderer());
            var items = new List<TestCloudItem>();
            for (int i = 1; i <= 30; i++) {
                items.Add(new TestCloudItem("item" + i, i * 3));
            }
            model.SetItems(items);
            model.Arrange();

            var exposed = new List<CloudPlacement<TestCloudItem>>();
            foreach (var placement in model.Placements) {
                if (placement.IsExposed) exposed.Add(placement);
            }
            Assert.AreEqual(30, exposed.Count, "all items should be placed on the unbounded surface");

            for (int i = 0; i < exposed.Count; i++) {
                for (int j = i + 1; j < exposed.Count; j++) {
                    Assert.IsFalse(exposed[i].Rectangle.IntersectsWith(exposed[j].Rectangle),
                        string.Format("placements {0} and {1} overlap", i, j));
                }
            }
        }

        [Test]
        public void Test_UnboundedReserveAreaAvoided()
        {
            var model = new CloudModel<TestCloudItem>(new TestCloudRenderer());
            var obstacle = new ExtRectF(-100, -50, 200, 100);
            model.ReserveArea(obstacle);

            var items = new List<TestCloudItem>();
            for (int i = 1; i <= 20; i++) {
                items.Add(new TestCloudItem("item" + i, i * 4));
            }
            model.SetItems(items);
            model.Arrange();

            Assert.AreEqual(20, model.Placements.Count);
            foreach (var placement in model.Placements) {
                Assert.IsTrue(placement.IsExposed, "every item should be placed on the unbounded surface");
                Assert.IsFalse(placement.Rectangle.IntersectsWith(obstacle),
                    string.Format("placement of '{0}' overlaps the reserved area", placement.Item.Caption));
            }
        }

        [Test]
        public void Test_UnboundedDeterministicArrangement()
        {
            var items = new List<TestCloudItem>();
            for (int i = 1; i <= 15; i++) {
                items.Add(new TestCloudItem("item" + i, i * 3));
            }

            var model1 = new CloudModel<TestCloudItem>(new TestCloudRenderer());
            model1.ReserveArea(new ExtRectF(-50, -50, 100, 100));
            model1.SetItems(items);
            model1.Arrange();

            var model2 = new CloudModel<TestCloudItem>(new TestCloudRenderer());
            model2.ReserveArea(new ExtRectF(-50, -50, 100, 100));
            model2.SetItems(items);
            model2.Arrange();

            var p1 = model1.Placements;
            var p2 = model2.Placements;
            Assert.AreEqual(p1.Count, p2.Count);
            for (int i = 0; i < p1.Count; i++) {
                Assert.AreEqual(p1[i].Item.Caption, p2[i].Item.Caption);
                Assert.IsTrue(SameRect(p1[i], p2[i]), "unbounded arrangement must be deterministic");
            }
        }

        [Test]
        public void Test_NormalizeWeight()
        {
            var model = new CloudModel<TestCloudItem>(new TestCloudRenderer());
            model.SetItems(CreateItems());
            model.Arrange(400, 300);

            Assert.AreEqual(1.0f, model.NormalizeWeight(50), 0.001f);
            Assert.AreEqual(0.5f, model.NormalizeWeight(30), 0.001f);
            Assert.AreEqual(0.0f, model.NormalizeWeight(10), 0.001f);

            float prev = -1.0f;
            for (int weight = 10; weight <= 50; weight += 5) {
                float norm = model.NormalizeWeight(weight);
                Assert.IsTrue(norm >= prev, "normalization must be monotonic");
                prev = norm;
            }
        }

        [Test]
        public void Test_EmptyModelNormalization()
        {
            var model = new CloudModel<TestCloudItem>(new TestCloudRenderer());
            model.Arrange(400, 300);

            Assert.AreEqual(0, model.Placements.Count);
            Assert.AreEqual(0.0f, model.NormalizeWeight(25), 0.001f);
        }
    }
}
