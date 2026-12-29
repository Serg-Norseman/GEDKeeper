/*
 *  GEDKeeper, the personal genealogical database editor.
 *  Copyright (C) 2009-2026 by Sergey V. Zhdanovskih.
 *
 *  Licensed under the GNU General Public License (GPL) v3.
 *  See LICENSE file in the project root for full license information.
 */

/*
 * Tests of the orthogonal line router (LineRouter): the routes must not
 * cross the obstacle cards, the penalty of the crossings of the regular
 * diagram lines must dominate over the detour length, and the arrangement
 * must be deterministic.
 */

using System.Collections.Generic;
using BSLib;
using NUnit.Framework;

namespace GKCore.Charts
{
    [TestFixture]
    public class LineRouterTests
    {
        private static List<ExtRect> CreateObstacles()
        {
            var result = new List<ExtRect>();
            // the main card (100,40)-(200,120); the cards-blockers pinch the
            // start corner and the vertical approaches of the destination, so
            // only the detour corridors y = 30 (above) and y = 130 (below) remain
            result.Add(ExtRect.CreateBounds(-40, 0, 40, 200));  // (-40,0)-(0,200)
            result.Add(ExtRect.CreateBounds(100, 40, 100, 80)); // (100,40)-(200,120)
            result.Add(ExtRect.CreateBounds(270, 40, 20, 50));  // (270,40)-(290,90)
            return result;
        }

        private static List<LineHandle> CreateBottomLine()
        {
            // the regular diagram line along the lower detour corridor:
            // ExtRect bounds are inclusive, so the card (100,40,100,80) has
            // the bottom of 119 and the lower corridor lies at y = 129
            var result = new List<LineHandle>();
            result.Add(new LineHandle(0, 129, 300, 129));
            return result;
        }

        private static void AssertNoCardCrossing(List<ExtPoint> path, List<ExtRect> obstacles)
        {
            Assert.IsNotNull(path);
            Assert.GreaterOrEqual(path.Count, 2);
            for (int i = 1; i < path.Count; i++) {
                for (int k = 0; k < obstacles.Count; k++) {
                    Assert.IsFalse(LineRouter.IsLineIntersectingRect(path[i - 1], path[i], obstacles[k]),
                        string.Format("segment {0} crosses the obstacle card {1}", i - 1, k));
                }
            }
        }

        private static bool HasHorizontalCorridor(List<ExtPoint> path, int y)
        {
            foreach (var pt in path) {
                if (pt.Y == y) return true;
            }
            return false;
        }

        [Test]
        public void Test_RouteAvoidsObstacleCards()
        {
            var obstacles = new List<ExtRect>();
            obstacles.Add(ExtRect.CreateBounds(80, 20, 40, 60)); // the card (80,20)-(120,80)
            var router = new LineRouter(obstacles, new List<LineHandle>());

            var path = router.Route(new ExtPoint(0, 50), new ExtPoint(200, 50));
            AssertNoCardCrossing(path, obstacles);
        }

        [Test]
        public void Test_CrossingPenaltyDominates()
        {
            // two detours of the card: the upper corridor (y = 30) is longer
            // but free; the lower corridor (y = 130) is shorter but overlaps
            // the regular diagram line along it
            var obstacles = CreateObstacles();
            var lines = CreateBottomLine();

            var router = new LineRouter(obstacles, lines);
            var path = router.Route(new ExtPoint(0, 100), new ExtPoint(280, 100));
            AssertNoCardCrossing(path, obstacles);
            Assert.IsTrue(HasHorizontalCorridor(path, 30),
                "with the default penalties the route must use the free upper corridor");

            // with a negligible crossing penalty, the shorter lower corridor wins
            var router2 = new LineRouter(obstacles, lines);
            router2.CrossingPenalty = 10f;
            var path2 = router2.Route(new ExtPoint(0, 100), new ExtPoint(280, 100));
            AssertNoCardCrossing(path2, obstacles);
            Assert.IsTrue(HasHorizontalCorridor(path2, 129),
                "with a negligible crossing penalty the route must use the shorter lower corridor");
        }

        [Test]
        public void Test_DeterministicArrangement()
        {
            var obstacles = CreateObstacles();
            var lines = CreateBottomLine();

            var router1 = new LineRouter(obstacles, lines);
            var path1 = router1.Route(new ExtPoint(0, 100), new ExtPoint(300, 100));

            var router2 = new LineRouter(obstacles, lines);
            var path2 = router2.Route(new ExtPoint(0, 100), new ExtPoint(300, 100));

            Assert.AreEqual(path1.Count, path2.Count);
            for (int i = 0; i < path1.Count; i++) {
                Assert.AreEqual(path1[i].X, path2[i].X, "x of point " + i);
                Assert.AreEqual(path1[i].Y, path2[i].Y, "y of point " + i);
            }
        }

        [Test]
        public void Test_EndpointInsideCardNoPath()
        {
            var obstacles = new List<ExtRect>();
            obstacles.Add(ExtRect.CreateBounds(150, 50, 100, 100)); // the card (150,50)-(250,150)
            var router = new LineRouter(obstacles, new List<LineHandle>());

            var path = router.Route(new ExtPoint(0, 100), new ExtPoint(200, 100));
            Assert.IsTrue((path == null || path.Count == 0),
                "no route can come to the endpoint placed inside the card");
        }
    }
}
