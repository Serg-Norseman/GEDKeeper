/*
 *  GEDKeeper, the personal genealogical database editor.
 *  Copyright (C) 2009-2026 by Sergey V. Zhdanovskih.
 *
 *  Licensed under the GNU General Public License (GPL) v3.
 *  See LICENSE file in the project root for full license information.
 */

using System;
using System.IO;
using GKCore.Utilities;
using NUnit.Framework;

namespace GKTests.Utilities
{
    [TestFixture]
    public class BaseFileLockTests
    {
        private static void WriteForeignLock(string baseFileName, string machine, string user, int pid, DateTime refreshed)
        {
            var info = new BaseFileLockInfo() {
                MachineName = machine,
                UserName = user,
                PID = pid,
                OpenedTime = refreshed,
                RefreshedTime = refreshed,
            };

            string content = string.Join(Environment.NewLine, new string[] {
                "GEDKeeper base file lock, v1",
                "machine=" + info.MachineName,
                "user=" + info.UserName,
                "pid=" + info.PID.ToString(),
                "opened=" + info.OpenedTime.ToBinary().ToString(),
                "refreshed=" + info.RefreshedTime.ToBinary().ToString(),
            });
            File.WriteAllText(baseFileName + ".gklock", content);
        }

        private static void WriteOwnDeadLock(string baseFileName)
        {
            // own machine and user, but a PID that cannot identify a live process
            WriteForeignLock(baseFileName, Environment.MachineName, Environment.UserName, -1, DateTime.UtcNow);
        }

        [Test]
        public void Test_AcquireRelease()
        {
            string baseFile = TestUtils.GetTempFilePath("test_lock1.ged", out _);
            string lockFile = baseFile + ".gklock";

            try {
                Assert.IsNull(BaseFileLock.GetActiveLockInfo(baseFile));
                Assert.IsTrue(BaseFileLock.Acquire(baseFile));

                var info = BaseFileLock.GetActiveLockInfo(baseFile);
                Assert.IsNotNull(info);
                Assert.AreEqual(Environment.MachineName, info.MachineName);
                Assert.AreEqual(Environment.UserName, info.UserName);
                Assert.IsTrue(File.Exists(lockFile));

                BaseFileLock.Release(baseFile);
                Assert.IsNull(BaseFileLock.GetActiveLockInfo(baseFile));
                Assert.IsFalse(File.Exists(lockFile));
            } finally {
                TestUtils.RemoveTestFile(lockFile);
            }
        }

        [Test]
        public void Test_ForeignFreshLockIsBusy()
        {
            string baseFile = TestUtils.GetTempFilePath("test_lock2.ged", out _);
            string lockFile = baseFile + ".gklock";

            try {
                WriteForeignLock(baseFile, "OTHER-PC", "someone", 1, DateTime.UtcNow);

                var info = BaseFileLock.GetActiveLockInfo(baseFile);
                Assert.IsNotNull(info);
                Assert.AreEqual("OTHER-PC", info.MachineName);

                Assert.IsFalse(BaseFileLock.Acquire(baseFile));
            } finally {
                TestUtils.RemoveTestFile(lockFile);
            }
        }

        [Test]
        public void Test_ForeignStaleLockIsRecaptured()
        {
            string baseFile = TestUtils.GetTempFilePath("test_lock3.ged", out _);
            string lockFile = baseFile + ".gklock";

            try {
                WriteForeignLock(baseFile, "OTHER-PC", "someone", 1, DateTime.UtcNow.AddMinutes(-10.0));

                Assert.IsNull(BaseFileLock.GetActiveLockInfo(baseFile));
                Assert.IsTrue(BaseFileLock.Acquire(baseFile));

                // the recaptured lock belongs to this process now
                var info = BaseFileLock.GetActiveLockInfo(baseFile);
                Assert.IsNotNull(info);
                Assert.AreEqual(Environment.MachineName, info.MachineName);

                BaseFileLock.Release(baseFile);
            } finally {
                TestUtils.RemoveTestFile(lockFile);
            }
        }

        [Test]
        public void Test_OwnDeadProcessLockIsRecaptured()
        {
            string baseFile = TestUtils.GetTempFilePath("test_lock4.ged", out _);
            string lockFile = baseFile + ".gklock";

            try {
                WriteOwnDeadLock(baseFile);

                Assert.IsNull(BaseFileLock.GetActiveLockInfo(baseFile));
                Assert.IsTrue(BaseFileLock.Acquire(baseFile));

                BaseFileLock.Release(baseFile);
            } finally {
                TestUtils.RemoveTestFile(lockFile);
            }
        }

        [Test]
        public void Test_ReleaseKeepsForeignLock()
        {
            string baseFile = TestUtils.GetTempFilePath("test_lock5.ged", out _);
            string lockFile = baseFile + ".gklock";

            try {
                Assert.IsTrue(BaseFileLock.Acquire(baseFile));

                // simulate the lock being captured by a foreign machine meanwhile
                WriteForeignLock(baseFile, "OTHER-PC", "someone", 1, DateTime.UtcNow);

                BaseFileLock.Release(baseFile);

                // a foreign lock must not be removed by our release
                Assert.IsTrue(File.Exists(lockFile));
            } finally {
                TestUtils.RemoveTestFile(lockFile);
            }
        }
    }
}
