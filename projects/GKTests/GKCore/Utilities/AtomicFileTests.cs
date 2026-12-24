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
    public class AtomicFileTests
    {
        [Test]
        public void Test_WriteNoTarget()
        {
            string target = TestUtils.GetTempFilePath("test_atomic1.dat", out _);

            try {
                AtomicFile.WriteToStream(target, delegate(Stream fs) {
                    fs.Write(new byte[] { 1, 2, 3 }, 0, 3);
                });

                Assert.AreEqual(new byte[] { 1, 2, 3 }, File.ReadAllBytes(target));
            } finally {
                TestUtils.RemoveTestFile(target);
            }
        }

        [Test]
        public void Test_WriteReplaceExisting()
        {
            string target = TestUtils.GetTempFilePath("test_atomic2.dat", out _);

            try {
                File.WriteAllBytes(target, new byte[] { 9, 9 });

                AtomicFile.WriteToStream(target, delegate(Stream fs) {
                    fs.Write(new byte[] { 1, 2, 3 }, 0, 3);
                });

                Assert.AreEqual(new byte[] { 1, 2, 3 }, File.ReadAllBytes(target));
            } finally {
                TestUtils.RemoveTestFile(target);
            }
        }

        [Test]
        public void Test_WriteWithBackupSlot()
        {
            string target = TestUtils.GetTempFilePath("test_atomic3.dat", out _);
            string backup = target + ".bak";

            try {
                File.WriteAllBytes(target, new byte[] { 7, 8 });

                AtomicFile.WriteToStream(target, delegate(Stream fs) {
                    fs.Write(new byte[] { 1, 2, 3 }, 0, 3);
                }, backup);

                // the new content is in the target, the previous content is in the backup slot
                Assert.AreEqual(new byte[] { 1, 2, 3 }, File.ReadAllBytes(target));
                Assert.AreEqual(new byte[] { 7, 8 }, File.ReadAllBytes(backup));
            } finally {
                TestUtils.RemoveTestFile(target);
                TestUtils.RemoveTestFile(backup);
            }
        }

        [Test]
        public void Test_WriteWithBackupNoTarget()
        {
            string target = TestUtils.GetTempFilePath("test_atomic4.dat", out _);
            string backup = target + ".bak";

            try {
                // stale backup without the target file
                File.WriteAllBytes(backup, new byte[] { 5, 5 });

                AtomicFile.WriteToStream(target, delegate(Stream fs) {
                    fs.Write(new byte[] { 1, 2, 3 }, 0, 3);
                }, backup);

                Assert.AreEqual(new byte[] { 1, 2, 3 }, File.ReadAllBytes(target));
                // the stale backup is removed
                Assert.IsFalse(File.Exists(backup));
            } finally {
                TestUtils.RemoveTestFile(target);
                TestUtils.RemoveTestFile(backup);
            }
        }

        [Test]
        public void Test_WriteFailureKeepsTarget()
        {
            string target = TestUtils.GetTempFilePath("test_atomic5.dat", out _);

            try {
                File.WriteAllBytes(target, new byte[] { 4, 5, 6 });

                Assert.Throws<Exception>(delegate {
                    AtomicFile.WriteToStream(target, delegate(Stream fs) {
                        throw new Exception("test failure");
                    });
                });

                // the failed write must not damage the existing target
                Assert.AreEqual(new byte[] { 4, 5, 6 }, File.ReadAllBytes(target));
            } finally {
                TestUtils.RemoveTestFile(target);
            }
        }
    }
}
