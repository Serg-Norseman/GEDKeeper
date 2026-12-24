/*
 *  GEDKeeper, the personal genealogical database editor.
 *  Copyright (C) 2009-2026 by Sergey V. Zhdanovskih.
 *
 *  Licensed under the GNU General Public License (GPL) v3.
 *  See LICENSE file in the project root for full license information.
 */

using System;
using System.IO;
using System.Text;

namespace GKCore.Utilities
{
    public static class AtomicFile
    {
        /// <summary>
        /// Safely writes data to a file via a temporary file followed by an atomic replacement.
        /// </summary>
        /// <param name="fileName">The target file path.</param>
        /// <param name="writeAction">The delegate that performs the writing to the stream.</param>
        public static void WriteToStream(string fileName, Action<Stream> writeAction)
        {
            WriteToStream(fileName, writeAction, null);
        }

        /// <summary>
        /// Safely writes data to a file via a temporary file followed by an atomic replacement.
        /// When <paramref name="backupFileName"/> is specified, the previous content of the target
        /// file is atomically moved into it by the same <c>File.Replace</c> call: at any moment
        /// either the old file or the new one exists in full, never a truncated fragment.
        /// </summary>
        /// <param name="fileName">The target file path.</param>
        /// <param name="writeAction">The delegate that performs the writing to the stream.</param>
        /// <param name="backupFileName">Optional path to receive the previous content of the target file.</param>
        public static void WriteToStream(string fileName, Action<Stream> writeAction, string backupFileName)
        {
            if (string.IsNullOrWhiteSpace(fileName))
                throw new ArgumentException("File name cannot be empty.", nameof(fileName));
            if (writeAction == null)
                throw new ArgumentNullException(nameof(writeAction));

            string directory = Path.GetDirectoryName(Path.GetFullPath(fileName));
            if (!string.IsNullOrEmpty(directory) && !Directory.Exists(directory)) {
                Directory.CreateDirectory(directory);
            }

            // A unique .tmp name prevents collisions during concurrent writes from multiple threads
            string tmpFileName = $"{fileName}.{Guid.NewGuid():N}.tmp";

            try {
                using (var fs = new FileStream(tmpFileName, FileMode.CreateNew, FileAccess.Write, FileShare.None)) {
                    writeAction(fs);
                    // Flush OS buffers to the physical disk before replacing the target file
                    fs.Flush(flushToDisk: true);
                }

                if (File.Exists(fileName)) {
                    File.Replace(tmpFileName, fileName, backupFileName);
                } else {
                    if (!string.IsNullOrEmpty(backupFileName) && File.Exists(backupFileName)) {
                        // stale backup from a previous state without the target file
                        File.Delete(backupFileName);
                    }
                    File.Move(tmpFileName, fileName);
                }
            } catch {
                // Clean up leftover files if writing or replacement fails
                CleanupTempFile(tmpFileName);
                throw;
            }
        }

        /// <summary>
        /// Safely writes data to a file via a temporary file followed by an atomic replacement.
        /// A convenient wrapper for writing text via StreamWriter.
        /// </summary>
        public static void WriteToWriter(string fileName, Action<StreamWriter> writeAction, Encoding encoding = null)
        {
            encoding = encoding ?? new UTF8Encoding(encoderShouldEmitUTF8Identifier: false);

            WriteToStream(fileName, stream =>
            {
                using (var writer = new StreamWriter(stream, encoding, bufferSize: 1024, leaveOpen: true)) {
                    writeAction(writer);
                    writer.Flush();
                }
            });
        }

        /// <summary>
        /// Safely writes data to a file via a temporary file followed by an atomic replacement.
        /// A convenient wrapper for writing a ready-made string.
        /// </summary>
        public static void WriteText(string fileName, string content, Encoding encoding = null)
        {
            WriteToWriter(fileName, writer => writer.Write(content), encoding);
        }

        private static void CleanupTempFile(string tmpFileName)
        {
            try {
                if (File.Exists(tmpFileName))
                    File.Delete(tmpFileName);
            } catch {
                // Ignore cleanup errors to avoid masking the original exception
            }
        }
    }
}
