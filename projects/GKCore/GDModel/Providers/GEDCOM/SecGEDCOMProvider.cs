/*
 *  GEDKeeper, the personal genealogical database editor.
 *  Copyright (C) 2009-2026 by Sergey V. Zhdanovskih, Alex Zaytsev.
 *
 *  Licensed under the GNU General Public License (GPL) v3.
 *  See LICENSE file in the project root for full license information.
 */

using System;
using System.IO;
using System.Security.Cryptography;
using System.Text;
using GKCore.Locales;
using GKCore.Utilities;

namespace GDModel.Providers.GEDCOM
{
    public class SecGEDCOMProvider : GEDCOMProvider
    {
        private const string GEDSEC_HEADER = "GEDSECAA";
        private const byte GS_MAJOR_VER = 1;
        private const byte GS_MINOR_VER = 3;

        private readonly string fPassword;

        public SecGEDCOMProvider(GDMTree tree, string password)
            : base(tree)
        {
            fPassword = password;
        }

        public SecGEDCOMProvider(GDMTree tree, string password, bool keepRichNames, bool strict)
            : base(tree, keepRichNames, strict)
        {
            fPassword = password;
        }

        public override void SaveToFile(string fileName, GEDCOMCharacterSet charSet, string backupFileName = null)
        {
            // Attention: processing of Header moved to BaseContext!
            AtomicFile.WriteToStream(fileName, delegate(Stream fileStream) {
                var gsHeader = Encoding.ASCII.GetBytes(GEDSEC_HEADER);
                gsHeader[6] = GS_MAJOR_VER;
                gsHeader[7] = GS_MINOR_VER;
                fileStream.Write(gsHeader, 0, 8);

                using (var cryptic = CreateCSP(GS_MAJOR_VER, GS_MINOR_VER))
                // leaveOpen: the outer AtomicFile flushes the file stream itself
                // after the crypto stream has written its final block
                using (CryptoStream crStream = new CryptoStream(fileStream, cryptic.CreateEncryptor(), CryptoStreamMode.Write, true)) {
                    SaveToStreamExt(crStream, charSet);
                    crStream.FlushFinalBlock();
                }
            }, backupFileName);
        }

        public override void LoadFromStream(Stream inputStream, bool charsetDetection = false)
        {
            byte[] gsHeader = new byte[8];
            inputStream.Read(gsHeader, 0, 8);
            byte gsMajVer = gsHeader[6];
            byte gsMinVer = gsHeader[7];
            gsHeader[6] = 65;
            gsHeader[7] = 65;
            var gsh = Encoding.ASCII.GetString(gsHeader);

            if (!string.Equals(gsh, GEDSEC_HEADER)) {
                throw new GDMException(LangMan.LS(LSID.ItsNotGEDSECCompatibleFile));
            }

            if (gsMajVer < GS_MAJOR_VER || gsMinVer < GS_MINOR_VER) {
                // dummy for future
            }

            using (var cryptic = CreateCSP(gsMajVer, gsMinVer)) {
                using (var cryptoStream = new CryptoStream(inputStream, cryptic.CreateDecryptor(), CryptoStreamMode.Read)) {
                    // System.Security.Cryptography.CryptoStream -> CanSeek = false
                    // fileStream.Length is incorrect to use, because it is the length of the already encrypted file, not the original one.
                    // But it is impossible to implement saving the file size, because it is unknown until completion...
                    // or when saving a file to a crypto-stream, then move to the beginning of the file stream and rewrite the header
                    InitProgress(inputStream.Length);
                    base.LoadFromStream(cryptoStream, charsetDetection);
                }
            }
        }

        private SymmetricAlgorithm CreateCSP(byte majorVer, byte minorVer)
        {
            SymmetricAlgorithm result = null;

            int blockSize;
#if NETCOREAPP
            blockSize = 128; // .net6: BlockSize must be 128 in this implementation.
#else
            blockSize = (minorVer == 2) ? 256 : 128;
#endif

            if (majorVer >= 1) {
                byte[] pwd = Encoding.Unicode.GetBytes(fPassword);

                switch (minorVer) {
                    case 1: {
                            byte[] salt = SCCrypt.CreateRandomSalt(7);
                            result = DES.Create();
                            var pdb = new PasswordDeriveBytes(pwd, salt);
                            try {
                                result.Key = pdb.CryptDeriveKey("DES", "SHA1", result.KeySize, result.IV);
                                SCCrypt.ClearBytes(salt);
                            } finally {
                                var pdbDisp = pdb as IDisposable;
                                if (pdbDisp != null) pdbDisp.Dispose();
                            }
                        }
                        break;

                    case 2:
                    case 3: {
                            var keyBytes = new byte[blockSize / 8];
                            Array.Copy(pwd, keyBytes, Math.Min(keyBytes.Length, pwd.Length));
                            result = CreateRijndael(blockSize);
                            result.KeySize = blockSize;
                            result.BlockSize = blockSize;
                            result.Key = keyBytes;
                            result.IV = keyBytes;
                            result.Padding = PaddingMode.PKCS7;
                            result.Mode = CipherMode.CBC;
                        }
                        break;
                }

                SCCrypt.ClearBytes(pwd);
            }

            return result;
        }

        // Rijndael with a 128-bit block is byte-for-byte AES, so Aes.Create()
        // keeps the same ciphertext and decryption path on all target
        // frameworks (including files produced by previous releases).
        // The 256-bit block of the legacy minorVer 2 format is not
        // AES-compatible; it is only supported on the legacy framework.
        private static SymmetricAlgorithm CreateRijndael(int blockSize)
        {
#if NETCOREAPP
            return Aes.Create();
#else
            if (blockSize == 256) {
                return new RijndaelManaged();
            }
            return Aes.Create();
#endif
        }
    }
}
