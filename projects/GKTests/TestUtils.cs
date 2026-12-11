/*
 *  GEDKeeper, the personal genealogical database editor.
 *  Copyright (C) 2009-2026 by Sergey V. Zhdanovskih.
 *
 *  Licensed under the GNU General Public License (GPL) v3.
 *  See LICENSE file in the project root for full license information.
 */

using System;
using System.Collections.Generic;
using System.Globalization;
using System.IO;
using System.Reflection;
using GDModel;
using GDModel.Providers.GEDCOM;
using GKCore;
using GKCore.Design;
using GKCore.Design.Views;
using GKCore.Kinships;
using GKCore.Locales;
using GKTests.Stubs;
using NSubstitute;
using NUnit.Framework;

namespace GKTests
{
    public static class TestUtils
    {
        public static void InitGEDCOMProviderTest()
        {
#if NETCOREAPP
            // support for legacy encodings
            System.Text.Encoding.RegisterProvider(System.Text.CodePagesEncodingProvider.Instance);
#endif

            // forced initialization of GEDCOM tag property tables
            GKUtils.InitGEDCOM();

            // checking initialization of GEDCOM tag properties
            var tagProps = GEDCOMTagsTable.GetTagProps("BIRT");
            Assert.IsNotNull(tagProps);
            Assert.AreEqual((int)GEDCOMTagType.BIRT, tagProps.TagId);
        }

        public static void InitUITest()
        {
            InitGEDCOMProviderTest();
            AppHost.TEST_MODE = true;

            // GlobalOptions -> IGraphicsProviderEx
            AppHostStub.ConfigureBootstrap();

            LangMan.DefInit();
            AppHost.EventDefinitions.InitPredefined();
            KinshipsGraph.InitDefaults();

            AppHost.Container.Register<IProgressDialog, ProgressStub>(GKCore.Utilities.LifeCycle.Singleton, true);
            AppHost.Container.Register<IRecordSelectDialog, RecordSelectDialogStub>(GKCore.Utilities.LifeCycle.Singleton, true);
        }

        public static BaseContext CreateContext(IBaseWindow baseWin = null)
        {
            BaseContext context = new BaseContext(baseWin);
            Assert.IsNotNull(context);
            Assert.IsNotNull(context.Tree);
            return context;
        }

        /// <summary>
        /// Generating a basic set of test data.
        /// </summary>
        public static void FillContext(BaseContext context)
        {
            // a null result if the record is not defined
            GDMCustomEvent evt = context.CreateEventEx(null, GEDCOMTagName.BIRT, "xxxxx", "xxxxx");
            Assert.IsNull(evt);

            // first individual (I1)
            GDMIndividualRecord iRec = context.CreatePersonEx("Ivan", "Ivanovich", "Ivanov", GDMSex.svMale, true);
            Assert.IsNotNull(iRec);

            evt = iRec.FindEvent(GEDCOMTagType.BIRT);
            Assert.IsNotNull(evt);
            evt.Date.ParseString("28 DEC 1990"); // birth of i1
            evt.Place.StringValue = "Ivanovo";

            GDMCustomEvent evtd = context.CreateEventEx(iRec, GEDCOMTagName.DEAT, "28 DEC 2010", "Ivanovo");
            Assert.IsNotNull(evtd);

            // second individual, wife (I2)
            GDMIndividualRecord iRec2 = context.CreatePersonEx("Maria", "Petrovna", "Ivanova", GDMSex.svFemale, true);
            evt = iRec2.FindEvent(GEDCOMTagType.BIRT);
            Assert.IsNotNull(evt);
            evt.Date.ParseString("17 MAR 1991"); // birth of i2
            evt.Place.StringValue = "Ivanovo";

            iRec.AddAssociation("spouse", iRec2);

            // third individual, child (I3)
            GDMIndividualRecord iRec3 = context.CreatePersonEx("Anna", "Ivanovna", "Ivanova", GDMSex.svFemale, true);
            evt = iRec3.FindEvent(GEDCOMTagType.BIRT);
            Assert.IsNotNull(evt);
            evt.Date.ParseString("11 FEB 2010");
            evt.Place.StringValue = "Ivanovo";

            // their family
            GDMFamilyRecord famRec = context.Tree.CreateFamily();
            Assert.IsNotNull(famRec);
            famRec.AddSpouse(iRec);
            famRec.AddSpouse(iRec2);
            famRec.AddChild(iRec3);
            // diff of spouses' ages < 3 monthes

            context.CreateEventEx(famRec, GEDCOMTagName.MARR, "01 JAN 2000", "unknown");

            // individual outside the family (I4)
            GDMIndividualRecord iRec4 = context.CreatePersonEx("Alex", "", "Petrov", GDMSex.svMale, true);
            evt = iRec4.FindEvent(GEDCOMTagType.BIRT);
            Assert.IsNotNull(evt);
            evt.Date.ParseString("15 JUN 1989");
            evt.Place.StringValue = "Far Forest";

            evt = context.CreateEventEx(iRec4, GEDCOMTagName.RESI, "12 FEB", "Far Forest");
            Assert.IsNotNull(evt);
            evt.Address.AddWebPage("test 2");
            evt.Address.AddPhoneNumber("test 2");
            evt.Address.AddEmailAddress("test 2");
            evt.Address.AddFaxNumber("test 2");

            // fifth (I5)
            GDMIndividualRecord iRec5 = context.CreatePersonEx("Anna", "", "Jones", GDMSex.svFemale, false);
            Assert.IsNotNull(iRec5);

            // sixth (I6)
            GDMIndividualRecord iRec6 = context.CreatePersonEx("Mary", "", "Jones", GDMSex.svFemale, false);
            Assert.IsNotNull(iRec6);
            evt = context.CreateEventEx(iRec6, GEDCOMTagName.BIRT, "12 FEB 1650", "Far Forest");

            GDMFamilyRecord famRec2 = context.Tree.CreateFamily();
            Assert.IsNotNull(famRec2);
            famRec2.AddSpouse(iRec3);
            //famRec2.AddSpouse(iRec4);
            famRec2.AddChild(iRec5);
            famRec2.AddChild(iRec6);

            // group for tests
            GDMGroupRecord groupRec = context.Tree.CreateGroup();
            groupRec.GroupName = "GroupTest";
            Assert.IsNotNull(groupRec, "group1 != null");
            groupRec.AddMember(iRec);

            // location for tests
            GDMLocationRecord locRec = context.Tree.CreateLocation();
            locRec.LocationName = "Test Location";
            locRec.Map.Lati = 5.11111;
            locRec.Map.Long = 7.99999;
            Assert.IsNotNull(locRec, "locRec != null");

            // repository for tests
            GDMRepositoryRecord repoRec = context.Tree.CreateRepository();
            repoRec.RepositoryName = "Test repository";
            Assert.IsNotNull(repoRec, "repoRec != null");
            repoRec.Address.AddWebPage("test");
            repoRec.Address.AddPhoneNumber("test");
            repoRec.Address.AddEmailAddress("test");
            repoRec.Address.AddFaxNumber("test");

            // research for tests
            GDMResearchRecord resRec = context.Tree.CreateResearch();
            resRec.ResearchName = "Test research";
            Assert.IsNotNull(resRec, "resRec != null");

            // source for tests
            GDMSourceRecord srcRec = context.Tree.CreateSource();
            srcRec.ShortTitle = "Test source";
            Assert.IsNotNull(srcRec, "srcRec != null");
            iRec.AddSource(srcRec, "p1", 0);

            // note for tests
            GDMNoteRecord noteRec = context.Tree.CreateNote();
            noteRec.SetNoteText("Test note");
            Assert.IsNotNull(noteRec, "noteRec != null");
            iRec.AddNote(noteRec);

            // task for tests
            GDMTaskRecord tskRec = context.Tree.CreateTask();
            tskRec.Goal = "Test task";
            Assert.IsNotNull(tskRec, "tskRec != null");

            // media for tests
            GDMMultimediaRecord mediaRec = context.Tree.CreateMultimedia();
            mediaRec.FileReferences.Add(new GDMFileReferenceWithTitle());
            GDMFileReferenceWithTitle fileRef = mediaRec.FileReferences[0];

            fileRef.Title = "Test multimedia";
            fileRef.LinkFile("sample.png");
            Assert.IsNotNull(mediaRec, "mediaRec != null");
            iRec.AddMultimedia(mediaRec);

            // communication for tests
            GDMCommunicationRecord commRec = context.Tree.CreateCommunication();
            commRec.CommName = "Test communication";
            Assert.IsNotNull(commRec, "commRec != null");
        }

        public static GDMDate ParseGDT(string dtx)
        {
            GDMDate result = new GDMDate();
            result.ParseString(dtx);
            return result;
        }

        public static DateTime ParseDT(string dtx)
        {
            return DateTime.ParseExact(dtx, "dd.MM.yyyy", CultureInfo.InvariantCulture);
        }

        public static DateTime ParseDTX(string dtx)
        {
            return DateTime.ParseExact(dtx, "dd.MM.yyyy HH:mm", CultureInfo.InvariantCulture);
        }

        public static string GetTempFilePath(string fileName, out bool isLocked)
        {
            fileName = GKUtils.GetTempDir() + fileName;
            isLocked = false;

            try {
                if (File.Exists(fileName)) File.Delete(fileName); // for local tests!
            } catch {
                isLocked = true;
            }

            return fileName;
        }

        /// <summary>
        /// Golden-reference comparison of a text rendering (an array of strings,
        /// usually TXTRenderer.GetLines()) with the reference embedded in the test.
        /// Trailing whitespace is insignificant; on a mismatch the report contains
        /// the first differing line and both blocks for visual comparison.
        /// </summary>
        public static void AssertGoldenText(string[] actual, string golden)
        {
            string[] act = NormalizeLines(actual);
            string[] exp = NormalizeLines(golden.Split('\n'));

            int common = Math.Min(act.Length, exp.Length);
            for (int i = 0; i < common; i++) {
                if (act[i] != exp[i]) {
                    throw new AssertionException(string.Format(
                        "Golden text mismatch on line {0} (1-based):\r\n  expected: \"{1}\"\r\n  actual:   \"{2}\"\r\n\r\n--- expected ---\r\n{3}\r\n--- actual ---\r\n{4}",
                        i + 1, exp[i], act[i],
                        FormatBlock(exp), FormatBlock(act)));
                }
            }

            if (act.Length != exp.Length) {
                throw new AssertionException(string.Format(
                    "Golden text line count mismatch: expected {0}, actual {1}\r\n--- expected ---\r\n{2}\r\n--- actual ---\r\n{3}",
                    exp.Length, act.Length, FormatBlock(exp), FormatBlock(act)));
            }
        }

        private static string[] NormalizeLines(string[] lines)
        {
            var result = new List<string>(lines.Length);
            foreach (var ln in lines) {
                result.Add((ln ?? "").TrimEnd());
            }
            while (result.Count > 0 && result[result.Count - 1].Length == 0) {
                result.RemoveAt(result.Count - 1);
            }
            return result.ToArray();
        }

        private static string FormatBlock(string[] lines)
        {
            return string.Join("\r\n", lines);
        }

        public static string PrepareTestFile(string resName)
        {
            string fileName = GetTempFilePath(resName, out bool isLocked);

            if (!isLocked) {
                using (Stream inStream = TestUtils.LoadResourceStream(resName)) {
                    int size = (int)inStream.Length;
                    byte[] buffer = new byte[size];
                    int res = inStream.Read(buffer, 0, size);
                    if (res == size) {
                        File.WriteAllBytes(fileName, buffer);
                    } else {
                        throw new Exception("Resource stream not fully read");
                    }
                }
            }

            return fileName;
        }

        public static void RemoveTestFile(string fileName)
        {
            try {
                File.Delete(fileName);
            } catch (Exception) {
            }
        }

        public static void RemoveTestDirectory(string dirName)
        {
            try {
                Directory.Delete(dirName, true);
            } catch (Exception) {
            }
        }

        public static Stream LoadResourceStream(string resName)
        {
            Assembly assembly = typeof(CoreTests).Assembly;
            return assembly.GetManifestResourceStream("GKTests.Resources." + resName);
        }

        public static BaseContext LoadResourceGEDCOMFile(string resName)
        {
            BaseContext ctx = new BaseContext(null);

            using (Stream stream = TestUtils.LoadResourceStream(resName)) {
                var gedcomProvider = new GEDCOMProvider(ctx.Tree);
                gedcomProvider.LoadFromStream(stream);
            }

            return ctx;
        }

        /// <summary>
        /// Support function. Parse GEDCOM string.
        /// </summary>
        public static GDMIndividualRecord ParseIndiRec(string text)
        {
            GDMTree tree = new GDMTree();
            GEDCOMProvider gp = new GEDCOMProvider(tree);
            try {
                gp.LoadFromString(text);
            } catch (Exception) {
            }
            Assert.AreEqual(1, tree.RecordsCount);
            GDMIndividualRecord rec = tree[0] as GDMIndividualRecord;
            Assert.IsNotNull(rec);
            return rec;
        }

        public static void SubstituteControl<T>(IView dialog, string ctlName) where T : class, IControl
        {
            var substControl = Substitute.For<T>();
            dialog.GetControl(ctlName).Returns(substControl);
        }

        public static void SubstituteControl<T>(IView dialog, string ctlName, T substControl) where T : class, IControl
        {
            dialog.GetControl(ctlName).Returns(substControl);
        }

        public static byte[] stm2array(Stream stream)
        {
            byte[] result;
            using (MemoryStream inMem = new MemoryStream()) {
                stream.CopyTo(inMem);
                stream.Position = 0;
                result = inMem.ToArray();
            }
            return result;
        }
    }
}
