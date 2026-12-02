/*
 *  GEDKeeper, the personal genealogical database editor.
 *  Copyright (C) 2009-2026 by Sergey V. Zhdanovskih.
 *
 *  Licensed under the GNU General Public License (GPL) v3.
 *  See LICENSE file in the project root for full license information.
 */

using System;
using System.Collections.Generic;
using GDModel;
using GDModel.Providers.GEDCOM;
using GKCore.Design.Graphics;
using GKCore.Export.Formats;
using GKCore.Options;
using GKTests;
using GKTests.Stubs;
using NSubstitute;
using NUnit.Framework;

namespace GKCore.Export
{
    [TestFixture]
    public class ExportersTests
    {
        private readonly BaseContext fContext;

        public ExportersTests()
        {
            TestUtils.InitUITest();

            fContext = TestUtils.CreateContext();
            TestUtils.FillContext(fContext);
        }

        [Test]
        public void Test_PedigreeExporter()
        {
            BaseWindowStub baseWin = new BaseWindowStub();
            GDMIndividualRecord iRec = fContext.Tree.FindXRef<GDMIndividualRecord>("I1");
            baseWin.Context.ShieldState = ShieldState.None;

            Assert.Throws(typeof(ArgumentNullException), () => { new PedigreeExporter(null, null); });

            using (PedigreeExporter exporter = new PedigreeExporter(baseWin, iRec)) {
                exporter.Options = GlobalOptions.Instance;
                Assert.IsNotNull(exporter.Options);

                Assert.AreEqual(iRec, exporter.Root);
                Assert.AreEqual(ShieldState.None, exporter.ShieldState);

                exporter.Options.PedigreeOptions.IncludeAttributes = true;
                exporter.Options.PedigreeOptions.IncludeNotes = true;
                exporter.Options.PedigreeOptions.IncludeSources = true;
                exporter.Options.PedigreeOptions.IncludeGenerations = true;
                exporter.Options.PedigreeOptions.IncludeAssociations = true;

                exporter.Type = PedigreeType.Descend;
                Assert.AreEqual(PedigreeType.Descend, exporter.Type);

                var writer = Substitute.For<CustomWriter>();

                exporter.Options.PedigreeOptions.Format = PedigreeFormat.Excess;
                Assert.IsTrue(exporter.Generate(writer));

                exporter.Options.PedigreeOptions.Format = PedigreeFormat.Compact;
                Assert.IsTrue(exporter.Generate(writer));


                exporter.Type = PedigreeType.Descend;
                exporter.Options.PedigreeOptions.Format = PedigreeFormat.Excess;
                Assert.IsTrue(exporter.Generate(writer));


                exporter.Type = PedigreeType.Ascend;
                exporter.Options.PedigreeOptions.Format = PedigreeFormat.Excess;
                Assert.IsTrue(exporter.Generate(writer));
            }
        }

        [Test]
        public void Test_PedigreeExporterEventsOrder()
        {
            BaseWindowStub baseWin = new BaseWindowStub(false);
            baseWin.Context.ShieldState = ShieldState.None;

            GDMIndividualRecord iRec = baseWin.Context.CreatePersonEx("Test", "", "Person", GDMSex.svMale, true);
            baseWin.Context.CreateEventEx(iRec, GEDCOMTagName.DEAT, "01 JAN 1980", "Test Place");
            baseWin.Context.CreateEventEx(iRec, GEDCOMTagName.BURI, "05 JAN 1980", "Test Place");
            baseWin.Context.CreateEventEx(iRec, GEDCOMTagName.CREM, "07 JAN 1980", "Test Place");
            baseWin.Context.CreateEventEx(iRec, GEDCOMTagName.RESI, "01 MAR 1970", "Test Place");
            iRec.FindEvent(GEDCOMTagType.BIRT).Date.ParseString("01 JUN 1950");

            using (PedigreeExporter exporter = new PedigreeExporter(baseWin, iRec)) {
                exporter.Options = GlobalOptions.Instance;
                exporter.Options.PedigreeOptions.Format = PedigreeFormat.Excess;
                exporter.Options.PedigreeOptions.SortEvents = true;
                exporter.Options.PedigreeOptions.IncludeAttributes = true;
                exporter.Options.PedigreeOptions.IncludeNotes = false;
                exporter.Options.PedigreeOptions.IncludeSources = false;
                exporter.Options.PedigreeOptions.IncludeSourceCitations = false;
                exporter.Options.PedigreeOptions.IncludeAssociations = false;
                exporter.Type = PedigreeType.Descend;

                var chunks = new List<string>();
                var writer = Substitute.For<CustomWriter>();
                writer.When(w => w.AddParagraphChunk(Arg.Any<string>(), Arg.Any<IFont>()))
                    .Do(ci => chunks.Add((string)ci[0]));

                Assert.IsTrue(exporter.Generate(writer));

                string birthStr = " " + GKUtils.GetEventStr(iRec.FindEvent(GEDCOMTagType.BIRT));
                string resiStr = " " + GKUtils.GetEventStr(iRec.FindEvent(GEDCOMTagType.RESI));
                string buriStr = " " + GKUtils.GetEventStr(iRec.FindEvent(GEDCOMTagType.BURI));
                string cremStr = " " + GKUtils.GetEventStr(iRec.FindEvent(GEDCOMTagType.CREM));
                string deatStr = " " + GKUtils.GetEventStr(iRec.FindEvent(GEDCOMTagType.DEAT));

                int idxBirt = chunks.IndexOf(birthStr);
                int idxResi = chunks.IndexOf(resiStr);
                int idxBuri = chunks.IndexOf(buriStr);
                int idxCrem = chunks.IndexOf(cremStr);
                int idxDeat = chunks.IndexOf(deatStr);

                Assert.Greater(idxBirt, -1);
                Assert.Greater(idxResi, idxBirt, "RESI must go after BIRT");
                Assert.Greater(idxDeat, idxResi, "DEAT must go after RESI");
                Assert.Greater(idxBuri, idxDeat, "BURI must go after DEAT");
                Assert.Greater(idxCrem, idxBuri, "CREM must go after BURI");
            }
        }

        [Test]
        public void Test_ExcelExporter()
        {
            BaseWindowStub baseWin = new BaseWindowStub();
            baseWin.Context.ShieldState = ShieldState.None;

            Assert.Throws(typeof(ArgumentNullException), () => { new RecordsTableExporter(null); });

            using (var exporter = new RecordsTableExporter(baseWin)) {

            }
        }

        [Test]
        public void Test_FamilyBookExporter()
        {
            BaseWindowStub baseWin = new BaseWindowStub();
            baseWin.Context.ShieldState = ShieldState.None;

            Assert.Throws(typeof(ArgumentNullException), () => { new FamilyBookExporter(null); });

            using (FamilyBookExporter exporter = new FamilyBookExporter(baseWin)) {

            }
        }

        [Test]
        public void Test_TreesAlbumExporter()
        {
            BaseWindowStub baseWin = new BaseWindowStub();
            baseWin.Context.ShieldState = ShieldState.None;

            Assert.Throws(typeof(ArgumentNullException), () => { new TreesAlbumExporter(null); });

            using (TreesAlbumExporter exporter = new TreesAlbumExporter(baseWin)) {

            }
        }

        private void EWriter_Test(CustomWriter writer)
        {
        }

        [Test]
        public void Test_Writers()
        {
            using (HTMLWriter writer = new HTMLWriter()) {
                EWriter_Test(writer);
            }

            using (RTFWriter writer = new RTFWriter()) {
                EWriter_Test(writer);
            }

            /*using (PDFWriter writer = new PDFWriter()) {
                // TravisCI crash
            }*/
        }
    }
}
