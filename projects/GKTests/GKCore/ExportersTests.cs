/*
 *  GEDKeeper, the personal genealogical database editor.
 *  Copyright (C) 2009-2026 by Sergey V. Zhdanovskih.
 *
 *  Licensed under the GNU General Public License (GPL) v3.
 *  See LICENSE file in the project root for full license information.
 */

using System;
using System.Collections.Generic;
using System.IO;
using BSLib;
using GDModel;
using GDModel.Providers.GEDCOM;
using GKCore;
using GKCore.Charts;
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
        public void Test_PedigreeExporterChildrenOrder()
        {
            BaseWindowStub baseWin = new BaseWindowStub(false);
            baseWin.Context.ShieldState = ShieldState.None;

            // root with two families; the children must be grouped by their
            // families in output, not mixed by the within-family numbers
            GDMIndividualRecord root = baseWin.Context.CreatePersonEx("Root", "", "Testov", GDMSex.svMale, true);

            GDMIndividualRecord wife1 = baseWin.Context.CreatePersonEx("Anna", "", "FirstWife", GDMSex.svFemale, true);
            GDMIndividualRecord childF1A = baseWin.Context.CreatePersonEx("F1A", "Testovich", "Testov", GDMSex.svMale, true);
            GDMIndividualRecord childF1B = baseWin.Context.CreatePersonEx("F1B", "Testovich", "Testov", GDMSex.svMale, true);
            childF1A.FindEvent(GEDCOMTagType.BIRT).Date.ParseString("01 JAN 1980");
            childF1B.FindEvent(GEDCOMTagType.BIRT).Date.ParseString("01 JAN 1982");

            GDMFamilyRecord fam1 = baseWin.Context.Tree.CreateFamily();
            fam1.AddSpouse(root);
            fam1.AddSpouse(wife1);
            fam1.AddChild(childF1A);
            fam1.AddChild(childF1B);

            GDMIndividualRecord wife2 = baseWin.Context.CreatePersonEx("Maria", "", "SecondWife", GDMSex.svFemale, true);
            GDMIndividualRecord childF2A = baseWin.Context.CreatePersonEx("F2A", "Testovich", "Testov", GDMSex.svMale, true);
            GDMIndividualRecord childF2B = baseWin.Context.CreatePersonEx("F2B", "Testovich", "Testov", GDMSex.svMale, true);
            childF2A.FindEvent(GEDCOMTagType.BIRT).Date.ParseString("01 JAN 1985");
            childF2B.FindEvent(GEDCOMTagType.BIRT).Date.ParseString("01 JAN 1987");

            GDMFamilyRecord fam2 = baseWin.Context.Tree.CreateFamily();
            fam2.AddSpouse(root);
            fam2.AddSpouse(wife2);
            fam2.AddChild(childF2A);
            fam2.AddChild(childF2B);

            using (PedigreeExporter exporter = new PedigreeExporter(baseWin, root)) {
                exporter.Options = GlobalOptions.Instance;
                exporter.Options.PedigreeOptions.Format = PedigreeFormat.Excess;
                exporter.Options.PedigreeOptions.IncludePortraits = false;
                exporter.Type = PedigreeType.Descend;

                var anchors = new List<string>();
                var writer = Substitute.For<CustomWriter>();
                writer.When(w => w.AddParagraphChunkAnchor(Arg.Any<string>(), Arg.Any<IFont>(), Arg.Any<string>()))
                    .Do(ci => anchors.Add((string)ci[0]));

                Assert.IsTrue(exporter.Generate(writer));

                int idxF1A = anchors.FindIndex(a => a.Contains("F1A"));
                int idxF1B = anchors.FindIndex(a => a.Contains("F1B"));
                int idxF2A = anchors.FindIndex(a => a.Contains("F2A"));
                int idxF2B = anchors.FindIndex(a => a.Contains("F2B"));

                Assert.Greater(idxF1A, -1, "F1A not found");
                Assert.Greater(idxF1B, -1, "F1B not found");
                Assert.Greater(idxF2A, -1, "F2A not found");
                Assert.Greater(idxF2B, -1, "F2B not found");

                Assert.Less(idxF1A, idxF1B, "F1A must go before F1B");
                Assert.Less(idxF1B, idxF2A, "children of the first family must be grouped before the children of the second family");
                Assert.Less(idxF2A, idxF2B, "F2A must go before F2B");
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

#if !CI_MODE
        [Test]
        public void Test_PDFRenderer_AnchorsAndTemplates()
        {
            string pdfPath = TestUtils.GetTempFilePath("test_pdf_anchors.pdf", out bool isLocked);
            if (isLocked) Assert.Ignore("The test file is locked");

            using (var writer = new PDFWriter(PDFPageSize.None, true)) {
                writer.SetFileName(pdfPath);
                writer.SetDocumentTitle("Test");
                writer.BeginWrite();
                try {
                    ChartRenderer renderer = writer.GetPageRenderer();

                    IColor clrBlack = AppHost.GfxProvider.CreateColor(0x000000);
                    IColor clrBlue = AppHost.GfxProvider.CreateColor(0x0000FF);
                    IFont textFont = writer.CreateFont("", 8f, false, false, clrBlack);
                    IFont linkFont = writer.CreateFont("", 8f, false, true, clrBlue);

                    // rendering of a fragment into a separate template (form XObject)
                    const int fragWidth = 200;
                    const int fragHeight = 100;
                    const int labelPad = 14;

                    object template = renderer.CreateTemplate(fragWidth, fragHeight + labelPad * 2);
                    ChartRenderer fragRenderer = writer.GetPageRenderer();
                    fragRenderer.SetPageSize(new ExtSize(fragWidth, fragHeight + labelPad * 2));
                    fragRenderer.SetTarget(template);
                    fragRenderer.SaveTransform();
                    fragRenderer.TranslateTransform(0, labelPad);
                    fragRenderer.DrawLine(renderer.CreatePen(clrBlack, 1.0f), 10, 10, 190, 90);
                    fragRenderer.DrawString("Fragment", textFont, null, 10, 10);
                    fragRenderer.RestoreTransform();

                    // stamping the template and labels onto the page
                    writer.NewPage();

                    renderer.DrawTemplate(template, 50, 50, fragWidth, fragHeight + labelPad * 2);
                    renderer.DrawAnchor("I1#0", "I1#0", textFont, null, 60, 50);
                    renderer.DrawHyperlink("I1#1", "I1#1", linkFont, null, 60, 50 + labelPad + fragHeight);

                    // the target of the local goto on the same page
                    renderer.DrawAnchor("I1#1", "I1#1", textFont, null, 250, 400);
                } finally {
                    writer.EndWrite();
                }
            }

            Assert.That(File.Exists(pdfPath), Is.True);
            Assert.That(new FileInfo(pdfPath).Length, Is.GreaterThan(0));
        }
#endif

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
