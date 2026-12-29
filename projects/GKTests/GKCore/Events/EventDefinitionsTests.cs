/*
 *  GEDKeeper, the personal genealogical database editor.
 *  Copyright (C) 2009-2026 by Sergey V. Zhdanovskih.
 *
 *  Licensed under the GNU General Public License (GPL) v3.
 *  See LICENSE file in the project root for full license information.
 */

using System.Collections.Generic;
using System.IO;
using GDModel;
using GDModel.Providers.GEDCOM;
using GKCore;
using GKCore.Locales;
using GKTests;
using NUnit.Framework;

namespace GKCore.Events
{
    /// <summary>
    /// Tests for the persistence chain of custom event definitions:
    /// user adds event types in the Options dialog (AppHost.EventDefinitions),
    /// they are saved to event_defs_*.yaml (DoneEventDefs) and reloaded
    /// (InitEventDefs) on an actual change of interface language.
    /// </summary>
    [TestFixture]
    public class EventDefinitionsTests
    {
        [OneTimeSetUp]
        public void SetUp()
        {
            TestUtils.InitGEDCOMProviderTest();
            LangMan.DefInit();
        }

        private static GDMIndividualEvent CreateEvent(string tag, string classification)
        {
            var evt = new GDMIndividualEvent();
            evt.SetName(tag);
            evt.Classification = classification;
            return evt;
        }

        private static int CountDefs(object eventDefinitions, string tag, string type)
        {
            // EventDefinitions.List is internal, reflection is used to check for duplicates
            var list = typeof(EventDefinitions)
                .GetProperty("List", System.Reflection.BindingFlags.NonPublic | System.Reflection.BindingFlags.Instance)
                .GetValue(eventDefinitions) as IEnumerable<EventDef>;

            int matches = 0;
            foreach (var def in list) {
                if (def.Tag == tag && def.Type == type) {
                    matches++;
                }
            }
            return matches;
        }

        [Test]
        public void Test_InitPredefined_FillsDirectory()
        {
            var defs = new EventDefinitions();
            defs.InitPredefined();

            var birt = defs.Find(GEDCOMTagName.BIRT, "");
            Assert.IsNotNull(birt);
            Assert.IsTrue(birt.Enabled);

            var mars = defs.Find(GEDCOMTagName.MARR, "");
            Assert.IsNotNull(mars);
        }

        [Test]
        public void Test_Add_UpdatesIndex()
        {
            var defs = new EventDefinitions();
            defs.InitPredefined();

            // the same way as BaseController.ModifyEventDef adds a new definition
            defs.Add(new EventDef("MyFact1", "desc1", GEDCOMTagName.FACT, "MyFactType1", true, EventTarget.etIndividual));

            var def1 = defs.Find(GEDCOMTagName.FACT, "MyFactType1");
            Assert.IsNotNull(def1, "Add must update the tag:type index");
            Assert.AreEqual("MyFact1", def1.DisplayName);

            // a repeated add with the same tag:type must not break the index
            Assert.DoesNotThrow(() => {
                defs.Add(new EventDef("MyFact2", "desc2", GEDCOMTagName.FACT, "MyFactType1", true, EventTarget.etIndividual));
            });
            Assert.IsNotNull(defs.Find(GEDCOMTagName.FACT, "MyFactType1"));
        }

        [Test]
        public void Test_Collect_AddsCustomDefAndIndex()
        {
            var defs = new EventDefinitions();
            defs.InitPredefined();

            defs.Collect(CreateEvent(GEDCOMTagName.FACT, "MyFact1"));

            var def1 = defs.Find(GEDCOMTagName.FACT, "MyFact1");
            Assert.IsNotNull(def1, "custom event definition must be added and searchable");
            Assert.AreEqual("MyFact1", def1.DisplayName);

            // repeated collection of the same event must not duplicate the definition
            defs.Collect(CreateEvent(GEDCOMTagName.FACT, "MyFact1"));
            Assert.AreEqual(1, CountDefs(defs, GEDCOMTagName.FACT, "MyFact1"),
                "repeated Collect must not duplicate the definition");
        }

        [Test]
        public void Test_SaveLoadRoundtrip_KeepsCustomDefs()
        {
            var defs = new EventDefinitions();
            defs.InitPredefined();

            defs.Add(new EventDef("CustomEvent1", "desc1", GEDCOMTagName.FACT, "MyFact1", true, EventTarget.etIndividual));
            defs.Add(new EventDef("CustomEvent2", "desc2", GEDCOMTagName.EVEN, "MyEvent2", true, EventTarget.etIndividual));
            defs.Add(new EventDef("CustomEvent3", "desc3", GEDCOMTagName.FACT, "MyFact3", false, EventTarget.etIndividual));

            string fileName = TestUtils.GetTempFilePath("event_defs_roundtrip.yaml", out bool isLocked);
            Assert.IsFalse(isLocked, "test file is locked");

            // LoadLanguage(lang, false): DoneEventDefs() then InitEventDefs()
            defs.Save(fileName);
            defs.Load(fileName);

            var def1 = defs.Find(GEDCOMTagName.FACT, "MyFact1");
            Assert.IsNotNull(def1, "custom definition FACT:MyFact1 lost after save/load");
            Assert.AreEqual("CustomEvent1", def1.DisplayName);
            Assert.IsTrue(def1.Enabled);

            var def2 = defs.Find(GEDCOMTagName.EVEN, "MyEvent2");
            Assert.IsNotNull(def2, "custom definition EVEN:MyEvent2 lost after save/load");
            Assert.AreEqual("CustomEvent2", def2.DisplayName);

            var def3 = defs.Find(GEDCOMTagName.FACT, "MyFact3");
            Assert.IsNotNull(def3, "custom definition FACT:MyFact3 lost after save/load");
            Assert.AreEqual("CustomEvent3", def3.DisplayName);
            Assert.IsFalse(def3.Enabled);

            TestUtils.RemoveTestFile(fileName);
        }

        [Test]
        public void Test_SaveLoadRoundtrip_KeepsTarget()
        {
            var defs = new EventDefinitions();
            defs.InitPredefined();

            defs.Add(new EventDef("MyFamFact", "desc", GEDCOMTagName.FACT, "MyFamType", true, EventTarget.etFamily));

            string fileName = TestUtils.GetTempFilePath("event_defs_roundtrip_target.yaml", out bool isLocked);
            Assert.IsFalse(isLocked, "test file is locked");

            defs.Save(fileName);
            defs.Load(fileName);

            var def = defs.Find(GEDCOMTagName.FACT, "MyFamType");
            Assert.IsNotNull(def, "custom definition lost after save/load");
            Assert.AreEqual(EventTarget.etFamily, def.Target, "family target must survive save/load");

            TestUtils.RemoveTestFile(fileName);
        }

        [Test]
        public void Test_SaveLoadRoundtrip_DoubleNavigation()
        {
            var defs = new EventDefinitions();
            defs.InitPredefined();

            defs.Collect(CreateEvent(GEDCOMTagName.FACT, "MyFact1"));

            string fileName = TestUtils.GetTempFilePath("event_defs_roundtrip2.yaml", out bool isLocked);
            Assert.IsFalse(isLocked, "test file is locked");

            // two consecutive visits to the "Event types" page (ChangeTab)
            defs.Save(fileName);
            defs.Load(fileName);
            defs.Save(fileName);
            defs.Load(fileName);

            var def1 = defs.Find(GEDCOMTagName.FACT, "MyFact1");
            Assert.IsNotNull(def1, "custom definition lost after repeated save/load");
            Assert.AreEqual("MyFact1", def1.DisplayName);

            TestUtils.RemoveTestFile(fileName);
        }

        [Test]
        public void Test_SaveLoadRoundtrip_KeepsDisabledPredefined()
        {
            var defs = new EventDefinitions();
            defs.InitPredefined();

            var birt = defs.Find(GEDCOMTagName.BIRT, "");
            Assert.IsNotNull(birt);
            birt.Enabled = false;

            string fileName = TestUtils.GetTempFilePath("event_defs_roundtrip3.yaml", out bool isLocked);
            Assert.IsFalse(isLocked, "test file is locked");

            defs.Save(fileName);
            defs.Load(fileName);

            var birt2 = defs.Find(GEDCOMTagName.BIRT, "");
            Assert.IsNotNull(birt2);
            Assert.IsFalse(birt2.Enabled, "user-disabled predefined definition must stay disabled after save/load");

            TestUtils.RemoveTestFile(fileName);
        }

        [Test]
        public void Test_Load_CorruptFile_KeepsCurrentDefinitions()
        {
            var defs = new EventDefinitions();
            defs.InitPredefined();
            defs.Add(new EventDef("Keep1", "desc", GEDCOMTagName.FACT, "KeepType1", true, EventTarget.etIndividual));

            string fileName = TestUtils.GetTempFilePath("event_defs_corrupt.yaml", out bool isLocked);
            Assert.IsFalse(isLocked, "test file is locked");

            File.WriteAllText(fileName, "just a scalar, not a yaml sequence");

            defs.Load(fileName);

            Assert.IsNotNull(defs.Find(GEDCOMTagName.FACT, "KeepType1"),
                "a read/parse error must not wipe the current definitions");

            TestUtils.RemoveTestFile(fileName);
        }

        [Test]
        public void Test_Load_MissingFile_EmptyState_FallsBackToPredefined()
        {
            var defs = new EventDefinitions();

            // simulate startup with an empty directory and no file
            string fileName = TestUtils.GetTempFilePath("event_defs_missing.yaml", out bool isLocked);
            Assert.IsFalse(isLocked, "test file is locked");
            Assert.IsFalse(File.Exists(fileName));

            defs.Load(fileName);

            Assert.IsNotNull(defs.Find(GEDCOMTagName.BIRT, ""),
                "startup without a file must initialize the predefined directory");
        }

        [Test]
        public void Test_Load_MissingFile_KeepsCurrentDefinitions()
        {
            var defs = new EventDefinitions();
            defs.InitPredefined();
            defs.Add(new EventDef("Keep2", "desc", GEDCOMTagName.FACT, "KeepType2", true, EventTarget.etIndividual));

            string fileName = TestUtils.GetTempFilePath("event_defs_missing2.yaml", out bool isLocked);
            Assert.IsFalse(isLocked, "test file is locked");

            defs.Load(fileName);

            Assert.IsNotNull(defs.Find(GEDCOMTagName.FACT, "KeepType2"),
                "a missing file must not wipe the current definitions");
        }

        [Test]
        public void Test_Save_LeavesNoTempFile()
        {
            var defs = new EventDefinitions();
            defs.InitPredefined();

            string fileName = TestUtils.GetTempFilePath("event_defs_tmp.yaml", out bool isLocked);
            Assert.IsFalse(isLocked, "test file is locked");

            string tmpFileName = fileName + ".tmp";
            if (File.Exists(tmpFileName)) File.Delete(tmpFileName);

            defs.Save(fileName);

            Assert.IsTrue(File.Exists(fileName), "the definitions file must be created");
            Assert.IsFalse(File.Exists(tmpFileName), "the temporary file must be removed after a successful save");

            TestUtils.RemoveTestFile(fileName);
        }

        [Test]
        public void Test_Load_KeepsDuplicateCustomDefs()
        {
            // several definitions entered by the user with the same tag:type pair;
            // none of them must be silently merged away on reload
            var defs = new EventDefinitions();
            defs.InitPredefined();

            defs.Add(new EventDef("MyFact1", "desc1", GEDCOMTagName.FACT, "MyType", true, EventTarget.etIndividual));
            defs.Add(new EventDef("MyFact2", "desc2", GEDCOMTagName.FACT, "MyType", true, EventTarget.etIndividual));
            defs.Add(new EventDef("MyFact3", "desc3", GEDCOMTagName.FACT, "MyType", false, EventTarget.etIndividual));

            string fileName = TestUtils.GetTempFilePath("event_defs_duplicates.yaml", out bool isLocked);
            Assert.IsFalse(isLocked, "test file is locked");

            defs.Save(fileName);
            defs.Load(fileName);

            Assert.AreEqual(3, CountDefs(defs, GEDCOMTagName.FACT, "MyType"),
                "duplicate custom definitions must stay separate after reload");

            // a repeated cycle (save after reload) must not lose them either
            defs.Save(fileName);
            defs.Load(fileName);

            Assert.AreEqual(3, CountDefs(defs, GEDCOMTagName.FACT, "MyType"),
                "duplicate custom definitions must survive a repeated save/load cycle");

            TestUtils.RemoveTestFile(fileName);
        }

        [Test]
        public void Test_Load_PredefinedKeepsLocalizationName()
        {
            // for a predefined definition only the Enabled toggle is persisted;
            // the display name must not be restored from the file
            var defs = new EventDefinitions();
            defs.InitPredefined();

            var birt = defs.Find(GEDCOMTagName.BIRT, "");
            Assert.IsNotNull(birt);
            birt.Enabled = false;

            string fileName = TestUtils.GetTempFilePath("event_defs_predef.yaml", out bool isLocked);
            Assert.IsFalse(isLocked, "test file is locked");

            defs.Save(fileName);

            // make the stored name differ from the current localization
            string content = File.ReadAllText(fileName);
            content = content.Replace("DisplayName: Birth", "DisplayName: ObsoleteName");
            File.WriteAllText(fileName, content);

            defs.Load(fileName);

            var reloaded = defs.Find(GEDCOMTagName.BIRT, "");
            Assert.IsNotNull(reloaded);
            Assert.IsFalse(reloaded.Enabled, "the user's Enabled toggle must be restored for a predefined definition");
            Assert.AreEqual("Birth", reloaded.DisplayName,
                "the display name of a predefined definition must follow the current localization");

            TestUtils.RemoveTestFile(fileName);
        }
    }
}
