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
using GDModel;
using GDModel.Providers.GEDCOM;
using GKCore.Locales;
using GKCore.Utilities;

namespace GKCore.Events
{
    /// <summary>
    /// Event Definition.
    /// </summary>
    public class EventDef : IGDMObject
    {
        public string DisplayName { get; set; }

        public string Tag { get; set; }

        public string Type { get; set; }

        public bool Enabled { get; set; }

        public string Description { get; set; }


        public EventTarget Target { get; set; }

        internal EventKind Kind { get; set; }

        internal bool Protected { get; set; }

        internal bool AcceptableEmpty { get; set; }


        public EventDef()
        {
        }

        internal EventDef(PredefinedEvent predefEvent)
        {
            string tagOrigin = predefEvent.Tag.StartsWith("_") ? "GEDKeeper" : "GEDCOM";
            string typeOrigin = predefEvent.Kind == EventKind.ekEvent ? "event" : "fact";
            string desc = string.Format("predefined {0} {1} tag", tagOrigin, typeOrigin);

            DisplayName = LangMan.LS(predefEvent.Name);
            Description = desc;
            Tag = predefEvent.Tag;
            Type = "";
            Enabled = true;
            Target = predefEvent.Target;
            Kind = predefEvent.Kind;
            Protected = true;
            AcceptableEmpty = predefEvent.AcceptableEmpty;
        }

        public EventDef(string displayName, string description, string tag, string type, bool enabled, EventTarget target)
        {
            DisplayName = displayName;
            Description = description;
            Tag = tag;
            Type = type;
            Enabled = enabled;
            Target = target;
            Kind = (tag == GEDCOMTagName.EVEN) ? EventKind.ekEvent : EventKind.ekFact;
            Protected = false;
            AcceptableEmpty = false;
        }

        public bool HasValue()
        {
            return Kind == EventKind.ekFact;
        }
    }


    public class EventDefList : List<EventDef>, IGDMList<EventDef>
    {
        public void Dispose()
        {
        }

        public new EventDef Add(EventDef item)
        {
            base.Add(item);
            return item;
        }

        public new void Remove(EventDef item)
        {
            base.Remove(item);
        }
    }


    /// <summary>
    /// Configurable directory of custom event types.
    /// </summary>
    public sealed class EventDefinitions : IGDMObject
    {
        private readonly EventDefList fEventDefs;
        private readonly Dictionary<string, EventDef> fIndex;

        internal EventDefList List
        {
            get { return fEventDefs; }
        }

        public EventDefinitions()
        {
            fEventDefs = new EventDefList();
            fIndex = new Dictionary<string, EventDef>();
        }

        public void Add(EventDef eventDef)
        {
            fEventDefs.Add(eventDef);

            string key = eventDef.Tag + ":" + eventDef.Type;
            // upsert: the index must stay resolvable for any added definition;
            // duplicate tag:type entries collapse on the next load
            fIndex[key] = eventDef;
        }

        public EventDef Find(string displayName)
        {
            EventDef result = fEventDefs.Find((def) => { return def.DisplayName == displayName; });
            return result;
        }

        public EventDef Find(string tag, string type)
        {
            string key = tag + ":" + type;
            EventDef result;
            return fIndex.TryGetValue(key, out result) ? result : null;
        }

        public EventDef Find(GDMCustomEvent evt)
        {
            if (evt == null)
                return null;

            string tag = evt.GetTagName();
            string type = evt.Classification;
            return Find(tag, type);
        }

        public void Collect(GDMCustomEvent evt)
        {
            if (evt == null)
                throw new ArgumentNullException(nameof(evt));

            try {
                string tag = evt.GetTagName();
                string type = evt.Classification;

                if (!string.IsNullOrEmpty(type)) {
                    var eventDef = Find(tag, type);
                    if (eventDef == null) {
                        EventTarget target = (evt is GDMFamilyEvent) ? EventTarget.etFamily : EventTarget.etIndividual;
                        eventDef = new EventDef(type, "custom event/fact tag", tag, type, true, target);
                        Add(eventDef);
                    } else {
                        eventDef.Enabled = true;
                    }
                }
            } catch (Exception ex) {
                Logger.WriteError("EventDefinitions.Collect()", ex);
            }
        }

        public void InitPredefined()
        {
            // clear all data
            fEventDefs.Clear();
            fIndex.Clear();

            // load predefined event types (constant properties)
            var predefList = GKData.PredefinedEvents;
            for (int i = 0; i < predefList.Length; i++) {
                var predefEvent = predefList[i];

                var eventDef = new EventDef(predefEvent);
                Add(eventDef);
            }
        }

        public void Load(string fileName)
        {
            // the file is read and parsed before resetting the directory,
            // so that on any read/parse error the current definitions stay intact
            EventDef[] loadedDefs = null;

            if (File.Exists(fileName)) {
                try {
                    using (var reader = new StreamReader(fileName)) {
                        string content = reader.ReadToEnd();
                        loadedDefs = YamlHelper.Deserialize<EventDef[]>(content);
                    }
                } catch (Exception ex) {
                    Logger.WriteError("EventDefinitions.Load()", ex);
                }
            }

            if (loadedDefs == null || loadedDefs.Length <= 0) {
                // nothing usable was read: keep the current definitions;
                // when the directory is still empty (startup without a file),
                // fall back to the predefined directory
                if (fEventDefs.Count == 0) {
                    InitPredefined();
                }
                return;
            }

            // the file is successfully parsed: rebuild the directory
            InitPredefined();

            // load variable customizable event types
            for (int i = 0; i < loadedDefs.Length; i++) {
                var loadedDef = loadedDefs[i];

                var eventDef = Find(loadedDef.Tag, loadedDef.Type);
                if (eventDef != null) {
                    eventDef.Enabled = loadedDef.Enabled;
                    eventDef.DisplayName = loadedDef.DisplayName;
                    // other properties don't change
                } else {
                    eventDef = new EventDef(loadedDef.DisplayName, loadedDef.Description, loadedDef.Tag, loadedDef.Type, loadedDef.Enabled, loadedDef.Target);
                    Add(eventDef);
                }
            }
        }

        public void Save(string fileName)
        {
            try {
                // serialize before touching the file: on a serialization error
                // the existing file stays intact
                string content = YamlHelper.Serialize(fEventDefs);

                // write to a temporary file and replace: an interrupted write
                // cannot leave a truncated or emptied file
                string tmpFileName = fileName + ".tmp";
                using (var writer = new StreamWriter(tmpFileName)) {
                    writer.Write(content);
                    writer.Flush();
                }

                if (File.Exists(fileName)) {
                    File.Replace(tmpFileName, fileName, null);
                } else {
                    File.Move(tmpFileName, fileName);
                }
            } catch (Exception ex) {
                Logger.WriteError("EventDefinitions.Save()", ex);
            }
        }

        /*private static int DefsCompare(EventDef e1, EventDef e2)
        {
            return e1.DisplayName.CompareTo(e2.DisplayName);
        }

        public void Sort()
        {
            fEventDefs.Sort(DefsCompare);
        }*/
    }
}
