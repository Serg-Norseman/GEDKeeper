/*
 *  GEDKeeper, the personal genealogical database editor.
 *  Copyright (C) 2009-2026 by Sergey V. Zhdanovskih.
 *
 *  Licensed under the GNU General Public License (GPL) v3.
 *  See LICENSE file in the project root for full license information.
 */

using System;
using GDModel.Providers.GEDCOM;

namespace GDModel
{
    /// <summary>
    /// This type of Genealogical Data Model (GDM) defines the status of the marriage.
    /// </summary>
    public enum GDMMarriageStatus
    {
        Unknown,
        MarrRegistered,
        MarrNotRegistered,
        MarrDivorced
    }


    public sealed class GDMFamilyRecord : GDMRecordWithEvents
    {
        private readonly GDMList<GDMChildLink> fChildren;
        private readonly GDMIndividualLink fHusband;
        private readonly GDMIndividualLink fWife;
        private GDMMarriageStatus fStatus;


        public GDMList<GDMChildLink> Children
        {
            get { return fChildren; }
        }

        public GDMIndividualLink Husband
        {
            get { return fHusband; }
        }

        public GDMIndividualLink Wife
        {
            get { return fWife; }
        }

        public GDMMarriageStatus Status
        {
            get { return fStatus; }
            set { fStatus = value; }
        }


        public GDMFamilyRecord(GDMTree tree) : base(tree)
        {
            SetName(GEDCOMTagType.FAM);

            fHusband = new GDMIndividualLink((int)GEDCOMTagType.HUSB);
            fWife = new GDMIndividualLink((int)GEDCOMTagType.WIFE);
            fChildren = new GDMList<GDMChildLink>();
        }

        protected override void Dispose(bool disposing)
        {
            if (disposing) {
                fChildren.Dispose();
            }
            base.Dispose(disposing);
        }

        internal override void TrimExcess()
        {
            base.TrimExcess();

            fHusband.TrimExcess();
            fWife.TrimExcess();
            fChildren.TrimExcess();
        }

        public override GDMCustomEvent AddEvent(GDMCustomEvent evt)
        {
            var famEvent = evt as GDMFamilyEvent;
            if (famEvent != null) {
                Events.Add(evt);
            } else {
                throw new ArgumentException(@"Event has the invalid type", nameof(evt));
            }

            return evt;
        }

        public override void Clear()
        {
            base.Clear();

            RemoveSpouse(fTree.GetPtrValue<GDMIndividualRecord>(fHusband));
            RemoveSpouse(fTree.GetPtrValue<GDMIndividualRecord>(fWife));

            int num = fChildren.Count;
            for (int i = 0; i < num; i++) {
                GDMIndividualRecord child = fTree.GetPtrValue<GDMIndividualRecord>(fChildren[i]);
                child.DeleteChildToFamilyLink(this);
            }
            fChildren.Clear();

            fStatus = GDMMarriageStatus.Unknown;
        }

        public override bool IsEmpty()
        {
            // Status are not checked because they are not important if other fields are empty.
            return base.IsEmpty() && (fChildren.Count == 0) && fHusband.IsEmpty() && fWife.IsEmpty();
        }

        public void DeleteChild(GDMRecord childRec)
        {
            if (childRec == null) return;

            for (int i = fChildren.Count - 1; i >= 0; i--) {
                if (fChildren[i].XRef == childRec.XRef) {
                    fChildren.RemoveAt(i);
                    break;
                }
            }
        }

        public void DeleteChild(GDMPointer childPtr)
        {
            if (childPtr == null) return;

            for (int i = fChildren.Count - 1; i >= 0; i--) {
                if (fChildren[i].XRef == childPtr.XRef) {
                    fChildren.RemoveAt(i);
                    break;
                }
            }
        }

        public int IndexOfChild(GDMRecord childRec)
        {
            int result = -1;
            if (childRec == null) return result;

            for (int i = fChildren.Count - 1; i >= 0; i--) {
                if (fChildren[i].XRef == childRec.XRef) {
                    result = i;
                    break;
                }
            }

            return result;
        }

        public override void Assign(GDMTag source)
        {
            GDMFamilyRecord sourceRec = source as GDMFamilyRecord;
            if (sourceRec == null)
                throw new ArgumentException(@"Argument is null or wrong type", nameof(source));

            base.Assign(source);

            fHusband.Assign(sourceRec.fHusband);
            fWife.Assign(sourceRec.fWife);
            fStatus = sourceRec.fStatus;
            AssignList(sourceRec.fChildren, fChildren);
        }

        public override void MoveTo(GDMRecord targetRecord)
        {
            GDMFamilyRecord targetFamily = targetRecord as GDMFamilyRecord;
            if (targetFamily == null)
                throw new ArgumentException(@"Argument is null or wrong type", nameof(targetRecord));

            base.MoveTo(targetRecord);

            targetFamily.RemoveSpouse(fTree.GetPtrValue<GDMIndividualRecord>(targetFamily.Husband));
            targetFamily.Husband.XRef = fHusband.XRef;

            targetFamily.RemoveSpouse(fTree.GetPtrValue<GDMIndividualRecord>(targetFamily.Wife));
            targetFamily.Wife.XRef = fWife.XRef;

            targetFamily.Status = fStatus;

            while (fChildren.Count > 0) {
                var obj = fChildren.Extract(0);
                targetFamily.Children.Add(obj);
            }
        }

        public override void ReplaceXRefs(GDMXRefReplacer map)
        {
            base.ReplaceXRefs(map);

            fHusband.ReplaceXRefs(map);
            fWife.ReplaceXRefs(map);
            fChildren.ReplaceXRefs(map);
        }

        private string GetFamilyString()
        {
            string result = "";
            result += (!fHusband.IsPointer) ? "?" : fHusband.XRef;
            result += " - ";
            result += (!fWife.IsPointer) ? "?" : fWife.XRef;
            return result;
        }

        public override float IsMatch(GDMTag tag, MatchParams matchParams)
        {
            GDMFamilyRecord otherFam = tag as GDMFamilyRecord;
            if (otherFam == null) return 0.0f;

            float match = GetStrMatch(GetFamilyString(), otherFam.GetFamilyString(), matchParams);
            return match;
        }

        public bool AddSpouse(GDMIndividualRecord spouse)
        {
            if (spouse == null) {
                return false;
            }

            // a record without XRef is not in the tree, there is nothing to link
            if (string.IsNullOrEmpty(spouse.XRef)) {
                return false;
            }

            // reattachment of an existing spouse is idempotent
            if (HasSpouse(spouse)) {
                return true;
            }

            switch (spouse.Sex) {
                case GDMSex.svMale:
                    // the husband slot is strictly reserved for a man
                    if (!fHusband.IsEmpty()) {
                        return false;
                    }
                    fHusband.XRef = spouse.XRef;
                    break;

                case GDMSex.svFemale:
                    // the wife slot is strictly reserved for a woman
                    if (!fWife.IsEmpty()) {
                        return false;
                    }
                    fWife.XRef = spouse.XRef;
                    break;

                default:
                    // svUnknown, svIntersex: a person of undetermined sex is allowed
                    // only into a free slot, to continue a genealogical branch over
                    // gaps in sources (unknown father/mother in a census, lost records).
                    // This is not a way to join two persons of known identical sexes.
                    if (fHusband.IsEmpty()) {
                        fHusband.XRef = spouse.XRef;
                    } else if (fWife.IsEmpty()) {
                        fWife.XRef = spouse.XRef;
                    } else {
                        return false;
                    }
                    break;
            }

            spouse.SpouseToFamilyLinks.Add(new GDMSpouseToFamilyLink(this.XRef));

            return true;
        }

        public void RemoveSpouse(GDMIndividualRecord spouse)
        {
            if (spouse == null) return;

            spouse.DeleteSpouseToFamilyLink(this);

            // the slot is determined by the fact of occupation, not by the sex of the
            // record: this also clears slots occupied by records of undetermined sex
            // and fixes pre-existing inconsistencies when the sex does not match the slot
            if (fHusband.XRef == spouse.XRef) {
                fHusband.XRef = string.Empty;
            } else if (fWife.XRef == spouse.XRef) {
                fWife.XRef = string.Empty;
            }
        }

        public bool HasMember(GDMIndividualRecord member)
        {
            return HasSpouse(member) || HasChild(member);
        }

        public bool HasSpouse(GDMIndividualRecord spouse)
        {
            return (spouse != null) && (fHusband.XRef == spouse.XRef || fWife.XRef == spouse.XRef);
        }

        public bool AddChild(GDMIndividualRecord child, GDMPedigreeLinkageType linkageType = GDMPedigreeLinkageType.plNone)
        {
            if (child == null) return false;

            fChildren.Add(new GDMChildLink(child.XRef));

            var ctfLink = new GDMChildToFamilyLink(this.XRef);
            ctfLink.PedigreeLinkageType = linkageType;
            child.ChildToFamilyLinks.Add(ctfLink);

            return true;
        }

        public bool RemoveChild(GDMIndividualRecord child)
        {
            if (child == null) return false;

            DeleteChild(child);
            child.DeleteChildToFamilyLink(this);

            return true;
        }

        public bool HasChild(GDMIndividualRecord child)
        {
            return IndexOfChild(child) >= 0;
        }

        protected override void ProcessHashes(ref HashCode hashCode)
        {
            base.ProcessHashes(ref hashCode);

            ProcessHashes(ref hashCode, fChildren);
            hashCode.Add(fHusband);
            hashCode.Add(fWife);
            hashCode.Add(fStatus);
        }

        public override GDMStructureType GetAccessibleSubstructures()
        {
            return GDMStructureType.ChildLink | GDMStructureType.Event | GDMStructureType.NoteLink | GDMStructureType.MultimediaLink | GDMStructureType.SourceCitation | GDMStructureType.UserReference;
        }

        public override void Accept(IGDMObjectVisitor visitor)
        {
            visitor.Visit(this);
        }
    }
}
