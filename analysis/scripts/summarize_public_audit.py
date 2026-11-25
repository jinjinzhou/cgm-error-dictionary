#!/usr/bin/env python3
"""Combine the audit results of the public datasets into Markdown tables
(aggregate counts only).
Reads ~/cgm_public_audit/<dataset>/results_device_profile/<latest run>/quality_summary.csv
(the portable audit run with device profiles) and
~/cgm_public_audit/<dataset>/reference_detectors.csv (the reference detectors).
Usage: python3 analysis/scripts/summarize_public_audit.py [OUT_ROOT] > tables.md
       python3 analysis/scripts/summarize_public_audit.py --manuscript [OUT_ROOT] > table1.md
"""
import csv, glob, os, sys
arguments = [a for a in sys.argv[1:] if not a.startswith("--")]
MANUSCRIPT = "--manuscript" in sys.argv[1:]
root = os.path.expanduser(arguments[0] if arguments else "~/cgm_public_audit")
ORDER = ["shah_2019", "weinstock_2016", "anderson_2016", "aleppo_2017", "brown_2019", "lynch_2022", "hall_2018", "colas_2019"]
LABEL = {"shah_2019": "Shah 2019", "weinstock_2016": "Weinstock 2016", "anderson_2016": "Anderson 2016", "hall_2018": "Hall 2018",
         "colas_2019": "Colas 2019", "brown_2019": "Brown 2019", "lynch_2022": "Lynch 2022", "aleppo_2017": "Aleppo 2017"}
COVERAGE = {"full": "in full", "partial": "in part", "not_executed": "not checked"}

def num(x):
    try: return float(x)
    except (TypeError, ValueError): return None

def percent(p, digits=2):
    if p is None: return ""
    if 0 < p < 10 ** -digits / 2: return f" (<{10 ** -digits:.{digits}f}%)"
    return f" ({p:.{digits}f}%)"

def cell(records, records_pct, people, people_pct):
    if records is None and people is None: return "not checked"
    parts = []
    if records is not None:
        parts.append(f"{int(records):,}" + (percent(records_pct) if records else ""))
    if people is not None:
        word = "participant" if int(people) == 1 else "participants"
        parts.append(f"{int(people):,} {word}" + (percent(people_pct, 0) if people else ""))
    return "; ".join(parts)

def header(first_columns, done):
    print("| " + " | ".join(first_columns) + " | " + " | ".join(LABEL[d] for d in done) + " |")
    print("|" + "---|" * (len(first_columns) + len(done)))

# ---------- read ----------
portable, rules = {}, []
for ds in ORDER:
    runs = sorted(glob.glob(os.path.join(root, ds, "results_device_profile", "cgm-quality-audit-partitioned-*")))
    if not runs: continue
    for r in csv.DictReader(open(os.path.join(runs[-1], "quality_summary.csv"))):
        if r["rule_id"] not in rules: rules.append(r["rule_id"])
        portable[(ds, r["rule_id"])] = r
data, meta, keys_by_dataset = {}, {}, {}
for ds in ORDER:
    path = os.path.join(root, ds, "reference_detectors.csv")
    if not os.path.exists(path): continue
    for r in csv.DictReader(open(path)):
        k = (r["entry"], r["what"])
        keys_by_dataset.setdefault(ds, []).append(k)
        data[(ds, k)] = r
        meta[ds] = (int(float(r["rows"])), int(float(r["people"])), r["device_profile"])

# ---------- the two tables of the results record ----------
def record_tables():
    done = [d for d in ORDER if (d, rules[0]) in portable] if rules else []
    if done:
        print("## Portable audit with device profiles\n")
        header(["Entry", "Checked"], done)
        skipped = []
        for rule in rules:
            rows = [portable[(d, rule)] for d in done]
            coverage = sorted(set(r["execution_coverage"] for r in rows))
            if coverage == ["not_executed"]:
                skipped.append(rule); continue
            cells = [cell(num(r["affected_records"]), num(r["affected_record_pct"]), num(r["affected_participants"]),
                          num(r["affected_participant_pct"])) if r["execution_coverage"] != "not_executed" else "not checked" for r in rows]
            print(f"| {rule} | " + ", ".join(COVERAGE[c] for c in coverage) + " | " + " | ".join(cells) + " |")
        print(f"\nNot checked in any dataset ({len(skipped)}): " + ", ".join(skipped) + ".\n")
    done = [d for d in ORDER if d in meta]
    # row order: that of the dataset with the most rows (two clocks), then any row it lacks
    keys = list(max(keys_by_dataset.values(), key=len)) if keys_by_dataset else []
    for ds in done:
        keys += [k for k in keys_by_dataset[ds] if k not in keys]
    if done:
        print("## Reference detectors\n")
        header(["Entry", "What is counted"], done)
        print("| | Readings audited | " + " | ".join(f"{meta[d][0]:,}" for d in done) + " |")
        print("| | Participants | " + " | ".join(f"{meta[d][1]:,}" for d in done) + " |")
        print("| | Device profile | " + " | ".join(f"`{meta[d][2]}`" for d in done) + " |")
        for k in keys:
            cells = []
            for d in done:
                r = data.get((d, k))
                if r is None:
                    cells.append("not checked"); continue
                records, people = num(r["records"]), num(r["participants"])
                cells.append(cell(records, None if records is None else 100 * records / meta[d][0],
                                  people, None if people is None else 100 * people / meta[d][1]))
            print(f"| {k[0]} | {k[1]} | " + " | ".join(cells) + " |")
        print("\nNotes recorded by the detectors:\n")
        for d in done:
            notes = [f"{k[0]} ({k[1]}): {data[(d, k)]['note']}" for k in keys if (d, k) in data and data[(d, k)]["note"]
                     and not data[(d, k)]["note"].startswith(("records = number", "the limit used"))]
            print(f"- {LABEL[d]}: " + "; ".join(notes) + ".")

# ---------- the manuscript table ----------
# Counts come from the portable audit, except four rows that only the
# reference detectors count: conflicts between the two clocks within 24 hours
# (DUP-002, DUP-003), COMPLETE-002 over each participant's first-to-last span,
# and the participants with High readings above 5% of their readings; and the
# isolated Low and High readings (VALUE-005), which the audit reports together.
# TIME-003 is not checked in Colas 2019, whose timestamps were built from the
# order of the rows (amendment 3 of the plan).
MANUSCRIPT_LABEL = dict(LABEL, lynch_2022="IOBP2 2022")
DEVICE = {"shah_2019": "Dexcom G6", "weinstock_2016": "Dexcom SEVEN PLUS", "anderson_2016": "Dexcom G4 Platinum", "aleppo_2017": "Dexcom G4 Platinum",
          "brown_2019": "Dexcom G6", "lynch_2022": "Dexcom G6", "hall_2018": "Dexcom G4", "colas_2019": "Medtronic iPro"}
NOT_CHECKED = "–"

def share(x, total, digits):
    p = 100 * x / total
    if x and round(p, digits) == 0: return f"<{10 ** -digits:.{digits}f}" if digits else "<1"
    return f"{p:.{digits}f}"

def both(records, people, ds, count=False):
    """'% of readings (% of participants)', or 'number (% of participants)' when count is True."""
    if records is None and people is None: return NOT_CHECKED
    if not records and not people: return "0"
    first = f"{int(records):,}" if count else share(records, meta[ds][0], 2)
    return f"{first} ({share(people, meta[ds][1], 0)})"

def people_only(people, ds):
    if people is None: return NOT_CHECKED
    return "0" if not people else f"{int(people):,} ({share(people, meta[ds][1], 0)})"

def from_portable(rule, count=False, not_checked=()):
    def get(ds):
        r = portable[(ds, rule)]
        if ds in not_checked or r["execution_coverage"] == "not_executed": return NOT_CHECKED
        return both(num(r["affected_records"]), num(r["affected_participants"]), ds, count)
    return get

def from_detectors(entry, what, kind="both"):
    def get(ds):
        r = data.get((ds, (entry, what)))
        if r is None: return NOT_CHECKED
        records, people = num(r["records"]), num(r["participants"])
        if kind == "people": return people_only(people, ds)
        return both(records, people, ds, count=(kind == "count"))
    return get

def find(entry, start):
    """The detector row of an entry whose description starts with `start`."""
    matches = {k for keys in keys_by_dataset.values() for k in keys if k[0] == entry and k[1].startswith(start)}
    assert len(matches) == 1, (entry, start, matches)
    return matches.pop()

def manuscript_table():
    done = [d for d in ORDER if d in meta and (d, "DUP-001") in portable]
    rows = [
        ("Device", lambda ds: DEVICE[ds]),
        ("Participants, n", lambda ds: f"{meta[ds][1]:,}"),
        ("Readings, n", lambda ds: f"{meta[ds][0]:,}"),
        ("Exact duplicate (DUP-001)", from_portable("DUP-001")),
        ("Different values at one timestamp (VALUE-001)", from_portable("VALUE-001")),
        ("One display-time bin, several system-time bins (DUP-002)", from_portable("DUP-002")),
        ("DUP-002 with system times within 24 hours", from_detectors(*find("DUP-002", "of these"))),
        ("One system-time bin, several display-time bins (DUP-003)", from_portable("DUP-003")),
        ("DUP-003 with display times within 24 hours", from_detectors(*find("DUP-003", "of these"))),
        ("Near-boundary timestamp (TIME-004)", from_portable("TIME-004")),
        ("More than one reading in a 5-minute bin (BIN-001)", from_portable("BIN-001")),
        ("Low or High reading (VALUE-003)", from_portable("VALUE-003")),
        ("Participants with High readings above 5% of their record, n (%)", from_detectors(*find("VALUE-003", "participants with High"), kind="people")),
        ("Isolated Low reading (VALUE-005), n", from_detectors(*find("VALUE-005", "isolated Low"), kind="count")),
        ("Isolated High reading (VALUE-005), n", from_detectors(*find("VALUE-005", "isolated High"), kind="count")),
        ("Value outside the device's range and codes (VALUE-004)", from_portable("VALUE-004")),
        ("Missing glucose (VALUE-002)", from_portable("VALUE-002")),
        ("Timestamp that cannot be read (TIME-001)", from_portable("TIME-001")),
        ("Gaps longer than 15 minutes (COMPLETE-001), n", from_portable("COMPLETE-001", count=True)),
        ("Participants with readings in under 70% of the 5-minute bins between their first and last reading (COMPLETE-002), n (%)",
         from_detectors(*find("COMPLETE-002", "participants"), kind="people")),
        ("Row earlier in time than the row before it in the file (TIME-003)", from_portable("TIME-003", not_checked=("colas_2019",))),
    ]
    print("| | " + " | ".join(MANUSCRIPT_LABEL[d] for d in done) + " |")
    print("|" + "---|" * (len(done) + 1))
    for label, get in rows:
        print(f"| {label} | " + " | ".join(get(d) for d in done) + " |")
    total_rows, total_people = sum(meta[d][0] for d in done), sum(meta[d][1] for d in done)
    high = sum(num(data[(d, find("VALUE-003", "participants with High"))]["participants"]) for d in done)
    print(f"\nTotals: {total_rows:,} readings; {total_people:,} participants; "
          f"{int(high)} participants ({share(high, total_people, 1)}%) with High readings above 5% of their record.")

if MANUSCRIPT: manuscript_table()
else: record_tables()
