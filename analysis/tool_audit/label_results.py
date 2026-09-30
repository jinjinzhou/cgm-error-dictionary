#!/usr/bin/env python3
"""Tool audit: apply the pre-specified labels to each tool's results.

Usage: python3 analysis/tool_audit/label_results.py
Reads results/<tool>_results.csv and results/<tool>/*.log.txt; writes
results/labels.csv and results/labels.md. Standard library only.
"""
import csv, os, re

ROOT = os.path.dirname(os.path.abspath(__file__))
RES = os.path.join(ROOT, "results")
TOL_MEAN, TOL_RANGE = 0.5, 0.2            # mg/dL, percentage points (plan, Outcomes)
RELEVANT_MEAN, RELEVANT_TIR = 10.0, 5.0   # thresholds used elsewhere in the project
NO_CLEAN_EQUIVALENT = {"F06", "F09"}      # missing data: labels are Stops, Tells, or Silent

# Which message texts count as referring to which injected problems (amendment 2).
TOOLS = {
    "iglu": {
        "table": "iglu_results.csv", "logs": "iglu", "quality": lambda r, base, key: "",
        "metrics": {"mean": "mean_glucose", "in_range": "tir_pct", "below": "below_pct", "above": "above_pct"},
        "used": lambda r: f"rows {r['rows_read']}, glucose missing {r['glucose_missing']}",
        "messages": [
            (r"duplicated timestamps found", {"F01", "F02", "F10", "F15"}, "specific"),
            (r"Out of range glucose values detected", {"F12A", "F12B"}, "specific"),
        ],
        "no_result": None,
    },
    "GLU": {
        "table": "GLU_results.csv", "logs": "GLU", "quality": lambda r, base, key: "",
        "metrics": {"mean": "mean_auc_per_day", "in_range": "normal_pct", "below": "low_pct", "above": "high_pct"},
        "used": lambda r: f"valid days {r['num_valid_days']}",
        "messages": [
            (r"clocks went back", {"F01", "F02", "F08", "F10", "F15"}, "specific"),
            (r"no time, so skipping", {"F07"}, "specific"),
            (r"NAs introduced by coercion", {"F12A", "F12B", "F06"}, "generic"),
        ],
        "no_result": r"No results were generated",
    },
    # Glucose360 0.0.2 under pandas 2.2.3, the generation it was written for (amendment 5);
    # the run under pandas 3.0.6 is kept in results/Glucose360/ and differs only for F12A and F12B.
    "Glucose360": {
        "table": "Glucose360_pandas2_results.csv", "logs": "Glucose360_pandas2", "quality": lambda r, base, key: "",
        "metrics": {"mean": "mean_glucose", "in_range": "tir_pct", "below": "below_pct", "above": "above_pct"},
        "used": lambda r: f"grid rows {r['rows_used']}, readings {r['number_readings']}",
        "messages": [],
        "no_result": None,
    },
    "GVC-Calc": {
        "table": "GVC-Calc_results.csv", "logs": "GVC-Calc",
        # returned quality fields count for missing-data files when they differ from the clean reference
        "quality": lambda r, base, key: (f"percent_active {float(r['percent_active']):.1f}%, total_days {float(r['total_days']):.1f}"
                                         if key in NO_CLEAN_EQUIVALENT and r["percent_active"] and abs(float(r["percent_active"]) - float(base["percent_active"])) > 0.05 else ""),
        "metrics": {"mean": "mean_glucose", "in_range": "tir_pct", "below": "below_pct", "above": "above_pct"},
        "used": lambda r: f"rows read {r['rows_read']}, grid points {r['num_obs']}, percent active {r['percent_active'][:5]}",
        "messages": [
            (r"divide by zero encountered in log|invalid value encountered in log10", {"F05", "F11"}, "generic"),
        ],
        "no_result": None,
    },
}


def number(x):
    try:
        return float(x)
    except (TypeError, ValueError):
        return None


def label_tool(tool, spec):
    rows = list(csv.DictReader(open(os.path.join(RES, spec["table"]))))
    ref = {r["file"][:3]: r for r in rows if r["file"].startswith("R0")}
    out = []
    for r in rows:
        if r["file"].startswith("R0"):
            continue
        key = r["file"].split("_")[0]
        entry = r["file"].split("_")[1]
        base = ref["R0B"] if key.endswith("B") else ref["R0A"]
        log = open(os.path.join(RES, spec["logs"], r["file"].replace(".csv", ".log.txt")), encoding="utf-8").read()
        base_log = open(os.path.join(RES, spec["logs"], base["file"].replace(".csv", ".log.txt")), encoding="utf-8").read()
        delta = {}
        for name, column in spec["metrics"].items():
            a, b = number(r[column]), number(base[column])
            delta[name] = None if a is None or b is None else a - b
        has_metrics = delta["mean"] is not None
        told, generic = [], []
        for pattern, applies_to, kind in spec["messages"]:
            if key in applies_to and re.search(pattern, log) and not re.search(pattern, base_log):
                (told if kind == "specific" else generic).append(pattern)
        field = spec["quality"](r, base, key)
        if field: told.append("quality field: " + field)
        errored = r["error"] not in ("NA", "", None)
        no_result = bool(spec["no_result"] and re.search(spec["no_result"], log))
        if errored or no_result or not has_metrics:
            label = "Stops"
        elif told:
            label = "Tells"
        elif generic:
            label = "Generic warning only"
        elif key in NO_CLEAN_EQUIVALENT:
            label = "Silent"
        else:
            within = abs(delta["mean"]) <= TOL_MEAN and all(abs(delta[k]) <= TOL_RANGE for k in ("in_range", "below", "above"))
            label = "Silent, metrics unchanged" if within else "Silent, metrics changed"
        relevant = has_metrics and (abs(delta["mean"]) >= RELEVANT_MEAN or abs(delta["in_range"]) >= RELEVANT_TIR)
        out.append({
            "tool": tool, "file": key, "entry": entry, "label": label,
            "message": "; ".join(told or generic) if (told or generic) else ("error: " + r["error"][:110] if errored else ("no results returned" if no_result else "")),
            "data_used": spec["used"](r),
            "d_mean": "" if delta["mean"] is None else f"{delta['mean']:+.2f}",
            "d_in_range": "" if delta["in_range"] is None else f"{delta['in_range']:+.2f}",
            "d_below": "" if delta["below"] is None else f"{delta['below']:+.2f}",
            "d_above": "" if delta["above"] is None else f"{delta['above']:+.2f}",
            "clinically_relevant": "yes" if relevant else ("" if not has_metrics else "no"),
        })
    return out


def main():
    labelled = []
    for tool, spec in TOOLS.items():
        if os.path.exists(os.path.join(RES, spec["table"])):
            labelled += label_tool(tool, spec)
    fields = list(labelled[0].keys())
    with open(os.path.join(RES, "labels.csv"), "w", newline="") as handle:
        writer = csv.DictWriter(handle, fieldnames=fields); writer.writeheader(); writer.writerows(labelled)
    tools = [t for t in TOOLS if any(x["tool"] == t for x in labelled)]
    files = sorted({(x["file"], x["entry"]) for x in labelled})
    lines = ["| File | Entry | " + " | ".join(tools) + " |", "|---|---|" + "---|" * len(tools)]
    for key, entry in files:
        cells = []
        for t in tools:
            x = next(v for v in labelled if v["tool"] == t and v["file"] == key)
            size = f" (mean {x['d_mean']}, in range {x['d_in_range']})" if x["d_mean"] and x["label"] != "Silent, metrics unchanged" and (abs(float(x["d_mean"])) > TOL_MEAN or abs(float(x["d_in_range"])) > TOL_RANGE) else ""
            cells.append(x["label"] + size)
        lines.append(f"| {key} | {entry} | " + " | ".join(cells) + " |")
    open(os.path.join(RES, "labels.md"), "w").write("\n".join(lines) + "\n")
    print("\n".join(lines))
    print()
    labels = sorted({x["label"] for x in labelled})
    print("| Tool | " + " | ".join(labels) + " |"); print("|---|" + "---|" * len(labels))
    for t in tools:
        print(f"| {t} | " + " | ".join(str(sum(1 for x in labelled if x["tool"] == t and x["label"] == l)) for l in labels) + " |")


if __name__ == "__main__":
    main()
