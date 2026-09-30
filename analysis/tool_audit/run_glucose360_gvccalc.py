#!/usr/bin/env python3
"""Tool audit, Python tools: runs every synthetic test file through Glucose360
and GVC-Calc under fixed, pre-specified settings.

Usage (from a scratch folder, because Glucose360 writes config.ini there):
    MPLBACKEND=Agg ~/cgm_tool_audit/venv/bin/python -u run_glucose360_gvccalc.py GVC_CALC_SRC
Captures all output verbatim; never stops on a tool error.
"""
import contextlib, csv, io, os, re, signal, sys, time, traceback, warnings

AUDIT = os.path.dirname(os.path.abspath(__file__))
FIXTURES = os.path.join(AUDIT, "fixtures")
RESULTS = os.path.join(AUDIT, "results")
LIMIT_SECONDS = 300
STREAMLIT_NOISE = re.compile(r"ScriptRunContext|bare mode|to view a Streamlit|streamlit run|Session state does not function|No runtime found")


class DidNotFinish(Exception):
    pass


def observe(function):
    """Run function(); return (value, log lines, error text or '')."""
    out, err = io.StringIO(), io.StringIO()
    value, error = None, ""
    def on_alarm(*_):
        raise DidNotFinish(f"did not finish within {LIMIT_SECONDS} s")
    signal.signal(signal.SIGALRM, on_alarm); signal.alarm(LIMIT_SECONDS)
    with warnings.catch_warnings(record=True) as caught:
        warnings.simplefilter("always")
        try:
            with contextlib.redirect_stdout(out), contextlib.redirect_stderr(err):
                value = function()
        except DidNotFinish as e:
            error = str(e)
        except Exception as e:                                           # the tool stopped
            error = f"{type(e).__name__}: {e}"
            err.write(traceback.format_exc(limit=3))
        finally:
            signal.alarm(0)
    log = [f"PRINTED: {l}" for l in out.getvalue().splitlines() if l.strip()]
    log += [f"STDERR: {l}" for l in err.getvalue().splitlines() if l.strip() and not STREAMLIT_NOISE.search(l)]
    log += [f"WARNING: {w.category.__name__}: {w.message}" for w in caught if not STREAMLIT_NOISE.search(str(w.message))]
    return value, log, error


def save_log(tool, file, log, error):
    folder = os.path.join(RESULTS, tool); os.makedirs(folder, exist_ok=True)
    with open(os.path.join(folder, file.replace(".csv", ".log.txt")), "w", encoding="utf-8") as h:
        h.write("\n".join(log + ([f"ERROR: {error}"] if error else [])) + "\n")


def columns_copy(path, work):
    """Three-column copy (ID, timestamp, glucose) of the EGV rows; nothing else changed."""
    rows = list(csv.reader(open(path, newline="", encoding="utf-8")))
    header = rows[0]
    out = os.path.join(work, "g360_" + os.path.basename(path))
    with open(out, "w", newline="", encoding="utf-8") as h:
        w = csv.writer(h); w.writerow(["ID", header[1], header[7]])
        for r in rows[1:]:
            if r[2] == "EGV":
                w.writerow([os.path.basename(path)[:4], r[1], r[7]])
    return out


def run_glucose360(files, work, label="Glucose360"):
    from glucose360 import preprocessing as p, features as f
    table = []
    for file in files:
        copy = columns_copy(os.path.join(FIXTURES, file), work)
        df, log, error = observe(lambda: p.import_data(copy, sensor="columns"))
        row = {"tool": label, "file": file, "error": error, "rows_used": "", "glucose_missing": ""}
        names = {"mean_glucose": "mean", "tir_pct": "percent_time_in_range", "below_pct": "percent_time_below_range",
                 "above_pct": "percent_time_above_range", "cv_pct": "CV", "gmi": "GMI", "number_readings": "number_readings"}
        for column in names: row[column] = ""
        if df is not None and not error:
            row["rows_used"] = len(df); row["glucose_missing"] = int(df["Glucose"].isna().sum())
            for column, name in names.items():
                value, more, problem = observe(lambda name=name: getattr(f, name)(df))
                log += more
                if problem: error = error or problem; log.append(f"ERROR in {name}: {problem}")
                else: row[column] = float(value)
            row["error"] = error
        row["n_messages"] = len(log)
        save_log(label, file, log, error); table.append(row)
        print(f"Glucose360 {file[:8]} done", flush=True)
    return table


def run_gvccalc(files, source):
    sys.path.insert(0, source)
    from read_cgm_data.utils.read_data import read_data
    from read_cgm_data.src.cgm_object import CGM
    table = []
    for file in files:
        path = os.path.join(FIXTURES, file)
        def work():
            raw = read_data(path, date_col=1, glucose_col=7, header_=0, skip_rows=11)
            return raw, CGM(file[:4], raw)
        value, log, error = observe(work)
        row = {"tool": "GVC-Calc", "file": file, "error": error}
        for column in ("rows_read", "num_obs", "total_days", "percent_active", "mean_glucose", "tir_pct", "below_pct", "above_pct", "cv_pct", "gmi"):
            row[column] = ""
        if value is not None and not error:
            raw, cgm = value
            s = cgm.stats["all"] if "all" in getattr(cgm.stats, "columns", []) else cgm.stats.iloc[:, 0]
            get = lambda k: float(s[k])
            row.update({"rows_read": len(raw), "num_obs": get("num_obs"), "total_days": get("total_days"),
                        "percent_active": 100 * get("percent_active"), "mean_glucose": get("mean"),
                        "tir_pct": 100 * get("tir_70-180"), "below_pct": 100 * (get("tir_<54") + get("tir_54-70")),
                        "above_pct": 100 * (get("tir_180-250") + get("tir_>250")), "cv_pct": 100 * get("cv"), "gmi": get("gmi")})
        row["n_messages"] = len(log)
        save_log("GVC-Calc", file, log, error); table.append(row)
        print(f"GVC-Calc {file[:8]} done", flush=True)
    return table


def write_table(name, table):
    with open(os.path.join(RESULTS, name), "w", newline="") as h:
        w = csv.DictWriter(h, fieldnames=list(table[0].keys())); w.writeheader(); w.writerows(table)


def main():
    source = sys.argv[1]
    work = os.getcwd()
    files = sorted(x for x in os.listdir(FIXTURES) if re.match(r"^(R0|F[0-9]).*[.]csv$", x))
    only = os.environ.get("AUDIT_ONLY", "both")            # "glucose360" reruns that tool alone, e.g. under another pandas
    suffix = os.environ.get("AUDIT_SUFFIX", "")
    if only in ("both", "glucose360"):
        write_table(f"Glucose360{suffix}_results.csv", run_glucose360(files, work, "Glucose360" + suffix))
    if only in ("both", "gvccalc"):
        write_table("GVC-Calc_results.csv", run_gvccalc(files, source))
    import importlib.metadata as m, subprocess
    commit = subprocess.run(["git", "-C", source, "rev-parse", "--short", "HEAD"], capture_output=True, text=True).stdout.strip()
    def version(name):
        try: return m.version(name)
        except Exception: return "not installed"
    with open(os.path.join(RESULTS, f"versions_python_tools{suffix}.txt"), "w") as h:
        h.write("\n".join([f"glucose360 {version('glucose360')}", f"gvc-calc commit {commit}", f"python {sys.version.split()[0]}",
                           f"pandas {version('pandas')}", f"numpy {version('numpy')}", f"scipy {version('scipy')}",
                           f"streamlit {version('streamlit')}", f"tools run: {only}", time.strftime("run %Y-%m-%dT%H:%M:%SZ", time.gmtime())]) + "\n")
    print("Glucose360 and GVC-Calc runs finished:", len(files), "files each", flush=True)


if __name__ == "__main__":
    main()
