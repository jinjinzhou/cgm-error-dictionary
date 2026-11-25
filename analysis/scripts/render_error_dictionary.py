#!/usr/bin/env python3
"""Render the CGM Error Dictionary as one self-contained HTML page.

Sources (governed, read via R because PyYAML is not assumed):
  analysis/config/cgm_quality_checklist.yaml   rules, vocabularies
  analysis/config/rule_verification.yaml       per-rule verification status
  analysis/config/rule_evidence_basis.yaml     per-rule evidence basis + source ids
  analysis/config/evidence_registry.yaml       source id -> title, url
  analysis/config/cleaning_decision_policy.yaml which entries the cleaning step applies

Authored layer: analysis/scripts/error_dictionary_entries.py

Usage:  python3 analysis/scripts/render_error_dictionary.py [out.html]
Default output: docs/error_dictionary/cgm_error_dictionary.html
"""
import html
import json
import os
import subprocess
import sys
import tempfile
from collections import OrderedDict
from datetime import date
from pathlib import Path

HERE = Path(__file__).resolve().parent
ROOT = HERE.parent.parent
sys.path.insert(0, str(HERE))
from error_dictionary_entries import (  # noqa: E402
    CANDIDATE_RULES, DOMAINS, ENTRIES, HELPER, PRIOR_REPORTS)

YAMLS = {
    "checklist": "analysis/config/cgm_quality_checklist.yaml",
    "verification": "analysis/config/rule_verification.yaml",
    "basis": "analysis/config/rule_evidence_basis.yaml",
    "registry": "analysis/config/evidence_registry.yaml",
    "policy": "analysis/config/cleaning_decision_policy.yaml",
}


def load_yaml_via_r():
    out = {}
    with tempfile.TemporaryDirectory() as tmp:
        r = "suppressMessages({library(yaml); library(jsonlite)})\n"
        for key, rel in YAMLS.items():
            r += (f'jsonlite::write_json(yaml::read_yaml("{ROOT / rel}"), '
                  f'"{Path(tmp) / key}.json", auto_unbox=TRUE, null="null")\n')
        subprocess.run(["Rscript", "-e", r], check=True)
        for key in YAMLS:
            out[key] = json.loads((Path(tmp) / f"{key}.json").read_text())
    return out


def e(s):
    return html.escape(str(s), quote=True)


def aslist(x):
    if x is None:
        return []
    return x if isinstance(x, list) else [x]


def fmt_param(v):
    if isinstance(v, dict):
        return "{ " + ", ".join(f"{k}: {fmt_param(w)}" for k, w in v.items()) + " }"
    if isinstance(v, list):
        return "[" + ", ".join(fmt_param(w) for w in v) + "]"
    return str(v)


STATUS_LABEL = {
    "implemented": "Implemented",
    "proposed": "Proposed",
}
VERIF_LABEL = {
    "controlled_benchmark_passed": "Controlled benchmark passed",
    "workflow_smoke_test_passed": "Synthetic smoke test passed",
    "partially_evaluated": "Partially evaluated",
    "not_verified": "Not verified",
}
BASIS_LABEL = {
    "direct_external": "Directly documented externally",
    "framework_plus_project": "External framework + repository tests",
    "framework_external": "External framework only",
    "project_specific": "Convention of this dictionary",
    "expert_proposed": "Expert proposal",
}
ACTION_LABEL = {
    "retain": "Retain",
    "standardize": "Standardize",
    "correct": "Correct",
    "exclude_record": "Exclude record",
    "exclude_conflict_group": "Exclude the whole conflict group",
    "quarantine_file": "Quarantine file",
    "manual_review": "Manual review",
    "sensitivity_analysis": "Sensitivity analysis",
    "retain_missing": "Leave missing",
    "stop_pipeline": "Stop the pipeline",
}


def who_acts(r, policy):
    """Who carries out the entry's action, from the cleaning decision policy."""
    rid = r["id"]
    blocking = policy.get("blocking") or {}
    stop = set(aslist(blocking.get("stop_rule_ids"))) | set(aslist(blocking.get("intake_rule_ids")))
    if r["implementation_status"] != "implemented":
        return "Not run by the audit yet."
    if rid in stop:
        return "The pipeline stops until a person fixes the input or the run; no data are changed."
    if rid in (policy.get("auto_clean_rules") or {}):
        return ("The cleaning step applies it, within the policy's limits, "
                "after a designated reviewer approves the plan.")
    if rid in (policy.get("standardize_rules") or {}):
        text = ("The cleaning step standardizes the values in the cleaned copy and keeps the original, "
                "after a designated reviewer approves the plan.")
        if r["default_action"] == "sensitivity_analysis":
            text += (" The analyst decides how to treat them in the analysis, "
                     "for example in a sensitivity analysis.")
        return text
    return ("Flagged for a person: they review what is flagged and decide what, if anything, to do. "
            "The cleaning step changes nothing for this entry.")


def build(data):
    rules = data["checklist"]["rules"]
    meta = data["checklist"]["checklist"]
    verif = {v["rule_id"]: v for v in data["verification"]["entries"]}
    basis = {b["rule_id"]: b for b in data["basis"]["entries"]}
    sources = {s["id"]: s for s in data["registry"]["sources"]}
    policy = data["policy"]

    by_domain = OrderedDict((d[0], []) for d in DOMAINS)
    for r in rules:
        by_domain[r["category"]].append(r)
    for k in by_domain:
        by_domain[k].sort(key=lambda r: r["id"])

    n = len(rules)
    n_impl = sum(r["implementation_status"] == "implemented" for r in rules)
    n_prop = sum(r["implementation_status"] == "proposed" for r in rules)
    n_verified = sum(1 for r in rules if verif.get(r["id"], {}).get("verification_status", "not_verified") != "not_verified")

    # ---------------------------------------------------------------- index rail
    rail = []
    for key, name, _ in DOMAINS:
        rail.append(f'<div class="rail-domain"><a href="#d-{key}">{e(name)}</a></div>')
        for r in by_domain[key]:
            st = r["implementation_status"]
            rail.append(
                f'<a class="rail-rule" href="#{r["id"]}" data-id="{r["id"]}">'
                f'<span class="dot st-{st}" title="{e(STATUS_LABEL[st])}"></span>'
                f'<code>{r["id"]}</code><span class="rail-label">{e(r["label"])}</span></a>')

    rail.append('<div class="rail-domain"><a href="#d-candidates">Observed, not yet a rule</a></div>')

    # ------------------------------------------------------------------ entries
    body = []
    for key, name, intro in DOMAINS:
        body.append(f'<section class="domain" id="d-{key}"><header class="domain-head">'
                    f'<h2>{e(name)}</h2><p>{e(intro)}</p></header>')
        for r in body_rules(by_domain[key]):
            body.append(render_rule(r, verif, basis, sources, policy))
        body.append("</section>")

    dom_name = {d[0]: d[1] for d in DOMAINS}
    body.append('<section class="domain candidates" id="d-candidates"><header class="domain-head">'
                '<h2>Observed but not yet a rule</h2>'
                '<p>Problems no entry covers yet. Each is a candidate entry; none has a detector, action, or evidence row yet.</p></header>')
    for title, txt, dom in CANDIDATE_RULES:
        body.append(f'<article class="entry candidate"><header class="entry-head"><div class="headword">'
                    f'<code class="rid">candidate</code><h3>{e(title)}</h3></div>'
                    f'<div class="pills"><span class="pill st-proposed">{e(dom_name.get(dom, dom))}</span></div></header>'
                    f'<p class="field">{e(txt)}</p></article>')
    body.append("</section>")

    today = date.today().isoformat()
    return TEMPLATE.format(
        title="CGM Error Dictionary",
        version=e(meta["version"]),
        today=today,
        n=n, n_impl=n_impl, n_prop=n_prop, n_verified=n_verified,
        n_unverified=n - n_verified, n_domains=len(DOMAINS),
        helper=e(HELPER),
        rail="\n".join(rail),
        entries="\n".join(body),
    )


def body_rules(rs):
    return rs


def render_rule(r, verif, basis, sources, policy):
    rid = r["id"]
    a = ENTRIES.get(rid, {})
    v = verif.get(rid, {"verification_status": "not_verified"})
    b = basis.get(rid, {})
    st = r["implementation_status"]
    sev = r["severity"]
    cert = r["certainty"]

    parts = [f'<article class="entry" id="{rid}" data-status="{st}" data-certainty="{cert}" '
             f'data-severity="{sev}" data-domain="{r["category"]}">']
    parts.append(
        '<header class="entry-head">'
        f'<div class="headword"><code class="rid">{rid}</code><h3>{e(r["label"])}</h3></div>'
        '<div class="pills">'
        f'<span class="pill sev-{sev}">{sev}</span>'
        f'<span class="pill cert-{cert}">{cert}</span>'
        f'<span class="pill st-{st}">{e(STATUS_LABEL[st])}</span>'
        '</div></header>')

    if a.get("plain"):
        parts.append(f'<p class="plain">{e(a["plain"])}</p>')

    # at-a-glance
    req = ", ".join(aslist(r.get("required_fields"))) or "none"
    parts.append('<dl class="glance">'
                 f'<div><dt>Scope</dt><dd>{e(r["scope"].replace("_", " "))}</dd></div>'
                 f'<div><dt>Needs</dt><dd><code>{e(req)}</code></dd></div>'
                 f'<div><dt>Default action</dt><dd>{e(ACTION_LABEL.get(r["default_action"], r["default_action"]))}</dd></div>'
                 f'<div><dt>Who acts</dt><dd>{e(who_acts(r, policy))}</dd></div>'
                 f'<div><dt>Modifies</dt><dd>{e(str(r["modifies"]).replace("_", " "))}</dd></div>'
                 f'<div><dt>Detection</dt><dd>{e(r["automation"])}</dd></div>'
                 '</dl>')

    # signature
    parts.append(f'<div class="field"><h4>Signature</h4><p>{e(r["detection"])}</p>')
    params = r.get("parameters") or {}
    if params:
        parts.append('<ul class="params">' + "".join(
            f'<li><code>{e(k)}</code> = <code>{e(fmt_param(val))}</code></li>' for k, val in params.items())
            + '</ul>')
    parts.append('</div>')

    # detector
    if a.get("detector"):
        parts.append(f'<div class="field detector"><h4>Reference detector <span class="lang">R · dplyr</span></h4>'
                     f'<pre><code>{e(a["detector"])}</code></pre></div>')

    # fixture
    fx = a.get("fixture")
    if fx:
        head = "".join(f"<th>{e(c)}</th>" for c in fx["columns"])
        rows = []
        for row in fx["rows"]:
            cells = "".join(f"<td>{e(c)}</td>" for c in row)
            flagged = " class=\"flagged\"" if row[-1] and rid in row[-1] else ""
            rows.append(f"<tr{flagged}>{cells}</tr>")
        parts.append('<div class="field fixture"><h4>Example</h4><div class="tablewrap"><table>'
                     f'<thead><tr>{head}</tr></thead><tbody>{"".join(rows)}</tbody></table></div></div>')

    # evidence
    ev = a.get("evidence", {})
    ev_items = []
    if ev.get("synthetic"):
        ev_items.append(("Synthetic fixture", ev["synthetic"]))
    if ev.get("note"):
        ev_items.append(("Status", ev["note"]))
    priors = PRIOR_REPORTS.get(rid, [])
    if priors:
        lis = []
        for sid, txt in priors:
            s = sources.get(sid)
            cite = (f'<a href="{e(s["url"])}" target="_blank" rel="noopener">{e(s["title"])}</a>'
                    if s else e(sid))
            lis.append(f"<li>{e(txt)} <span class=\"cite\">{cite}</span></li>")
        ev_items.append(("Prior reports", "<ul class=\"priors\">" + "".join(lis) + "</ul>"))
    vs = v.get("verification_status", "not_verified")
    ev_items.append(("Verification", VERIF_LABEL.get(vs, vs) + (f". {v['claim_boundary']}" if v.get("claim_boundary") else "")))
    if b:
        srcs = []
        for sid in aslist(b.get("external_source_ids")):
            s = sources.get(sid)
            if s:
                srcs.append(f'<a href="{e(s["url"])}" target="_blank" rel="noopener">{e(s["title"])}</a>')
        basis_txt = BASIS_LABEL.get(b.get("evidence_basis"), b.get("evidence_basis", ""))
        ptxt = str(b.get("parameter_status", "")).replace("_", " ")
        ev_items.append(("Basis", f'{e(basis_txt)}; parameters are {e(ptxt)}. {e(b.get("rationale", ""))}'
                         + (f'<div class="sources">{" · ".join(srcs)}</div>' if srcs else "")))
    parts.append('<div class="field evidence"><h4>Evidence</h4><dl>')
    for k, val in ev_items:
        val_html = val if k in ("Basis", "Prior reports") else e(val)
        parts.append(f'<div><dt>{e(k)}</dt><dd>{val_html}</dd></div>')
    parts.append('</dl></div>')

    # risks
    parts.append('<div class="field risks"><div><h4>Clinical risk</h4><ul>' + "".join(
        f"<li>{e(x)}</li>" for x in aslist(r.get("clinical_risk"))) + '</ul></div>')
    if a.get("ml_impact"):
        parts.append(f'<div><h4>If you train a model on it</h4><p>{e(a["ml_impact"])}</p></div>')
    parts.append('</div>')

    parts.append('</article>')
    return "".join(parts)


TEMPLATE = r"""<title>{title}</title>
<link rel="preconnect" href="https://fonts.googleapis.com">
<link rel="stylesheet" href="https://fonts.googleapis.com/css2?family=Spectral:wght@500;600&family=Source+Sans+3:ital,wght@0,400;0,600;1,400&family=IBM+Plex+Mono:wght@400;500&display=swap">
<style>
:root {{
  --paper: #F5F6F4; --surface: #FFFFFF; --ink: #1C2429; --muted: #5C6B73;
  --line: #D8DDDA; --line-soft: #E8ECEA; --accent: #1F6F78; --accent-ink: #FFFFFF;
  --accent-soft: #E3EFF0; --code-bg: #EEF2F0;
  --critical: #9E3A2F; --high: #A8721A; --medium: #4A6FA5;
  --critical-soft: #F6E4E1; --high-soft: #F6ECD8; --medium-soft: #E1E9F4;
  --flag: #FBF1DA;
  --serif: "Spectral", Georgia, "Times New Roman", serif;
  --sans: "Source Sans 3", "Helvetica Neue", Arial, sans-serif;
  --mono: "IBM Plex Mono", "SFMono-Regular", Menlo, Consolas, monospace;
}}
@media (prefers-color-scheme: dark) {{
  :root:not([data-theme="light"]) {{
    --paper: #15191D; --surface: #1D2329; --ink: #E6E9EA; --muted: #9AA7AE;
    --line: #2E373D; --line-soft: #262E34; --accent: #5FB3BC; --accent-ink: #0F1A1C;
    --accent-soft: #1B2F32; --code-bg: #232B31;
    --critical: #E07A6C; --high: #E0A94A; --medium: #8FB0E0;
    --critical-soft: #3A2320; --high-soft: #3A2E17; --medium-soft: #1F2A3A;
    --flag: #3A3320;
  }}
}}
:root[data-theme="dark"] {{
  --paper: #15191D; --surface: #1D2329; --ink: #E6E9EA; --muted: #9AA7AE;
  --line: #2E373D; --line-soft: #262E34; --accent: #5FB3BC; --accent-ink: #0F1A1C;
  --accent-soft: #1B2F32; --code-bg: #232B31;
  --critical: #E07A6C; --high: #E0A94A; --medium: #8FB0E0;
  --critical-soft: #3A2320; --high-soft: #3A2E17; --medium-soft: #1F2A3A;
  --flag: #3A3320;
}}
* {{ box-sizing: border-box; }}
body {{ margin: 0; background: var(--paper); color: var(--ink); font-family: var(--sans); font-size: 16px; line-height: 1.5; }}
a {{ color: var(--accent); }}
a:focus-visible, button:focus-visible, input:focus-visible {{ outline: 2px solid var(--accent); outline-offset: 2px; }}
code, pre {{ font-family: var(--mono); font-size: 0.86em; }}
h1, h2, h3 {{ font-family: var(--serif); font-weight: 600; text-wrap: balance; margin: 0; }}
.layout {{ display: grid; grid-template-columns: 280px minmax(0, 1fr); min-height: 100vh; }}
@media (max-width: 900px) {{ .layout {{ grid-template-columns: 1fr; }} .rail {{ position: static; height: auto; border-right: 0; border-bottom: 1px solid var(--line); }} }}

/* rail */
.rail {{ position: sticky; top: 0; height: 100vh; overflow-y: auto; border-right: 1px solid var(--line); padding: 20px 14px 40px; background: var(--paper); }}
.rail-title {{ font-family: var(--serif); font-size: 18px; font-weight: 600; margin: 0 6px 14px; }}
.rail-domain {{ margin: 14px 6px 4px; font-size: 11px; letter-spacing: .08em; text-transform: uppercase; color: var(--muted); }}
.rail-domain a {{ color: inherit; text-decoration: none; }}
.rail-rule {{ display: grid; grid-template-columns: 10px 96px 1fr; gap: 8px; align-items: baseline; padding: 4px 6px; border-radius: 4px; text-decoration: none; color: var(--ink); font-size: 13px; line-height: 1.3; }}
.rail-rule:hover {{ background: var(--accent-soft); }}
.rail-rule code {{ font-size: 12px; color: var(--muted); }}
.rail-rule .rail-label {{ overflow-wrap: anywhere; }}
.rail-rule.hidden {{ display: none; }}
.dot {{ width: 8px; height: 8px; border-radius: 50%; display: inline-block; position: relative; top: -1px; }}
.dot.st-implemented {{ background: var(--accent); }}
.dot.st-proposed {{ background: transparent; border: 1px solid var(--muted); }}

/* main */
.main {{ padding: 36px 48px 80px; max-width: 980px; }}
@media (max-width: 900px) {{ .main {{ padding: 24px 18px 60px; }} }}
.masthead h1 {{ font-size: 40px; line-height: 1.1; }}
.masthead .dek {{ font-size: 19px; max-width: 62ch; margin: 12px 0 0; color: var(--ink); }}
.masthead .meta {{ margin-top: 10px; font-size: 13px; color: var(--muted); }}
.coverage {{ display: grid; grid-template-columns: repeat(5, 1fr); gap: 0; margin: 28px 0 0; border-top: 1px solid var(--line); border-bottom: 1px solid var(--line); }}
.coverage div {{ padding: 14px 12px 12px 0; border-right: 1px solid var(--line-soft); }}
.coverage div:last-child {{ border-right: 0; }}
.coverage div + div {{ padding-left: 14px; }}
.coverage b {{ display: block; font-family: var(--serif); font-size: 28px; font-weight: 600; font-variant-numeric: tabular-nums; line-height: 1.1; }}
.coverage span {{ font-size: 13px; color: var(--muted); }}
@media (max-width: 700px) {{ .coverage {{ grid-template-columns: repeat(2, 1fr); }} .coverage div {{ border-right: 0; }} }}

.howto {{ margin: 28px 0 0; display: grid; grid-template-columns: 1fr 1fr; gap: 24px 36px; font-size: 15px; }}
@media (max-width: 700px) {{ .howto {{ grid-template-columns: 1fr; }} }}
.howto h2 {{ font-size: 15px; font-family: var(--sans); font-weight: 600; letter-spacing: .06em; text-transform: uppercase; color: var(--muted); margin-bottom: 8px; }}
.howto p {{ margin: 0 0 8px; max-width: 60ch; }}
.howto dl {{ margin: 0; }}
.howto dt {{ font-weight: 600; display: inline; }}
.howto dd {{ display: inline; margin: 0; }}
.howto .row {{ margin-bottom: 6px; }}
.helper {{ margin: 24px 0 0; }}
.helper pre {{ margin: 6px 0 0; }}

.controls {{ position: sticky; top: 0; z-index: 2; background: var(--paper); padding: 16px 0 12px; margin-top: 28px; border-bottom: 1px solid var(--line); display: flex; flex-wrap: wrap; gap: 8px 12px; align-items: center; }}
.controls input[type=search] {{ flex: 1 1 220px; min-width: 180px; padding: 8px 10px; border: 1px solid var(--line); border-radius: 4px; background: var(--surface); color: var(--ink); font: inherit; font-size: 14px; }}
.chip {{ border: 1px solid var(--line); background: var(--surface); color: var(--ink); border-radius: 999px; padding: 4px 11px; font: inherit; font-size: 13px; cursor: pointer; }}
.chip[aria-pressed="true"] {{ background: var(--accent); color: var(--accent-ink); border-color: var(--accent); }}
.chip-group {{ display: flex; gap: 6px; align-items: center; }}
.chip-group .lbl {{ font-size: 12px; color: var(--muted); letter-spacing: .06em; text-transform: uppercase; margin-right: 2px; }}
.count {{ font-size: 13px; color: var(--muted); margin-left: auto; font-variant-numeric: tabular-nums; }}

.domain {{ margin-top: 44px; }}
.domain.hidden {{ display: none; }}
.domain-head {{ border-bottom: 2px solid var(--ink); padding-bottom: 10px; margin-bottom: 8px; }}
.domain-head h2 {{ font-size: 26px; }}
.domain-head p {{ margin: 6px 0 0; color: var(--muted); max-width: 70ch; font-size: 15px; }}

.entry {{ padding: 26px 0 30px; border-bottom: 1px solid var(--line); }}
.entry.hidden {{ display: none; }}
.entry:target {{ scroll-margin-top: 90px; }}
.entry-head {{ display: flex; flex-wrap: wrap; gap: 8px 16px; align-items: baseline; justify-content: space-between; }}
.headword {{ display: flex; gap: 12px; align-items: baseline; }}
.headword .rid {{ font-size: 13px; color: var(--accent); font-weight: 500; letter-spacing: .02em; }}
.headword h3 {{ font-size: 23px; line-height: 1.2; }}
.pills {{ display: flex; gap: 6px; flex-wrap: wrap; }}
.pill {{ font-size: 11px; letter-spacing: .06em; text-transform: uppercase; padding: 2px 8px; border-radius: 3px; border: 1px solid transparent; white-space: nowrap; }}
.pill.sev-critical {{ background: var(--critical-soft); color: var(--critical); }}
.pill.sev-high {{ background: var(--high-soft); color: var(--high); }}
.pill.sev-medium {{ background: var(--medium-soft); color: var(--medium); }}
.pill.cert-definite {{ border-color: var(--ink); color: var(--ink); }}
.pill.cert-probable {{ border-color: var(--muted); color: var(--muted); border-style: dashed; }}
.pill.cert-possible {{ border-color: var(--line); color: var(--muted); border-style: dotted; }}
.pill.st-implemented {{ background: var(--accent); color: var(--accent-ink); }}
.pill.st-proposed {{ border-color: var(--line); color: var(--muted); }}
.plain {{ font-family: var(--serif); font-size: 19px; line-height: 1.4; margin: 12px 0 0; max-width: 62ch; }}

.glance {{ display: grid; grid-template-columns: repeat(5, auto); gap: 6px 22px; margin: 16px 0 0; padding: 10px 0; border-top: 1px solid var(--line-soft); border-bottom: 1px solid var(--line-soft); font-size: 14px; }}
@media (max-width: 800px) {{ .glance {{ grid-template-columns: repeat(2, 1fr); }} }}
.glance div {{ min-width: 0; }}
.glance dt {{ font-size: 11px; letter-spacing: .06em; text-transform: uppercase; color: var(--muted); }}
.glance dd {{ margin: 2px 0 0; overflow-wrap: anywhere; }}

.field {{ margin-top: 18px; }}
.field h4 {{ font-family: var(--sans); font-size: 12px; letter-spacing: .08em; text-transform: uppercase; color: var(--muted); margin: 0 0 6px; font-weight: 600; }}
.field p {{ margin: 0; max-width: 68ch; }}
.field .lang {{ font-weight: 400; letter-spacing: 0; text-transform: none; color: var(--muted); margin-left: 8px; }}
.params {{ margin: 8px 0 0; padding: 0; list-style: none; display: flex; flex-wrap: wrap; gap: 4px 16px; font-size: 13px; color: var(--muted); }}
pre {{ background: var(--code-bg); border-radius: 4px; padding: 12px 14px; overflow-x: auto; margin: 0; line-height: 1.45; }}
pre code {{ font-size: 13px; }}
body.hide-code .detector {{ display: none; }}
.tablewrap {{ overflow-x: auto; }}
.fixture table {{ border-collapse: collapse; font-size: 13.5px; font-variant-numeric: tabular-nums; }}
.fixture th, .fixture td {{ text-align: left; padding: 5px 14px 5px 0; border-bottom: 1px solid var(--line-soft); font-family: var(--mono); font-size: 12.5px; }}
.fixture th {{ font-family: var(--sans); font-size: 11px; letter-spacing: .06em; text-transform: uppercase; color: var(--muted); font-weight: 600; }}
.fixture tr.flagged td {{ background: var(--flag); }}
.evidence dl {{ margin: 0; display: grid; grid-template-columns: 130px 1fr; gap: 6px 14px; font-size: 14.5px; }}
@media (max-width: 700px) {{ .evidence dl {{ grid-template-columns: 1fr; }} }}
.evidence dl > div {{ display: contents; }}
.evidence dt {{ color: var(--muted); font-size: 13px; padding-top: 2px; }}
.evidence dd {{ margin: 0; max-width: 72ch; }}
.sources {{ margin-top: 4px; font-size: 13px; line-height: 1.6; }}
.priors {{ margin: 0; padding-left: 18px; }}
.priors li {{ margin: 0 0 4px; }}
.priors .cite {{ font-size: 13px; color: var(--muted); }}
.risks {{ display: grid; grid-template-columns: 1fr 1fr; gap: 12px 32px; }}
@media (max-width: 700px) {{ .risks {{ grid-template-columns: 1fr; }} }}
.risks ul {{ margin: 0; padding-left: 18px; }}
.risks li {{ margin: 0 0 2px; }}
.candidates .entry {{ padding: 18px 0 20px; }}
.candidates .field {{ margin-top: 10px; max-width: 72ch; }}
.note {{ background: var(--flag); border-left: 3px solid var(--high); padding: 10px 14px; border-radius: 0 4px 4px 0; }}
.note h4 {{ color: var(--high); }}
.footer {{ margin-top: 60px; font-size: 13px; color: var(--muted); max-width: 70ch; }}
@media (prefers-reduced-motion: no-preference) {{ html {{ scroll-behavior: smooth; }} }}
</style>

<div class="layout">
<nav class="rail" aria-label="Index">
  <div class="rail-title">Index</div>
  {rail}
</nav>

<main class="main">
  <header class="masthead">
    <h1>CGM Error Dictionary</h1>
    <p class="dek">{n} named ways real-world continuous glucose monitoring data go wrong, each with a plain definition, a reference detector, a default action, and the evidence behind it. Pick up one entry and drop it into your own pipeline.</p>
    <p class="meta">Rendered {today} from catalog v{version}.</p>
  </header>

  <div class="coverage">
    <div><b>{n}</b><span>rules in {n_domains} domains</span></div>
    <div><b>{n_impl}</b><span>implemented and tested in this repository</span></div>
    <div><b>{n_prop}</b><span>proposed, no working detector or test yet</span></div>
    <div><b>{n_verified}</b><span>with repository evidence; {n_unverified} unverified</span></div>
  </div>

  <div class="howto">
    <div>
      <h2>How to read an entry</h2>
      <p>The headword line carries the rule's identifier, severity, and certainty. Certainty says how sure the detection is that the condition is present, not whether a reading is wrong; the action is set per entry. <b>Definite</b> means a deterministic check finds the condition (a Low or High code is definite and is kept). <b>Probable</b> means a strong signature that still needs context. <b>Possible</b> means it may be physiology; retain or review. Severity (critical, high, medium) is a provisional grade assigned by the project team from each entry's clinical risks; it has no validated criteria and does not determine the action.</p>
      <p>Detection and action are separate on purpose. <b>Detection</b> says whether the check runs automatically (<b>full</b>) or only when its prerequisites are declared (<b>conditional</b>); it says nothing about what happens to the data. The <b>default action</b> is what the catalog recommends for a finding. <b>Who acts</b> says who carries it out: only the entries the cleaning policy lists are applied by the cleaning step, and only after a designated reviewer approves the plan; every other finding is flagged for a person to review and decide, and a probable or possible finding is never deleted automatically.</p>
    </div>
    <div>
      <h2>Evidence tiers</h2>
      <dl>
        <div class="row"><dt>Prior reports</dt> <dd>what published tools, devices, and papers already report about the error.</dd></div>
        <div class="row"><dt>Synthetic fixture</dt> <dd>a 141-row answer-key dataset with injected errors.</dd></div>
        <div class="row"><dt>Verification</dt> <dd>what the repository's tests establish, with the claim boundary quoted from the registry.</dd></div>
      </dl>
    </div>
  </div>

  <div class="helper">
    <h4 class="field-h4" style="font-size:12px;letter-spacing:.08em;text-transform:uppercase;color:var(--muted);margin:0;font-weight:600">Shared helper used by several detectors</h4>
    <pre><code>{helper}</code></pre>
  </div>

  <div class="controls" role="search">
    <input type="search" id="q" placeholder="Search entries, e.g. 401, duplicate, timezone" aria-label="Search entries">
    <div class="chip-group"><span class="lbl">Status</span>
      <button class="chip" data-f="status" data-v="implemented" aria-pressed="false">Implemented</button>
      <button class="chip" data-f="status" data-v="proposed" aria-pressed="false">Proposed</button>
    </div>
    <div class="chip-group"><span class="lbl">Certainty</span>
      <button class="chip" data-f="certainty" data-v="definite" aria-pressed="false">Definite</button>
      <button class="chip" data-f="certainty" data-v="probable" aria-pressed="false">Probable</button>
      <button class="chip" data-f="certainty" data-v="possible" aria-pressed="false">Possible</button>
    </div>
    <button class="chip" id="toggle-code" aria-pressed="true">Show code</button>
    <span class="count" id="count"></span>
  </div>

  {entries}

  <p class="footer">Governed fields (identifier, signature, parameters, action, certainty, severity, status, verification, evidence basis, sources) are rendered from the YAML catalog and registries in this repository. Build: analysis/scripts/render_error_dictionary.py.</p>
</main>
</div>

<script>
(function () {{
  var entries = Array.prototype.slice.call(document.querySelectorAll('.entry'));
  var railRules = Array.prototype.slice.call(document.querySelectorAll('.rail-rule'));
  var domains = Array.prototype.slice.call(document.querySelectorAll('.domain'));
  var q = document.getElementById('q');
  var chips = Array.prototype.slice.call(document.querySelectorAll('.chip[data-f]'));
  var count = document.getElementById('count');
  var active = {{ status: new Set(), certainty: new Set() }};

  function apply() {{
    var term = q.value.trim().toLowerCase();
    var shown = 0, visible = {{}};
    entries.forEach(function (el) {{
      var ok = true;
      if (active.status.size && !active.status.has(el.dataset.status)) ok = false;
      if (ok && active.certainty.size && !active.certainty.has(el.dataset.certainty)) ok = false;
      if (ok && term && el.textContent.toLowerCase().indexOf(term) < 0) ok = false;
      el.classList.toggle('hidden', !ok);
      visible[el.id] = ok;
      if (ok) shown++;
    }});
    railRules.forEach(function (a) {{ a.classList.toggle('hidden', !visible[a.dataset.id]); }});
    domains.forEach(function (d) {{
      var any = d.querySelector('.entry:not(.hidden)');
      d.classList.toggle('hidden', !any);
    }});
    count.textContent = shown === entries.length ? entries.length + ' entries' : shown + ' of ' + entries.length + ' entries';
  }}
  q.addEventListener('input', apply);
  chips.forEach(function (c) {{
    c.addEventListener('click', function () {{
      var set = active[c.dataset.f], v = c.dataset.v;
      if (set.has(v)) set.delete(v); else set.add(v);
      c.setAttribute('aria-pressed', set.has(v) ? 'true' : 'false');
      apply();
    }});
  }});
  var tc = document.getElementById('toggle-code');
  tc.addEventListener('click', function () {{
    var on = tc.getAttribute('aria-pressed') === 'true';
    tc.setAttribute('aria-pressed', on ? 'false' : 'true');
    tc.textContent = on ? 'Hide code' : 'Show code';
    document.body.classList.toggle('hide-code', on);
  }});
  apply();
}})();
</script>
"""


def main():
    out = Path(sys.argv[1]) if len(sys.argv) > 1 else ROOT / "docs" / "error_dictionary" / "cgm_error_dictionary.html"
    data = load_yaml_via_r()
    page = build(data)
    out.parent.mkdir(parents=True, exist_ok=True)
    out.write_text(page, encoding="utf-8")
    # Export the authored layer next to the page so other tools can read it.
    (out.parent / "error_dictionary_entries.json").write_text(
        json.dumps({"domains": DOMAINS, "helper": HELPER, "entries": ENTRIES, "prior_reports": PRIOR_REPORTS,
                    "candidate_rules": CANDIDATE_RULES},
                   indent=2), encoding="utf-8")
    print(f"wrote {out} ({len(page)//1024} KB)")


if __name__ == "__main__":
    main()
