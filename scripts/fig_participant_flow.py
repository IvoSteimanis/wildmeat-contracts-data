"""fig_participant_flow.py (2026-10-28)

Participant flow diagram (CONSORT style) for the SI, requested by BV (27 Oct comment on the attrition section).
Counts come from results/estimates/sample_waterfall_counts.csv (written by scripts/_audit_waterfall.do, run in
run.do; regenerated 2026-10-19 after the data freeze). Counts not in that table are set in MANUAL below, each with
its source; confirm them before the figure enters the SI.
Writes results/figures/fig_participant_flow.png (600 dpi, no title or notes); the .tex source is kept in
results/intermediate/, the PDF is deleted (PNG-only rule).
Usage (from analysis/): python scripts/fig_participant_flow.py
"""
import csv, shutil, subprocess, tempfile
from pathlib import Path

ROOT = Path(__file__).resolve().parents[1]
CSV = ROOT / "results" / "estimates" / "sample_waterfall_counts.csv"
OUT_PNG = ROOT / "results" / "figures" / "fig_participant_flow.png"
OUT_TEX = ROOT / "results" / "intermediate" / "fig_participant_flow.tex"

rows = {}
with open(CSV, encoding="utf-8") as f:
    for r in csv.DictReader(f):
        rows[(r["metric"], r["group"])] = float(r["value"])


def n(metric, group):
    return int(round(rows[(metric, group)]))


N = dict(
    base=n("baseline interviewed", "all"),                       # 416 (2026-11-25; was consented 427)
    sellers=n("baseline consented wild-meat vendors", "all"),    # 172 = 161 interviewed + 11 recruited
    sellers_int=n("baseline interviewed wild-meat vendors", "all"),
    recr=n("recruited sellers never interviewed", "all"),
    np=n("baseline vendors by assignment", "part=0"),
    off_c=n("offered contract (baseline rows)", "part=1"), off_t=n("offered contract (baseline rows)", "part=2"),
    sign_c=n("accepted+started contract", "part=1"), sign_t=n("accepted+started contract", "part=2"),
    nosign_c=n("did not start contract", "part=1"), nosign_t=n("did not start contract", "part=2"),
    acc_c=n("accounting design maquis", "control"), acc_t=n("accounting design maquis", "treatment"),
    est_c=n("estimation sample maquis", "control"), est_t=n("estimation sample maquis", "treatment"),
    base_all=n("maquis with pre-contract days", "all"),
    fu_np=n("followup consented by group", "part=0"), fu_c=n("followup consented by group", "part=1"),
    fu_t=n("followup consented by group", "part=2"),
)
# Follow-up counts: cross-tab 2026-10-28 of the target list (02_instruments/.../master_maquis_list.csv,
# participation_status only) with 2026_followup_rdy.dta (fu_consent) and the 2025 baseline file (participation,
# started_project); counts only. Target list 164 = 95 baseline_only + 33 treatment + 24 control (23 started, 1
# withdrew) + 12 workshop_only (attended, did not start; new ids 703+, not linkable to baseline). Interviewed: 33
# baseline_only, 26 treatment, 18 control (all started), 2 workshop_only (classified by self-report: 1 non-participant,
# 1 poster), giving the analysis groups 34 / 26 / 19.
MANUAL = dict(
    tgt_np=95, tgt_ws=12, tgt_c=24, tgt_c_started=22, tgt_t=33, tgt_t_started=32,
    # started = handed in accounting records since 2026-12-07 (IS): 617 (control list) and 593 (treatment list)
    # were targeted as starters but count as non-starters now
    int_np=35, int_ws=2, int_c=18, int_t=26,   # int_np 33 -> 35 on 2026-12-09: the follow-up dedup fix (audit B3)
                                               # recovered the completed interviews of 53 and 562, both baseline_only
    stop_t=2,     # treatment maquis that stopped reporting after contract week 2 (fieldexperiment_daily.dta, 23 Oct)
)
N.update(MANUAL)
assert N["off_c"] + N["off_t"] + N["np"] == N["sellers"] == N["sellers_int"] + N["recr"]
assert N["sign_c"] + N["nosign_c"] == N["off_c"] and N["sign_t"] + N["nosign_t"] == N["off_t"]
N["noacc_c"], N["noacc_t"] = N["sign_c"] - N["acc_c"], N["sign_t"] - N["acc_t"]
# 2026-12-07 (IS): main model = pre-registered model without the baseline-mean covariate, so every
# restaurant that started is in the estimation sample; 279 (P+C) has no pre-contract records
assert N["acc_c"] == N["est_c"] and N["acc_t"] == N["est_t"]
N["nobase_t"] = N["acc_c"] + N["acc_t"] - N["base_all"]
assert N["nobase_t"] == 1
N["att"] = N["off_c"] + N["off_t"]
N["ws_rand"] = N["tgt_ws"] - 1   # drop the 1 non-eligible attendee (did not sell wild meat; targeted, not interviewed:
                                 # both interviewed workshop_only owners were randomized, checked 2026-10-28)
assert N["ws_rand"] + (N["tgt_c"] - N["tgt_c_started"]) + (N["tgt_t"] - N["tgt_t_started"]) == N["nosign_c"] + N["nosign_t"]
assert N["noacc_c"] == 0 and N["noacc_t"] == 0   # every starter handed in records (definition)
assert N["tgt_np"] + N["tgt_ws"] + N["tgt_c"] + N["tgt_t"] == 164
assert N["int_np"] + N["int_ws"] + N["int_c"] + N["int_t"] == N["fu_np"] + N["fu_c"] + N["fu_t"] == 81
# Resolved 2026-10-28 (Project_participation_summary, Google Drive 08_maquis_data; IS): 74 workshop attendees, 68
# baseline sellers randomized, 6 not eligible and not offered a contract (outside the 172-seller flow; caption only).
# Non-starters 3 compensation / 9 poster as recorded; 4 / 8 by the offer as randomized since 2026-11-25 (628 was
# offered poster + compensation, refused, and was switched to the poster contract; 01_2_clean_baseline2025.do).
# All 68 signed at the workshop (contract_takeup.xlsx, contract_accepted = 1), so the non-starters withdrew.
# workshop_only (12) on the follow-up list = 11 randomized non-starters (the 12th, a poster withdrawal, is on the
# control list) + 1 non-eligible attendee, who was targeted but not interviewed.

TEX = r"""\documentclass[tikz,border=4pt]{standalone}
\usepackage[T1]{fontenc}
\usepackage[scaled=0.92]{helvet}
\renewcommand{\familydefault}{\sfdefault}
\usetikzlibrary{positioning,arrows.meta}
\begin{document}
\begin{tikzpicture}[
  box/.style={draw, rounded corners=1.5pt, align=center, font=\footnotesize, text width=3.6cm, inner sep=4pt, fill=white},
  wide/.style={box, text width=7.4cm},
  ex/.style={draw, dashed, align=left, font=\scriptsize, text width=2.5cm, inner sep=3pt, fill=gray!8},
  hd/.style={align=center, font=\footnotesize\bfseries, text width=3.6cm, fill=white, inner sep=2pt},
  ar/.style={-{Stealth[length=2mm]}, semithick},
  node distance=6mm and 4mm]
% columns: x = 0 (non-participants), 5.6 (poster + compensation), 11.2 (poster)
\node[wide] (base) at (5.6,0) {<base> restaurant owners interviewed in the baseline survey (2025)\\<sellers_int> sold wild meat; <recr> more sellers recruited through other owners};
\node[box] (np) at (0,-2) {<np> did not attend the\\accounting workshop};
\node[wide] (att) at (8.4,-2) {<att> attended the workshop and were\\randomly assigned a contract offer};
\draw[ar] (base.south) -- ++(0,-0.45) -| (np.north);
\draw[ar] (base.south) -- ++(0,-0.45) -| (att.north);
\node[box] (oft) at (5.6,-4.3) {<off_t> offered the poster +\\compensation contract};
\node[box] (ofc) at (11.2,-4.3) {<off_c> offered the\\poster contract};
\draw[ar] (att.south) -- ++(0,-0.45) -| (oft.north);
\draw[ar] (att.south) -- ++(0,-0.45) -| (ofc.north);
\node[hd] at (0,-3.35) {Non-participants};
\node[hd] at (5.6,-3.35) {Poster + compensation};
\node[hd] at (11.2,-3.35) {Poster};
\node[box, anchor=north] (sgt) at (5.6,-6.35) {\textbf{<est_t> started (handed in}\\\textbf{accounting records)}\\= estimation sample\\(<stop_t> stopped reporting after\\contract week 2; <nobase_t> without\\pre-contract records)};
\node[box, anchor=north] (sgc) at (11.2,-6.35) {\textbf{<est_c> started (handed in}\\\textbf{accounting records)}\\= estimation sample};
\draw[ar] (oft) -- (sgt); \draw[ar] (ofc) -- (sgc);
\coordinate (ext) at (5.6,-5.45); \coordinate (exc) at (11.2,-5.45);
\node[ex, right=3mm of ext, xshift=8mm] (xt1) {<nosign_t> signed, then did\\not start (no\\accounting records)};
\node[ex, right=3mm of exc, xshift=8mm] (xc1) {<nosign_c> signed, then did\\not start (no\\accounting records)};
\draw[ar] (ext) -- (xt1); \draw[ar] (exc) -- (xc1);
\draw[densely dotted, gray] (-1.8,-10.2) -- (13.6,-10.2);
\node[font=\footnotesize\itshape, fill=white, inner sep=2pt] at (2.8,-10.2) {One-year follow-up survey (2026)};
\node[box] (tnp) at (0,-11.2) {<tgt_np> non-participant sellers\\+ <ws_rand> workshop attendees\\who did not start};
\node[box] (tt) at (5.6,-11.2) {<tgt_t> targeted\\(<tgt_t_started> who started, 1 who did not)};
\node[box] (tc) at (11.2,-11.2) {<tgt_c> targeted\\(<tgt_c_started> who started, 2 who did not)};
\node[box] (inp) at (0,-13.1) {\textbf{<int_np> + <int_ws> interviewed}};
\node[box] (it) at (5.6,-13.1) {\textbf{<int_t> interviewed}};
\node[box] (ic) at (11.2,-13.1) {\textbf{<int_c> interviewed}};
\draw[ar] (tnp) -- (inp); \draw[ar] (tt) -- (it); \draw[ar] (tc) -- (ic);
\end{tikzpicture}
\end{document}
"""
for k, v in N.items():
    TEX = TEX.replace("<" + k + ">", str(v))
assert "<" not in TEX.replace("<=", ""), "unfilled placeholder"
TEX = TEX.replace(r"\usetikzlibrary{positioning,arrows.meta}", r"\usetikzlibrary{positioning,arrows.meta,calc}")

OUT_TEX.parent.mkdir(parents=True, exist_ok=True)
OUT_TEX.write_text(TEX, encoding="utf-8")
with tempfile.TemporaryDirectory() as tmp:
    t = Path(tmp) / "flow.tex"
    t.write_text(TEX, encoding="utf-8")
    r = subprocess.run(["pdflatex", "-interaction=nonstopmode", "-halt-on-error", t.name], cwd=tmp,
                       capture_output=True, text=True, encoding="utf-8", errors="replace")
    if r.returncode:
        print(r.stdout[-2500:])
        raise SystemExit("pdflatex failed")
    subprocess.run(["pdftoppm", "-png", "-r", "600", "-singlefile", "flow.pdf", "flow"], cwd=tmp, check=True)
    OUT_PNG.parent.mkdir(parents=True, exist_ok=True)
    shutil.copy2(Path(tmp) / "flow.png", OUT_PNG)
print("wrote", OUT_PNG.relative_to(ROOT), {k: N[k] for k in ("sellers", "att", "est_t", "est_c", "fu_np", "fu_t", "fu_c")})
