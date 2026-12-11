"""build_package.py (2026-12-10)

Assembles the public replication package in 05_data_release/replication_v2/ from the working analysis
folder. It copies only what the pipeline runs:
  - run.do and every do-file it calls (followed recursively through `do "$working_ANALYSIS/scripts/..."`);
  - the bundled Stata packages (scripts/libraries/);
  - scripts/r/run_all_figures.R, every R script it lists, theme_maquis.R and any file those source();
  - the Python figure scripts the R master calls;
  - the de-identification rules and the scripts that write them (scripts/replication/);
  - static images the SI shows but no script makes (the two posters), into results/figures/.
The data (data/) are written separately by scripts/99_export_public_data.do. Nothing is deleted in the
working folder; the package folder is rebuilt from scratch except data/.

Usage: python scripts/replication/build_package.py   (from analysis/)
"""
import re
import shutil
from pathlib import Path

A = Path(__file__).resolve().parents[2]                       # analysis/
STAGE = (A / ".." / ".." / ".." / "05_data_release" / "replication_v2").resolve()
S = A / "scripts"
STATIC_FIGURES = ["poster_final_french.png", "poster_final_english.png"]
DO_CALL = re.compile(r'do\s+"\$working_ANALYSIS/scripts/([^"]+\.do)"')
SOURCE = re.compile(r'source\(\s*"([^"]+\.R)"')

# 1. do-files reachable from run.do
todo, dofiles = [A / "run.do"], set()
while todo:
    f = todo.pop()
    for line in f.read_text(encoding="utf-8", errors="ignore").splitlines():
        if line.lstrip().startswith(("*", "//")):
            continue
        for m in DO_CALL.finditer(line):
            p = S / m.group(1)
            if p not in dofiles:
                assert p.exists(), f"run.do calls a missing file: {p}"
                dofiles.add(p)
                todo.append(p)
dofiles.add(S / "99_export_public_data.do")                   # de-identification code, run by the authors
# Cleaning scripts (01_*) are shipped to be read: they need the restricted raw data, so the public run skips
# them (run.do, PUBLIC). Not shipped: the follow-up contract allocation (locked lottery on internal ids, no
# result) and the legacy Stata map (coordinates); both are skipped in the public run.
NOT_SHIPPED = {"03_followup_wta_allocation.do", "03_study_site_map.do"}
dofiles = {f for f in dofiles if f.name not in NOT_SHIPPED}

# Refuse to build if shipped code holds a name, phone number or coordinate as text.
IDENT = re.compile(r'(maquis_name|contact_name|phone\w*|name_you|owner_name)\s*==?\s*"[^"]+"'
                   r'|\+225|\b0[1-9][0-9]{8}\b|\b-?[45]\.[0-9]{4,}\b')

# 2. R scripts listed in run_all_figures.R, plus sourced helpers
master = S / "r" / "run_all_figures.R"
mtxt = master.read_text(encoding="utf-8")
block = mtxt[mtxt.index("scripts <- c("):]
block = block[:block.index("\n)")]                            # the list closes with ")" on its own line
rfiles = {S / "r" / n for n in re.findall(r'"([A-Za-z0-9_]+\.R)"', block)} | {master, S / "r" / "theme_maquis.R"}
todo = list(rfiles)
while todo:
    f = todo.pop()
    for n in SOURCE.findall(f.read_text(encoding="utf-8", errors="ignore")):
        p = S / "r" / n
        if p.exists() and p not in rfiles:
            rfiles.add(p)
            todo.append(p)
rfiles |= set((S / "r").glob("extract_yopougon_*.R"))           # wrote the consumer extracts (authors only)
pyfiles = {S / n for n in re.findall(r'"([A-Za-z0-9_]+\.py)"', mtxt[mtxt.index("for (py in"):])}

bad = [f.name for f in dofiles | rfiles | pyfiles if IDENT.search(f.read_text(encoding="utf-8", errors="ignore"))]
if bad:
    raise SystemExit(f"Identifying text in code, not building: {sorted(bad)} (counts only; fix the lines first)")

# Refuse user-specific paths (added 2026-12-10: two R scripts read and wrote the authors' project folder through
# USERPROFILE, so the public test run silently used the full project's data instead of the package's).
USERPATH = re.compile(r"USERPROFILE|Nextcloud|Dropbox|[A-Za-z]:[/\\]+Users|/home/|istei", re.I)
upath = [f.name for f in dofiles | rfiles | pyfiles | {A / "run.do"}
         if USERPATH.search(f.read_text(encoding="utf-8", errors="ignore"))]
if upath:
    raise SystemExit(f"User-specific paths in code, not building: {sorted(upath)}")

# Value check on the released data, independent of the variable-name rules (added 2026-12-10 after a column
# named "phonenumber" passed the name rules): no numeric column with phone-sized values or Abidjan
# coordinates, and no text longer than 60 characters (dish names are at most 53). Prints names only.
import pandas as pd
problems = []
for p in sorted((STAGE / "data").glob("*.dta")):
    d = pd.read_stata(p, convert_categoricals=False)
    for c in d.columns:
        x = d[c]
        if x.dtype == object:
            if x.astype(str).str.len().max() > 60:
                problems.append(f"{p.name}:{c} long text")
        elif pd.api.types.is_numeric_dtype(x) and c != "sales_date":
            if ((x.abs() >= 1e7) & (x.abs() < 1e11)).any():
                problems.append(f"{p.name}:{c} phone-sized values")
            if x.between(5.2, 5.5).mean() > 0.5 or x.between(-4.2, -3.9).mean() > 0.5:
                problems.append(f"{p.name}:{c} coordinate-like values")
if problems:
    raise SystemExit("Released data fail the value check, not building: " + "; ".join(problems))

# 3. assemble (data/ is kept: the export script writes it)
STAGE.mkdir(parents=True, exist_ok=True)
for sub in ("scripts", "results"):
    if (STAGE / sub).exists():
        shutil.rmtree(STAGE / sub)
shutil.copy2(A / "run.do", STAGE / "run.do")
for f in sorted(dofiles | rfiles | pyfiles):
    dest = STAGE / f.relative_to(A)
    dest.parent.mkdir(parents=True, exist_ok=True)
    shutil.copy2(f, dest)
shutil.copytree(S / "libraries", STAGE / "scripts" / "libraries")
rep = STAGE / "scripts" / "replication"
rep.mkdir(parents=True, exist_ok=True)
for n in ("deidentification_rules.csv", "make_deidentification_rules.py", "build_package.py"):
    shutil.copy2(S / "replication" / n, rep / n)
(STAGE / "results" / "figures").mkdir(parents=True, exist_ok=True)
for n in STATIC_FIGURES:
    shutil.copy2(A / "results" / "figures" / n, STAGE / "results" / "figures" / n)

print(f"do-files {len(dofiles)}, R scripts {len(rfiles)}, Python {len(pyfiles)} -> {STAGE}")
for f in sorted(dofiles | rfiles | pyfiles):
    print("  ", f.relative_to(A).as_posix())
