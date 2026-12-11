"""make_deidentification_rules.py (2026-12-10)

Writes deidentification_rules.csv: one row per variable of every file in the public data release, with the
decision applied by 99_export_public_data.do and the reason. The CSV ships with the replication package so a
reader can see what happened to each variable. Reads variable names, types and labels only (pyreadstat
metadataonly); it never reads data values.

Decisions
  REKEY  restaurant identifier, replaced by a release id that keeps the original order (1..N by maquis_id),
         so sorting, randomization inference and bootstrap draws reproduce exactly
  CODE   enumerator name or tablet, replaced by a numeric code
  DROP   identifying (names, phones, coordinates, platform metadata, timestamps), free text, or poster number
  KEEP   everything else

Strings are kept only when an analysis script needs them (STRING_KEEP); every other string is dropped.
Re-run after a cleaning script adds variables, then review the diff of the CSV before exporting.
"""
import csv
import re
from pathlib import Path

import pyreadstat

ROOT = Path(__file__).resolve().parents[2]          # analysis/
OUT = Path(__file__).resolve().parent / "deidentification_rules.csv"

FILES = [
    "processed/2025_baseline_rdy.dta", "processed/2025_endline_rdy.dta",
    "processed/2025_field_study_surveys.dta", "processed/2025_field_study_surveys_anon.dta",
    "processed/2026_followup_rdy.dta", "processed/baseline_rdy.dta",
    "processed/contract_payments_aspaid.dta", "processed/daily_raw_sales.dta",
    "processed/daily_raw_summary.dta", "processed/fieldexperiment_daily.dta",
    "processed/control_distances.dta", "processed/inspections.dta", "data_prolific/prolific_data_rdy.dta",
]
# inspections.dta is written by 02_analysis_inspection_concordance.do: run the full pipeline before this script.

# identifying by name: people, contacts, location, devices, platform metadata, survey timestamps
PII = re.compile(
    r"(^|_)(name|nom|prenom|phone|tel|telephone|contact|numero|whatsapp|momo|gps|lat|latitude|lon|lng|longitude|"
    r"altitude|alt|accuracy|precision|address|adresse|email|photo|image|picture|signature|device|deviceid|imei|"
    r"subscriber|simserial|uuid|instanceid|username|submitter|submission|start|end|starttime|endtime|"
    r"prolific_pid|pid|session|participant_code|ip)($|_)|geopoint|^_index$|^_|^label$", re.I)
# the same stems anywhere in a name (2026-12-10: "phonenumber" in the 2023 survey escaped the word-bounded
# pattern above and was caught only by the value check in the release)
PII_SUBSTR = re.compile(r"phone|gps|latitude|longitude|contact|whatsapp|email|adresse|address|imei|deviceid|"
                        r"signature|photo|image|name$|^nom", re.I)
NOT_PII = {"openness_index", "intention_index", "bio_zoonoses_index",   # outcome indices, matched by "_index"
           "dish_name",                                                  # dish, not a person; matched by "name"
           "_merge",                                                     # merge result kept as in the analysis files
           "day_photo_verified", "day_added_from_photo", "photo_cat"}    # 0/1 data-quality flags, not photos
STRING_KEEP = {"treatment", "wave", "phase", "stop_customer_reaction", "dishes", "motivation_bushmeat", "supply",
               "dish_name", "dish_category_other", "today"}             # today = interview date
DROP_ALWAYS = {"poster_id": "poster number (printed on the poster at the restaurant)",
               "FT_id": "field-team record number, not used",
               # dropped by name in the v1 release (2026-10-28); several escape the pattern above
               "metarootuuid": "platform metadata", "v210": "platform metadata", "v211": "platform metadata",
               "v212": "platform metadata", "written_consent": "consent record", "written_consent_url": "consent record",
               "mobile_money_intro": "mobile-money details", "id_in_session": "platform metadata",
               "time_started_utc": "timestamp", "donation_code": "platform metadata"}
DROP_PREFIX = {"epoch_time_completed": "timestamp"}


def decide(f, v, typ, fmt):
    if v == "maquis_id" or (v == "id" and f.endswith("/baseline_rdy.dta")):
        return "REKEY", "restaurant id -> order-preserving release id"
    if v == "id":
        return "DROP", "survey row index, not used"
    if v in DROP_ALWAYS:
        return "DROP", DROP_ALWAYS[v]
    for pre, why in DROP_PREFIX.items():
        if v.startswith(pre):
            return "DROP", why
    if fmt.lower().startswith("%tc"):
        return "DROP", "timestamp (date and time of day)"
    if v == "enumerator":
        return "CODE", "enumerator -> numeric code"
    if v not in NOT_PII and (PII.search(v) or PII_SUBSTR.search(v)):
        return "DROP", "identifying (name, contact, location, device, platform metadata or timestamp)"
    if typ == "string" and v not in STRING_KEEP:
        return "DROP", "text not used by any analysis script"
    if typ == "string":
        return "KEEP", "text used by analysis (codes or dish names)"
    return "KEEP", ""


rows = []
for f in FILES:
    _, meta = pyreadstat.read_dta(str(ROOT / f), metadataonly=True)
    for v in meta.column_names:
        typ = meta.readstat_variable_types.get(v, "")
        fmt = meta.original_variable_types.get(v, "") or ""
        d, r = decide(f, v, typ, fmt)
        rows.append({"file": Path(f).name, "variable": v, "type": typ,
                     "label": (meta.column_names_to_labels.get(v) or "")[:100], "decision": d, "reason": r})

with open(OUT, "w", newline="", encoding="utf-8") as fh:
    w = csv.DictWriter(fh, fieldnames=list(rows[0]))
    w.writeheader()
    w.writerows(rows)

counts = {}
for r in rows:
    counts.setdefault(r["file"], {}).setdefault(r["decision"], 0)
    counts[r["file"]][r["decision"]] += 1
for f, c in counts.items():
    print(f"{f:40} {c}")
print("Wrote", OUT)
