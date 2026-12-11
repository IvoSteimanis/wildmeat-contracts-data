*==============================================================================
* 00_labels.do -- display labels for every Stata-written table, defined ONCE
* (naming convention IS 2026-11-02; mirrors PERIOD_LAB / ARM_LAB in r/theme_maquis.R)
*
* Periods:  pre-contract / contract / post-contract period
* Arms:     poster / poster + compensation
*
* DISPLAY ONLY. Value labels and posted data keys ("Baseline", "Contract",
* "Follow-up", "Control", "Treatment") are NOT changed: they flow into the CSVs
* in results/estimates/ that the R scripts match on (period_code() in
* theme_maquis.R covers periods, but arm keys are matched literally). Tables map
* a key to its display text at the moment they write the .tex file.
*
* Called by run.do before any analysis script; scripts that use it also load it
* themselves when run standalone (guard: if "$LAB_T" == "" do .../00_labels.do).
*==============================================================================

* periods, short (Period column of the robustness tables) and long (regressors)
global LAB_PRE_S   "Pre-contract"
global LAB_CON_S   "Contract"
global LAB_POST_S  "Post-contract"
global LAB_PRE     "Pre-contract period"
global LAB_CON     "Contract period"
global LAB_POST    "Post-contract period"

* arms
global LAB_C       "Poster"
global LAB_T       "Poster + compensation"
global LAB_NP      "Non-participants"

* covariate of the ANCOVA specification
global LAB_PREMEAN "Avg. pre-contract outcome"

* The key -> label mapping is the ado file scripts/libraries/stata/l/lab_period.ado (on the local adopath),
* not a program defined here: most scripts start with -clear all-, which drops in-memory programs but keeps
* these globals. The ado reloads this file itself if the globals are empty.
