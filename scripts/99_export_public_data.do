*-----------------------------------------------
* 99_export_public_data.do (v2, 2026-12-10)
* De-identified data for the public replication package: v2.0 of the Zenodo record
* 10.5281/zenodo.23734932 (GitHub IvoSteimanis/wildmeat-contracts-data). v1 of this script (2026-10-28,
* five reshaped datasets without code) is in the git history.
*
* What it does
*   For every cleaned file the analysis reads, it writes a de-identified copy with the SAME file name and
*   the SAME variable names, so the analysis runs unchanged from the released data (run.do, PUBLIC mode).
*   Each variable gets the decision recorded in scripts/replication/deidentification_rules.csv, which
*   make_deidentification_rules.py writes (one row per variable, with the reason):
*     REKEY  restaurant id -> release id 1..N in the order of the original id. The order is kept so that
*            sorting, randomization inference and bootstrap draws reproduce exactly. The key from release
*            id to field id is saved privately (processed/release_id_map_v2.dta) and never released.
*     CODE   enumerator -> numeric code 1..K
*     DROP   identifying, timestamp, platform metadata, free text, poster number
*     KEEP   unchanged
*   One derived variable is added where a survey start time exists: interviewed (start time recorded),
*   which replaces the timestamp in the sample-flow counts.
* Safety checks (the script stops):
*   - a file holds a variable that is not in the rules (new variables must be reviewed first);
*   - a restaurant id has no release id.
*   Value labels attached to identifiers are removed, and label sets no released variable uses are dropped,
*   because a value label can carry a name.
* Run after a full run.do: it reads processed/ as the full run leaves it.
* Output: ../../../05_data_release/replication_v2/data/ (and data/codebooks/)
*-----------------------------------------------
capture log close _all
version 16
clear all
set more off

if "$working_ANALYSIS" == "" {
    if regexm(c(pwd), "[/\\]scripts$") quietly cd ..
    global working_ANALYSIS "`c(pwd)'"
}
capture confirm file "$working_ANALYSIS/processed/fieldexperiment_daily.dta"
if _rc {
    display as error "Project root looks wrong: $working_ANALYSIS"
    exit 601
}
global REL "$working_ANALYSIS/../../../05_data_release/replication_v2"
capture mkdir "$working_ANALYSIS/../../../05_data_release"
capture mkdir "$REL"
capture mkdir "$REL/data"
capture mkdir "$REL/data/codebooks"

local F_processed 2025_baseline_rdy 2025_endline_rdy 2025_field_study_surveys 2025_field_study_surveys_anon ///
    2026_followup_rdy baseline_rdy contract_payments_aspaid daily_raw_sales daily_raw_summary ///
    fieldexperiment_daily control_distances inspections

*--- 0. rules ------------------------------------------------------------------
import delimited using "$working_ANALYSIS/scripts/replication/deidentification_rules.csv", ///
    varnames(1) stringcols(_all) encoding("utf-8") clear
keep file variable decision
tempfile rules
save `rules'
global RULES "`rules'"

*--- 1. release id map: every restaurant id in any released file ---------------
* maquis_id and the 2023 survey id share one number space (2025 recruits were numbered after the 2023 ids).
tempfile ids
clear
set obs 0
gen long key = .
save `ids'
foreach f of local F_processed {
    use "$working_ANALYSIS/processed/`f'.dta", clear
    local v maquis_id
    if "`f'" == "baseline_rdy" local v id
    capture confirm variable `v'
    if _rc continue
    gen long key = `v'
    keep key
    append using `ids'
    save `ids', replace
}
use `ids', clear
drop if missing(key)
duplicates drop key, force
sort key
gen int release_id = _n
save "$working_ANALYSIS/processed/release_id_map_v2.dta", replace
di "PUB release ids: " _N
tempfile map
save `map'
global MAP "`map'"

*--- 2. one file -----------------------------------------------------------------
capture program drop export_one
program define export_one
    args f src
    use "$working_ANALYSIS/`src'/`f'.dta", clear
    gen long __ord = _n

    * rules for this file
    preserve
    use "$RULES", clear
    keep if file == "`f'.dta"
    quietly levelsof variable, local(known) clean
    quietly levelsof variable if decision == "DROP", local(dropv) clean
    quietly levelsof variable if decision == "REKEY", local(rekeyv) clean
    quietly levelsof variable if decision == "CODE", local(codev) clean
    restore
    if "`known'" == "" {
        di as error "PUB `f': no rules for this file"
        exit 459
    }

    * every variable must have a decision
    quietly ds
    local have `r(varlist)'
    local helper __ord
    local have : list have - helper
    local unknown : list have - known
    if "`unknown'" != "" {
        di as error "PUB `f': variables not in the rules (review, then re-run make_deidentification_rules.py): `unknown'"
        exit 459
    }

    * derived flag replacing the interview start time
    capture confirm variable start
    local has_start = (_rc == 0)
    capture confirm variable interviewed
    if `has_start' & _rc {
        gen byte interviewed = !missing(start)
        label variable interviewed "Interview took place (start time recorded; replaces the timestamp)"
    }

    * REKEY: order-preserving release id, same variable name
    foreach v of local rekeyv {
        label values `v'
        gen long key = `v'
        merge m:1 key using "$MAP", keep(master match) nogenerate keepusing(release_id)
        assert !missing(release_id) if !missing(`v')
        replace `v' = release_id
        drop key release_id
        label variable `v' "Restaurant (release id; order of the original id)"
    }

    * CODE: enumerator -> 1..K
    foreach v of local codev {
        egen int __c = group(`v')
        drop `v'
        rename __c `v'
        label variable `v' "Enumerator (numeric code)"
    }

    * DROP
    local ndrop : word count `dropv'
    foreach v of local dropv {
        capture drop `v'
    }

    sort __ord
    drop __ord

    * value labels: drop every set no remaining variable uses; drop notes and characteristics
    quietly label dir
    local alllab `r(names)'
    local used
    foreach v of varlist _all {
        local l : value label `v'
        if "`l'" != "" local used `used' `l'
    }
    local used : list uniq used
    local unused : list alllab - used
    if "`unused'" != "" label drop `unused'
    capture notes drop _all
    foreach v of varlist _all {
        local cl : char `v'[]
        foreach c of local cl {
            char `v'[`c']
        }
    }
    local cl : char _dta[]
    foreach c of local cl {
        char _dta[`c']
    }

    quietly describe
    di "PUB `f': " r(N) " obs, " r(k) " vars kept, `ndrop' dropped, rekeyed: `rekeyv'"
    save "$REL/data/`f'.dta", replace
    preserve
    describe, replace clear
    keep name type varlab vallab
    export delimited using "$REL/data/codebooks/`f'_codebook.csv", replace
    restore
end

foreach f of local F_processed {
    export_one `f' processed
}
export_one prolific_data_rdy data_prolific

* Yopougon consumer extracts of the 2024 consumer survey (companion paper), already without identifiers:
*   yopougon_consumers_2024: site code and whether the respondent ate wild meat in the past 30 days
*   yopougon_appeal_2024:    the nine 1-5 appeal items (IS decision 2026-12-10)
foreach f in yopougon_consumers_2024 yopougon_appeal_2024 {
    use "$working_ANALYSIS/data_consumer/`f'.dta", clear
    save "$REL/data/`f'.dta", replace
    describe, replace clear
    keep name type varlab vallab
    export delimited using "$REL/data/codebooks/`f'_codebook.csv", replace
}

*--- 3. checks on what was written ------------------------------------------------
local released : dir "$REL/data" files "*.dta"
foreach f of local released {
    use "$REL/data/`f'", clear
    foreach v in maquis_name contact_name phone_number phone_number_mm latitude longitude gps_coord ///
        start end deviceid poster_id label participant_code prolific_pid {
        capture confirm variable `v'
        if !_rc {
            di as error "PUB identifying variable still present in `f': `v'"
            exit 459
        }
    }
}
di "PUB released files: `: word count `released''"
di "MARKER_DONE"
