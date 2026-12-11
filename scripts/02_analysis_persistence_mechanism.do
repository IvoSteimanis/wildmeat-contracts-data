*-----------------------------------------------
* 02_analysis_persistence_mechanism.do
* Association between still selling wild meat at 12 months and two
* post-intervention practices: record keeping, and trade-association membership.
* (Phase 3; relates to WCERE conference item 6 and the persistence discussion)
*
* DESCRIPTIVE ONLY. NOT A MECHANISM TEST. Read this before using the output.
*
*   Both moderators are measured at the 12-month follow-up, which is AFTER the
*   intervention. Splitting an outcome by a post-treatment variable conditions
*   on a collider: owners who still keep books are plausibly more organised or
*   better capitalised, and the same unobserved traits plausibly drive whether
*   they stopped selling. The resulting association can differ from the causal
*   effect in magnitude and even in sign.
*
*   The obvious repair is unavailable. 2025_baseline_rdy.dta contains no
*   baseline record-keeping or association-membership item (only
*   no_accounting_training, n=42), so there is no pre-treatment analogue to
*   substitute.
*
*   Cells are small. Report exact counts everywhere and never a bare share.
*
*   Decision: report as a descriptive cross-tab in the SI, explicitly
*   non-causal (IS, 2026-07-31).
*
* CODING (2026 XLSForm, list "records"):
*   record_keeping 1 Every day, 2 Most days, 3 Sometimes, 4 Rarely, 5 Never.
*   The form's own skip logic branches at 1-3 vs 4-5, and record_keeping_method
*   was fielded to exactly the 18 who answered 1-3, so that dichotomy is the
*   instrument's, not ours.
*   association_member 0/1. bushmeat_current_check 0/1 (1 = still selling).
*
* INPUT:  $working_ANALYSIS/processed/2026_followup_rdy.dta
*         $working_ANALYSIS/processed/2025_field_study_surveys.dta (arm)
* OUTPUT: $working_ANALYSIS/results/estimates/persistence_mechanism.csv
*         $working_ANALYSIS/results/tables/persistence_mechanism.tex  (SI S15)
*-----------------------------------------------

*--- resolve working dir (standalone-safe) ---------------------------------
if "$working_ANALYSIS" == "" {
    local sd = c(pwd)
    global working_ANALYSIS "`sd'"
}
di as text "working_ANALYSIS = $working_ANALYSIS"

use "$working_ANALYSIS/processed/2026_followup_rdy.dta", clear

* --- Bring in the randomized arm ------------------------------------------
* The follow-up file carries only participation_recall, which is the owner's
* own recollection of which group they were in. Recall error would be
* correlated with the outcome, so the arm is merged from the 2025 assignment
* file instead, as in 02_analysis_customer_reactions.do.
preserve
    use "$working_ANALYSIS/processed/2025_field_study_surveys.dta", clear
    keep maquis_id participation started_project
    bys maquis_id: keep if _n == 1
    tempfile assign
    save `assign', replace
restore

merge m:1 maquis_id using `assign', keep(master match) nogenerate

* --- Define the analysis sample and variables ------------------------------
gen byte still_selling = bushmeat_current_check
gen byte keeps_records = record_keeping <= 3 if !missing(record_keeping)
label define keeprec 0 "Rarely or never" 1 "Sometimes or more", replace
label values keeps_records keeprec

* randomized arms only: participation 1 = control, 2 = treatment.
* Non-participants are excluded because they were never randomized.
gen byte insample = !missing(still_selling) & !missing(participation) & ///
                     participation > 0

di _n "{hline 70}"
di as result "SAMPLE"
di "{hline 70}"
quietly count if !missing(still_selling)
di "Followed up with the outcome observed        : " r(N)
quietly count if insample
di "  of which randomized (control or treatment) : " r(N)
quietly count if insample & !missing(keeps_records)
di "  with record keeping observed               : " r(N)
quietly count if insample & !missing(association_member)
di "  with association membership observed       : " r(N)

tempname pf
postfile `pf' str28 moderator str24 level double(n still n_still share lo hi) ///
    using "$working_ANALYSIS/results/estimates/persistence_mechanism.dta", replace

* --- Panel A: record keeping ----------------------------------------------
di _n "{hline 70}"
di as result "STILL SELLING AT 12 MONTHS, BY RECORD KEEPING (descriptive)"
di "{hline 70}"
tab keeps_records still_selling if insample, row

forvalues g = 0/1 {
    quietly count if insample & keeps_records == `g'
    local n = r(N)
    quietly count if insample & keeps_records == `g' & still_selling == 1
    local k = r(N)
    if `n' > 0 {
        quietly cii proportions `n' `k'
        local lb : label keeprec `g'
        di "  " %-20s "`lb'" ": " %2.0f `k' "/" %2.0f `n' " = " %5.1f 100*r(proportion) ///
           "%  [" %5.1f 100*r(lb) ", " %5.1f 100*r(ub) "]"
        post `pf' ("Keeps written records") ("`lb'") (`n') (`k') (`k') ///
            (r(proportion)) (r(lb)) (r(ub))
    }
}
quietly tab keeps_records still_selling if insample, exact
di "  Fisher exact p = " %5.3f r(p_exact)
local p_rec = r(p_exact)

* --- Panel B: association membership ---------------------------------------
di _n "{hline 70}"
di as result "STILL SELLING AT 12 MONTHS, BY ASSOCIATION MEMBERSHIP (descriptive)"
di "{hline 70}"
tab association_member still_selling if insample, row

forvalues g = 0/1 {
    quietly count if insample & association_member == `g'
    local n = r(N)
    quietly count if insample & association_member == `g' & still_selling == 1
    local k = r(N)
    if `n' > 0 {
        quietly cii proportions `n' `k'
        local lb = cond(`g' == 0, "Not a member", "Member")
        di "  " %-20s "`lb'" ": " %2.0f `k' "/" %2.0f `n' " = " %5.1f 100*r(proportion) ///
           "%  [" %5.1f 100*r(lb) ", " %5.1f 100*r(ub) "]"
        post `pf' ("Trade association member") ("`lb'") (`n') (`k') (`k') ///
            (r(proportion)) (r(lb)) (r(ub))
    }
}
quietly tab association_member still_selling if insample, exact
di "  Fisher exact p = " %5.3f r(p_exact)
local p_assoc = r(p_exact)

postclose `pf'

* --- Export ----------------------------------------------------------------
preserve
use "$working_ANALYSIS/results/estimates/persistence_mechanism.dta", clear
export delimited using "$working_ANALYSIS/results/estimates/persistence_mechanism.csv", replace
list, noobs separator(0)

local BS = char(92)
local PC = char(37)

tempname tex
file open `tex' using "$working_ANALYSIS/results/tables/persistence_mechanism.tex", ///
    write replace text

file write `tex' "`BS'begin{tabular}{lrrc}" _n
file write `tex' "`BS'toprule" _n
file write `tex' " & & Still selling & Share still `BS'`BS'" _n
file write `tex' "Group & Restaurants & after one year & selling (95`BS'`PC' CI) `BS'`BS'" _n
file write `tex' "`BS'midrule" _n

local prevmod ""
local N = _N
forvalues i = 1/`N' {
    local mod = moderator[`i']
    local lev = level[`i']
    if "`mod'" != "`prevmod'" {
        if `i' > 1 file write `tex' "`BS'addlinespace" _n
        file write `tex' "`BS'multicolumn{4}{l}{`BS'textit{`mod'}} `BS'`BS'" _n
    }
    local prevmod "`mod'"

    local nn = trim(string(n[`i'],       "%12.0f"))
    local kk = trim(string(n_still[`i'], "%12.0f"))
    local sh = trim(string(100*share[`i'], "%12.1f"))
    local lo = trim(string(100*lo[`i'],  "%12.1f"))
    local hi = trim(string(100*hi[`i'],  "%12.1f"))
    file write `tex' "`BS'quad `lev' & `nn' & `kk' & `sh'`BS'`PC' [`lo', `hi'] `BS'`BS'" _n
}

file write `tex' "`BS'bottomrule" _n
file write `tex' "`BS'end{tabular}" _n
file close `tex'
restore

di _n "Fisher exact p: record keeping = " %5.3f `p_rec' ///
      ", association = " %5.3f `p_assoc'
di "Persistence mechanism -> results/estimates/persistence_mechanism.csv"
di "                     -> results/tables/persistence_mechanism.tex"
di "MARKER_DONE"
