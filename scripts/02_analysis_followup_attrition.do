*-----------------------------------------------
* 02_analysis_followup_attrition.do  (2026-10-22)
* EXPLORATORY. Selective response at the 12-month follow-up: among owners who
* signed their contract, do those interviewed at twelve months differ from
* those not interviewed in their pre-intervention wild meat sales and in how
* much they reduced during the contract and follow-up, and does that pattern
* differ between arms?
* Universe: signers (started_project == 1) in the poster and poster+compensation
*   arms (2025 survey file, baseline wave).
* Responded: fu_consent == 1 in the 2026 follow-up.
* Characteristics:
*   accounting panel (fieldexperiment_daily, has_baseline): baseline-phase means
*     of wild meat dishes/day and any-sale days (%), and the change from
*     baseline to contract and to follow-up in wild meat dishes/day
*   2025 baseline survey: dishes out of 10 with wild meat, dependence (0-10)
* Test: reg x i.arm##i.responded, vce(hc3); report arm-specific responder minus
*   non-responder gaps and the difference between arms.
* OUTPUT: results/estimates/followup_attrition.csv (aggregate only)
*-----------------------------------------------
version 16
* standalone runs only: inside run.do this closed the master log (audit 2026-12-08, B9)
if "$working_ANALYSIS" == "" capture log close _all
if "$working_ANALYSIS" == "" {
    capture confirm file "`c(pwd)'/run.do"
    if _rc quietly cd ".."
    global working_ANALYSIS "`c(pwd)'"
}

* --- accounting characteristics per maquis ---
use maquis_id phase_num has_baseline total_bushmeat_sold_w sold_bushmeat_today_w using ///
    "$working_ANALYSIS/processed/fieldexperiment_daily.dta", clear
keep if has_baseline == 1
gen double any100 = 100 * sold_bushmeat_today_w
collapse (mean) dish = total_bushmeat_sold_w any = any100, by(maquis_id phase_num)
reshape wide dish any, i(maquis_id) j(phase_num)
gen double d_contract = dish2 - dish1
gen double d_followup = dish3 - dish1
keep maquis_id dish1 any1 d_contract d_followup
rename (dish1 any1) (bl_dish bl_any)
tempfile acc
save `acc'

* --- follow-up response ---
use maquis_id fu_consent using "$working_ANALYSIS/processed/2026_followup_rdy.dta", clear
keep if fu_consent == 1
bys maquis_id: keep if _n == 1
gen byte responded = 1
keep maquis_id responded
tempfile fu
save `fu'

* --- universe: signers, baseline survey ---
use maquis_id wave2 participation started_project share_bushmeat1 importance_bushmeat ///
    using "$working_ANALYSIS/processed/2025_field_study_surveys.dta", clear
keep if wave2 == 1 & inlist(participation, 1, 2) & started_project == 1
gen byte arm = participation == 2
merge 1:1 maquis_id using `fu', keep(master match) nogenerate
replace responded = 0 if missing(responded)
merge 1:1 maquis_id using `acc', keep(master match) nogenerate
tab arm responded

tempname pf
tempfile out
postfile `pf' str24 var str24 arm double(n_resp n_nonresp mean_resp mean_nonresp gap p_gap diff_gap p_diff_gap) using `out', replace
foreach v in bl_dish bl_any d_contract d_followup share_bushmeat1 importance_bushmeat {
    quietly reg `v' i.arm##i.responded, vce(hc3)
    local dg = _b[1.arm#1.responded]
    local pdg = 2 * ttail(e(df_r), abs(_b[1.arm#1.responded] / _se[1.arm#1.responded]))
    quietly lincom 1.responded
    local g0 = r(estimate)
    local p0 = r(p)
    quietly lincom 1.responded + 1.arm#1.responded
    local g1 = r(estimate)
    local p1 = r(p)
    forvalues a = 0/1 {
        quietly sum `v' if arm == `a' & responded == 1
        local nr = r(N)
        local mr = r(mean)
        quietly sum `v' if arm == `a' & responded == 0
        local nn = r(N)
        local mn = r(mean)
        local al = cond(`a' == 1, "Poster+compensation", "Poster")
        if `a' == 1 post `pf' ("`v'") ("`al'") (`nr') (`nn') (`mr') (`mn') (`g1') (`p1') (`dg') (`pdg')
        else        post `pf' ("`v'") ("`al'") (`nr') (`nn') (`mr') (`mn') (`g0') (`p0') (.) (.)
    }
}
postclose `pf'
use `out', clear
export delimited using "$working_ANALYSIS/results/estimates/followup_attrition.csv", replace
di "FUATTR_DONE"
