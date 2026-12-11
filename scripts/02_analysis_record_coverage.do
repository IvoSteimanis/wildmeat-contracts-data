*-----------------------------------------------
* 02_analysis_record_coverage.do
* Accounting-record coverage by arm and phase (descriptive; not pre-registered).
* For the attrition paragraph in Methods and the SI attrition section
* (IS 2026-11-25: "describe attrition (fully, partly) and what this means for the
* sample that we use for estimation").
*
* INPUT:  processed/fieldexperiment_daily.dta
* OUTPUT: results/estimates/record_coverage.csv
*           metric, arm (0 poster / 1 P+C / . all), phase (1 pre / 2 contract / 3 post),
*           estimate, conf_low, conf_high, p
*
* Unit: restaurant x project week (7-day blocks from 12 May 2025; weeks 1-2 pre-
* contract, 3-6 contract, 7-8 post-contract). Sample: the 53 restaurants of the
* estimation sample. A week without any record counts as 0 recorded days, so the
* two restaurants that stopped after two contract weeks contribute zeros for their
* remaining weeks. Days without a record cannot be split into closed days and
* missing logbooks; the text calls them "days without a record".
*
* The arm comparison (P+C minus poster, change from pre-contract to contract and
* to post-contract in recorded days per week) checks whether compensated owners
* recorded fewer days once recording a wild meat sale could cost them a payment.
* OLS on restaurant-week cells, SEs clustered by restaurant.
*-----------------------------------------------
* (no log handling here: run.do owns the log; closing logs would end its log)

if "$working_ANALYSIS" == "" {
    local sd = c(pwd)
    global working_ANALYSIS "`sd'"
}

use maquis_id sales_date treat phase_num has_baseline using "$working_ANALYSIS/processed/fieldexperiment_daily.dta", clear
keep if has_baseline == 1
gen int week = floor((sales_date - td(12may2025)) / 7) + 1
assert inrange(week, 1, 8)
* phases must align with the week blocks
assert phase_num == 1 if week <= 2
assert phase_num == 2 if inrange(week, 3, 6)
assert phase_num == 3 if week >= 7
bysort maquis_id: egen byte arm = max(treat)
collapse (count) days = sales_date, by(maquis_id arm week)
fillin maquis_id week
bysort maquis_id: egen byte arm_f = max(arm)
replace arm = arm_f
drop arm_f
replace days = 0 if _fillin
drop _fillin
gen byte phase = cond(week <= 2, 1, cond(week <= 6, 2, 3))
quietly levelsof maquis_id
assert r(r) == 53   // has_baseline (2026-12-07): coverage change is measured against each restaurant's own pre-contract weeks

tempname pf
postfile `pf' str32 metric arm phase double(estimate conf_low conf_high p) ///
    using "$working_ANALYSIS/results/estimates/record_coverage.dta", replace

* recorded days per restaurant-week and share of restaurant-weeks without a record
gen byte noweek = days == 0
forvalues a = 0/1 {
    forvalues ph = 1/3 {
        quietly summarize days if arm == `a' & phase == `ph'
        post `pf' ("days_per_week") (`a') (`ph') (r(mean)) (.) (.) (.)
        quietly summarize noweek if arm == `a' & phase == `ph'
        post `pf' ("share_weeks_no_record") (`a') (`ph') (r(mean)) (.) (.) (.)
        quietly count if arm == `a' & phase == `ph'
        local cells = r(N)
        quietly summarize days if arm == `a' & phase == `ph'
        post `pf' ("recorded_days") (`a') (`ph') (r(sum)) (.) (.) (.)
        post `pf' ("calendar_days") (`a') (`ph') (`cells' * 7) (.) (.) (.)
    }
    * restaurants with at least one record per phase
    forvalues ph = 1/3 {
        preserve
        quietly keep if arm == `a' & phase == `ph'
        collapse (sum) days, by(maquis_id)
        quietly count if days > 0
        post `pf' ("restaurants_observed") (`a') (`ph') (r(N)) (.) (.) (.)
        restore
    }
}

* arm difference in the change of recorded days per week (DiD on coverage)
regress days i.arm##i.phase, vce(cluster maquis_id)
foreach ph in 2 3 {
    lincom 1.arm#`ph'.phase
    post `pf' ("did_days_per_week") (1) (`ph') (r(estimate)) (r(lb)) (r(ub)) (r(p))
}
* arm difference in the pre-contract period
lincom 1.arm
post `pf' ("diff_days_per_week") (1) (1) (r(estimate)) (r(lb)) (r(ub)) (r(p))

postclose `pf'
use "$working_ANALYSIS/results/estimates/record_coverage.dta", clear
export delimited using "$working_ANALYSIS/results/estimates/record_coverage.csv", replace
list, noobs separator(0)
di "MARKER_DONE"
