*----------------------------------------------------------------------
* 02_analysis_profit_distribution.do
*
* Day-level and maquis-level profit distribution analysis.
* For each maquis: compares daily profits to their own baseline mean.
* Reports: share of days above/below baseline, by phase and arm.
*
* Reads: fieldexperiment_daily.dta
* Writes: results/estimates/profit_distribution_daily.csv
*         results/estimates/profit_distribution_maquis.csv
*----------------------------------------------------------------------

* standalone runs only: inside run.do this closed the master log (audit 2026-12-08, B9)
if "$working_ANALYSIS" == "" capture log close _all

capture confirm file "$working_ANALYSIS/processed/fieldexperiment_daily.dta"
if _rc {
    global working_ANALYSIS: pwd
    capture confirm file "$working_ANALYSIS/processed/fieldexperiment_daily.dta"
    if _rc {
        cd ..
        global working_ANALYSIS: pwd
    }
}

if "$CFA_PER_EUR" == "" global CFA_PER_EUR = 655.957

log using "$working_ANALYSIS/scripts/logs/02_profit_distribution_`=string(clock("`c(current_date)' `c(current_time)'", "DMYhms"), "%tcCCYYNNDD_HHMMss")'.log", replace name(profitdist)

use "$working_ANALYSIS/processed/fieldexperiment_daily.dta", clear

gen daily_profit_eur = daily_profit_w / $CFA_PER_EUR

* ======================================================================
* PART 1: MAQUIS-LEVEL — baseline average, then contract/post averages
* ======================================================================

preserve

* Compute each maquis's baseline average profit
bysort maquis_id: egen baseline_mean = mean(cond(phase_num == 1, daily_profit_eur, .))

* Profit relative to own baseline
gen profit_vs_baseline = daily_profit_eur - baseline_mean

* Collapse to maquis x phase
collapse (mean) mean_profit = daily_profit_eur ///
         (mean) baseline_mean ///
         (mean) mean_vs_baseline = profit_vs_baseline ///
         (count) n_days = daily_profit_eur, ///
    by(maquis_id treat phase_num)

* Export for R figure
export delimited "$working_ANALYSIS/results/estimates/profit_distribution_maquis.csv", replace
display "Saved profit_distribution_maquis.csv"

* Summary stats
forvalues p = 1/3 {
    forvalues t = 0/1 {
        local arm = cond(`t' == 0, "poster", "poster+comp")
        local phase_name = cond(`p' == 1, "baseline", cond(`p' == 2, "contract", "post"))
        quietly count if treat == `t' & phase_num == `p' & !missing(mean_vs_baseline)
        local n = r(N)
        quietly sum mean_vs_baseline if treat == `t' & phase_num == `p'
        display "`arm', `phase_name': N=`n', mean vs baseline = " %6.2f r(mean) " EUR/day"
        quietly count if treat == `t' & phase_num == `p' & mean_vs_baseline < 0
        local n_worse = r(N)
        display "  `n_worse' of `n' worse than own baseline (" %4.1f 100*`n_worse'/`n' "%)"
    }
}

restore

* ======================================================================
* PART 2: DAY-LEVEL — for each day, is profit above/below own baseline?
* ======================================================================

* Compute each maquis's baseline average profit
bysort maquis_id: egen baseline_mean = mean(cond(phase_num == 1, daily_profit_eur, .))

* Daily profit relative to own baseline
gen profit_vs_baseline = daily_profit_eur - baseline_mean
gen byte above_baseline = (profit_vs_baseline >= 0) if !missing(profit_vs_baseline)

* Day-level distribution by arm and phase
tempname pf
tempfile pffile
postfile `pf' str20 arm int phase_num int n_days int n_above int n_below double pct_above double mean_change double median_change using `pffile', replace

forvalues p = 1/3 {
    forvalues t = 0/1 {
        local arm = cond(`t' == 0, "poster", "poster+comp")
        quietly count if treat == `t' & phase_num == `p' & !missing(above_baseline)
        local n_total = r(N)
        quietly count if treat == `t' & phase_num == `p' & above_baseline == 1
        local n_above = r(N)
        local n_below = `n_total' - `n_above'
        local pct = 100 * `n_above' / `n_total'
        quietly sum profit_vs_baseline if treat == `t' & phase_num == `p', detail
        local mean_chg = r(mean)
        local median_chg = r(p50)
        post `pf' ("`arm'") (`p') (`n_total') (`n_above') (`n_below') (`pct') (`mean_chg') (`median_chg')
    }
}

postclose `pf'
use `pffile', clear
list, separator(0) noobs

* ======================================================================
* PART 3: Export daily-level data for R histogram/density figure
* ======================================================================

use "$working_ANALYSIS/processed/fieldexperiment_daily.dta", clear
gen daily_profit_eur = daily_profit_w / $CFA_PER_EUR
bysort maquis_id: egen baseline_mean = mean(cond(phase_num == 1, daily_profit_eur, .))
gen profit_vs_baseline = daily_profit_eur - baseline_mean

keep maquis_id treat phase_num daily_profit_eur baseline_mean profit_vs_baseline
export delimited "$working_ANALYSIS/results/estimates/profit_distribution_daily.csv", replace
display "Saved profit_distribution_daily.csv"

display "MARKER_DONE"

log close profitdist
