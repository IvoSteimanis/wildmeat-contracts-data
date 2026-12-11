*-----------------------------------------------
* 02_power_expost.do
* Ex-post power inputs and analytical MDES (added 2026-10-16).
*
* Replaces the unsourced constants in r/fig_power_simulation.R (ICC 0.41,
* rho 0.36, 56 days; working-notes/2026-10-16_pipeline_issues.md item 1).
*
* (a) For each main outcome, the main specification
*         mixed y i.treat##i.phase_num pre_outcome || maquis_id:, vce(cluster maquis_id)
*     (as in 04_export_estimates_for_R.do), and from it:
*       - conditional ICC (estat icc: maquis variance share given the covariates)
*       - AR(1) serial correlation of the residuals (y minus fitted value
*         including the maquis random intercept) within maquis, between
*         consecutive recorded days and between consecutive calendar days
*       - mean number of recorded days per maquis in the estimation sample
* (b) Analytical ex-post MDES = 2.8 x SE of the Treat x phase coefficient
*     (80% power, two-sided 5% test), for contract and follow-up, in outcome
*     units and in SD units of the day-level baseline-phase outcome
*     (estimation sample).
*
* INPUT:  processed/fieldexperiment_daily.dta
* OUTPUT: results/estimates/power_expost.csv (long: outcome, quantity, value)
* AGGREGATE OUTPUT ONLY.
*-----------------------------------------------

*--- resolve working dir (standalone-safe) ---------------------------------
if "$working_ANALYSIS" == "" {
    local sd = c(pwd)
    global working_ANALYSIS "`sd'"
    capture confirm file "$working_ANALYSIS/processed/fieldexperiment_daily.dta"
    if _rc {
        quietly cd ..
        global working_ANALYSIS "`c(pwd)'"
    }
}
di as text "working_ANALYSIS = $working_ANALYSIS"

version 16
set more off
if "$CFA_PER_EUR" == "" global CFA_PER_EUR = 655.957

*--- panel exactly as in 04_export_estimates_for_R.do (section 0) ----------
use "$working_ANALYSIS/processed/fieldexperiment_daily.dta", clear
gen sold_bushmeat_today100 = sold_bushmeat_today*100
gen daily_profit_eur       = daily_profit_w / $CFA_PER_EUR
gen daily_bush_revenue_eur = total_bushmeat_revenue_w / $CFA_PER_EUR
foreach x of varlist summed_revenues_w summed_dish_revenues_w summed_expenses_w daily_profit_w total_bushmeat_revenue_w {
    replace `x' = `x'/$CFA_PER_EUR
}
global accounting_data summed_dishes_w sold_bushmeat_today_w total_bushmeat_sold_w bushmeat_sales_share_w summed_revenues_w total_bushmeat_revenue_w bushmeat_revenue_share_w summed_expenses_w daily_profit_w
preserve
    keep if phase_num==1
    collapse (mean) $accounting_data, by(maquis_id)
    foreach x of varlist $accounting_data {
        rename `x' pre_`x'
    }
    tempfile pre
    save `pre'
restore
merge m:1 maquis_id using `pre'
drop _merge

*--- sample structure ------------------------------------------------------
preserve
    keep if est_sample == 1
    collapse (count) ndays = sales_date (max) treat, by(maquis_id)
    quietly summarize ndays
    local mean_days = r(mean)
    local n_maquis  = r(N)
    quietly count if treat == 1
    local n_treat = r(N)
    quietly count if treat == 0
    local n_control = r(N)
restore
di "Estimation sample: `n_maquis' maquis (`n_treat' T, `n_control' C), mean days per maquis = " %6.3f `mean_days'

tempname pf
postfile `pf' str40 outcome str40 quantity double value ///
    using "$working_ANALYSIS/results/estimates/power_expost.dta", replace
post `pf' ("All") ("n_maquis") (`n_maquis')
post `pf' ("All") ("n_treat") (`n_treat')
post `pf' ("All") ("n_control") (`n_control')
post `pf' ("All") ("mean_days_per_maquis") (`mean_days')

*--- per outcome -----------------------------------------------------------
local ys   sold_bushmeat_today100 total_bushmeat_sold_w bushmeat_sales_share_w daily_bush_revenue_eur bushmeat_revenue_share_w daily_profit_eur
local pres pre_sold_bushmeat_today_w pre_total_bushmeat_sold_w pre_bushmeat_sales_share_w pre_total_bushmeat_revenue_w pre_bushmeat_revenue_share_w pre_daily_profit_w
local lab1 "Any wild-meat sale (pp)"
local lab2 "Wild-meat dishes/day"
local lab3 "Sales share (pp)"
local lab4 "Wild-meat revenue (EUR)"
local lab5 "Revenue share (pp)"
local lab6 "Daily profit (EUR)"

sort maquis_id sales_date
forvalues k = 1/6 {
    local lab "`lab`k''"
    local yv : word `k' of `ys'
    local pv : word `k' of `pres'
    rename `pv' pre_outcome
    quietly mixed `yv' i.treat##i.phase_num `=cond("$PRE_COV"=="1","pre_outcome","")' || maquis_id: , vce(cluster maquis_id)
    rename pre_outcome `pv'

    local sC = _se[1.treat#2.phase_num]
    local sF = _se[1.treat#3.phase_num]
    local nobs = e(N)

    * conditional ICC
    capture quietly estat icc
    if _rc {
        * estat icc unavailable after vce(cluster): the variance components are
        * the same ML point estimates without it
        rename `pv' pre_outcome
        quietly mixed `yv' i.treat##i.phase_num `=cond("$PRE_COV"=="1","pre_outcome","")' || maquis_id:
        rename pre_outcome `pv'
        quietly estat icc
    }
    local icc = r(icc2)
    * ICC net of the restaurant's baseline mean (baseline-mean model, 53 restaurants).
    * 2026-12-07: input to the cross-sectional power simulation (r/fig_power_simulation.R),
    * which compares restaurant means and so needs the between-restaurant variance that
    * the before/after comparison of the main model does not remove; without the
    * baseline adjustment the simulation would describe a design that ignores the
    * pre-contract period. The main-model ICC (icc_conditional) is reported alongside.
    quietly mixed `yv' i.treat##i.phase_num `pv' || maquis_id:
    quietly estat icc
    local icc_pm = r(icc2)

    * residual serial correlation (refit main spec so e(sample) is the main one)
    rename `pv' pre_outcome
    quietly mixed `yv' i.treat##i.phase_num `=cond("$PRE_COV"=="1","pre_outcome","")' || maquis_id: , vce(cluster maquis_id)
    tempvar res lag samp
    quietly gen byte `samp' = e(sample)
    * predict before renaming back: it needs the covariate under its model name
    quietly predict double `res' if `samp', residuals
    rename pre_outcome `pv'
    sort maquis_id sales_date
    quietly by maquis_id: gen double `lag' = `res'[_n-1] if `samp' & `samp'[_n-1] & _n > 1
    quietly corr `res' `lag'
    local rho_rec = r(rho)
    local n_rec = r(N)
    quietly corr `res' `lag' if sales_date - sales_date[_n-1] == 1
    local rho_cal = r(rho)
    local n_cal = r(N)

    * baseline-phase SD of the outcome (day level, estimation sample)
    quietly summarize `yv' if phase_num == 1 & `samp'
    local sd_base = r(sd)

    local mC = 2.8*`sC'
    local mF = 2.8*`sF'
    di "`lab': ICC = " %5.3f `icc' ", rho(rec) = " %5.3f `rho_rec' " (n=`n_rec'), rho(cal) = " %5.3f `rho_cal' " (n=`n_cal')"
    di "    MDES contract = " %7.3f `mC' " (" %5.3f `mC'/`sd_base' " SD), follow-up = " %7.3f `mF' " (" %5.3f `mF'/`sd_base' " SD); baseline SD = " %7.3f `sd_base'

    post `pf' ("`lab'") ("icc_conditional") (`icc')
    post `pf' ("`lab'") ("icc_conditional_premean") (`icc_pm')
    post `pf' ("`lab'") ("rho_ar1_consecutive_recorded_days") (`rho_rec')
    post `pf' ("`lab'") ("n_pairs_recorded") (`n_rec')
    post `pf' ("`lab'") ("rho_ar1_consecutive_calendar_days") (`rho_cal')
    post `pf' ("`lab'") ("n_pairs_calendar") (`n_cal')
    post `pf' ("`lab'") ("n_obs") (`nobs')
    post `pf' ("`lab'") ("se_contract") (`sC')
    post `pf' ("`lab'") ("se_followup") (`sF')
    post `pf' ("`lab'") ("mdes_contract") (`mC')
    post `pf' ("`lab'") ("mdes_followup") (`mF')
    post `pf' ("`lab'") ("sd_baseline_daylevel") (`sd_base')
    post `pf' ("`lab'") ("mdes_contract_sd") (`mC'/`sd_base')
    post `pf' ("`lab'") ("mdes_followup_sd") (`mF'/`sd_base')
    drop `res' `lag' `samp'
}
postclose `pf'

use "$working_ANALYSIS/results/estimates/power_expost.dta", clear
export delimited using "$working_ANALYSIS/results/estimates/power_expost.csv", replace
di "POWER_EXPOST_DONE"
