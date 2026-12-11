*-------------------------------------------------------------------------------
* 04b_export_weekly_effects.do  (2026-10-20)
* Weekly treatment effects for the revised main figure (panels c, d) and the
* supplementary weekly profit figure. Same model as the daily series in
* 04_export_estimates_for_R.do, with week x treatment in place of date x
* treatment (IS decision 2026-10-20, option a: no reference week):
*   mixed y i.treat##i.wk || maquis_id: [treat], vce(cluster maquis_id)
*   margins r.treat at each week = treatment-minus-poster difference that week,
*   minus the mean difference of the two baseline weeks (2026-12-07: pre-registered
*   model without pre_y, so the baseline is the reference; PRE_COV=1 restores the
*   pre_y version without reference, as below).
* Weeks are relative to the contract start (Mon 26 May 2025): -2, -1 baseline;
* 0-3 contract; 4-5 follow-up (the follow-up has two weeks, so there is no +6).
* Because pre_y is the restaurant's baseline mean of the outcome, the two
* baseline-week contrasts average close to zero by construction; they show
* divergence within the baseline fortnight, not a level difference.
* Outputs (results/estimates/): weekly_effects.csv, weekly_bin_counts.csv
* 2026-10-21: any-sale outcome added (Figure 1c).
*-------------------------------------------------------------------------------
version 16
if "$working_ANALYSIS" == "" {
    capture confirm file "`c(pwd)'/run.do"
    if _rc quietly cd ".."
    global working_ANALYSIS "`c(pwd)'"
}
if "$CFA_PER_EUR" == "" global CFA_PER_EUR = 655.957

* --- panel exactly as 04_export (section 0) ---
use "$working_ANALYSIS/processed/fieldexperiment_daily.dta", clear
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
* any sale in percentage points, built exactly as in 04_export (line 40); covariate on 0-1 scale as there
gen sold_bushmeat_today100  = sold_bushmeat_today*100
gen double nonwm_dishes     = summed_dishes_w - total_bushmeat_sold_w
gen double pre_nonwm_dishes = pre_summed_dishes_w - pre_total_bushmeat_sold_w

* week relative to contract start (26 May 2025 = td 23887); shifted to 0..7 for factor use
gen int week_rel = floor((sales_date - td(26may2025)) / 7)
gen byte wk = week_rel + 2
assert inrange(week_rel, -2, 5) if !missing(sales_date)

* --- bin counts (restaurant-days and restaurants per week and arm, estimation sample) ---
preserve
    keep if est_sample == 1
    gen byte one = 1
    collapse (sum) n_days = one (count) n_rows = one, by(week_rel treat maquis_id)
    collapse (sum) n_days (count) n_maquis = n_rows, by(week_rel treat)
    export delimited using "$working_ANALYSIS/results/estimates/weekly_bin_counts.csv", replace
restore

* --- weekly models ---
local z = invnormal(0.975)
tempname pf
tempfile out
postfile `pf' str40 outcome int week_rel double(estimate conf_low conf_high) long(n_obs n_clust) byte converged using `out', replace
local y1 total_bushmeat_sold_w
local p1 pre_total_bushmeat_sold_w
local r1 treat
local l1 "Wild-meat dishes/day"
local y2 nonwm_dishes
local p2 pre_nonwm_dishes
local r2 treat
local l2 "Non-wild meat dishes/day"
local y3 daily_profit_w
local p3 pre_daily_profit_w
local r3
local l3 "Daily profit (EUR)"
* added 2026-10-21 (IS): weekly any-sale effects for Figure 1c, same specification as the
* daily any-sale series in 04_export (random slope on treat)
local y4 sold_bushmeat_today100
local p4 pre_sold_bushmeat_today_w
local r4 treat
local l4 "Any wild-meat sale (pp)"
* added 2026-10-21: pre-registered dish share (Figure 1c), same specification as in 04_export
local y5 bushmeat_sales_share_w
local p5 pre_bushmeat_sales_share_w
local r5 treat
local l5 "Dish share (pp)"
forvalues i = 1/5 {
    quietly mixed `y`i'' i.treat##i.wk `=cond("$PRE_COV"=="1","`p`i''","")' || maquis_id: `r`i'', vce(cluster maquis_id)
    local N = e(N)
    local C = e(N_clust)
    local cv = e(converged)
    di as text "04B_MODEL `y`i'': N=`N' clusters=`C' converged=`cv'"
    quietly margins r.treat, at(wk = (0(1)7)) contrast(nowald)
    matrix T = r(table)
    if "$PRE_COV" == "1" {
        forvalues j = 1/8 {
            post `pf' ("`l`i''") (`j' - 3) (T[1,`j']) (T[5,`j']) (T[6,`j']) (`N') (`C') (`cv')
        }
    }
    else {
        * Pre-registered model (no baseline-mean covariate): each week's treatment-minus-
        * poster contrast minus the mean contrast of the two baseline weeks, so the weekly
        * series is the difference-in-differences analogue of the phase estimate (the mean
        * over the contract weeks reproduces it). Delta method: d = A*b, V(d) = A*V*A'.
        matrix b = r(b)
        matrix V = r(V)
        assert colsof(b) == 8
        matrix A = I(8)
        forvalues j = 1/8 {
            matrix A[`j', 1] = A[`j', 1] - 0.5
            matrix A[`j', 2] = A[`j', 2] - 0.5
        }
        matrix d  = A * b'
        matrix Vd = A * V * A'
        forvalues j = 1/8 {
            local e  = d[`j', 1]
            local se = sqrt(max(Vd[`j', `j'], 0))
            post `pf' ("`l`i''") (`j' - 3) (`e') (`e' - `z'*`se') (`e' + `z'*`se') (`N') (`C') (`cv')
        }
    }
}
postclose `pf'
use `out', clear
export delimited using "$working_ANALYSIS/results/estimates/weekly_effects.csv", replace
di "WEEKLY_EFFECTS_DONE"
