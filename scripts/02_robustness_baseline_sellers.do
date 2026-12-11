*-----------------------------------------------
* 02_robustness_baseline_sellers.do (added 2026-10-16; decisions.md same date)
* EXPLORATORY, SI only. Main specification (04_export_estimates_for_R.do,
* panel A) on (a) the full sample, as a reproduction check against
* phase_effects.csv, and (b) maquis with recorded wild meat sales at baseline
* (pre-period mean of sold_bushmeat_today > 0).
* The subsample conditions on baseline accounting recorded after assignment:
* not protected by randomisation in the way the ITT is.
*
* INPUT:  processed/fieldexperiment_daily.dta
* OUTPUT: results/estimates/baseline_sellers_effects.csv
* AGGREGATE OUTPUT ONLY.
*-----------------------------------------------
if "$working_ANALYSIS" == "" {
    capture log close _all
    global working_ANALYSIS "`c(pwd)'"
}
version 16
set more off
if "$CFA_PER_EUR" == "" global CFA_PER_EUR = 655.957

*--- panel exactly as 04_export_estimates_for_R.do section 0 ----------------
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

* baseline seller: any recorded wild meat sale day in the baseline phase
gen byte seller = pre_sold_bushmeat_today_w > 0 if !missing(pre_sold_bushmeat_today_w)
preserve
    bys maquis_id: keep if _n == 1
    tab treat seller
restore

local ys   sold_bushmeat_today100 total_bushmeat_sold_w bushmeat_sales_share_w daily_bush_revenue_eur bushmeat_revenue_share_w daily_profit_eur
local pres pre_sold_bushmeat_today_w pre_total_bushmeat_sold_w pre_bushmeat_sales_share_w pre_total_bushmeat_revenue_w pre_bushmeat_revenue_share_w pre_daily_profit_w
local lab1 "Any wild-meat sale (pp)"
local lab2 "Wild-meat dishes/day"
local lab3 "Sales share (pp)"
local lab4 "Wild-meat revenue (EUR)"
local lab5 "Revenue share (pp)"
local lab6 "Daily profit (EUR)"
local z = invnormal(0.975)

tempname pf
postfile `pf' str40 outcome str10 phase str8 sample double(estimate se conf_low conf_high p n_maquis n_obs) ///
    using "$working_ANALYSIS/results/estimates/baseline_sellers_effects.dta", replace
forvalues k = 1/6 {
    local lab "`lab`k''"
    local yv : word `k' of `ys'
    local pv : word `k' of `pres'
    rename `pv' pre_outcome
    foreach s in all sellers {
        local cond = cond("`s'" == "all", "", "if seller == 1")
        quietly mixed `yv' i.treat##i.phase_num `=cond("$PRE_COV"=="1","pre_outcome","")' `cond' || maquis_id: , vce(cluster maquis_id)
        local nm = e(N_clust)
        local no = e(N)
        foreach ph in 2 3 {
            local b  = _b[1.treat#`ph'.phase_num]
            local se = _se[1.treat#`ph'.phase_num]
            local pp = 2*normal(-abs(`b'/`se'))
            local phl = cond(`ph' == 2, "Contract", "Follow-up")
            post `pf' ("`lab'") ("`phl'") ("`s'") (`b') (`se') (`b'-`z'*`se') (`b'+`z'*`se') (`pp') (`nm') (`no')
            di "`lab' | `phl' | `s': b = " %8.3f `b' " (se " %6.3f `se' "), p = " %5.3f `pp' ", maquis = `nm', obs = `no'"
        }
    }
    rename pre_outcome `pv'
}
postclose `pf'
use "$working_ANALYSIS/results/estimates/baseline_sellers_effects.dta", clear
export delimited using "$working_ANALYSIS/results/estimates/baseline_sellers_effects.csv", replace
di "BASELINE_SELLERS_DONE"
