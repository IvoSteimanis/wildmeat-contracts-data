*-------------------------------------------------------------------------------
* 04_export_estimates_for_R.do
* Export tidy CSVs for the R (ggplot2) main-text figure pipeline.
*
* Reproduces the EXACT headline specifications from
* 02_analysis_intervention_accounting.do so that CSV == Stata table == figure:
*   - Panel A: mixed y i.treat##i.phase_num || maquis_id:, vce(cluster maquis_id)  [PAP model; pre_outcome only with PRE_COV=1, and in section 1b]
*              (random intercept only; clustered SE)  [lines 198-220]
*   - Panel B (daily ribbons): mixed y i.treat##i.sales_date || maquis_id: treat,  [pre_y only with PRE_COV=1]
*              vce(cluster maquis_id)  (random slope), EXCEPT profit which is
*              intercept-only  [lines 257-436]
*
* NOTE (bugfix vs legacy Stata figure): the legacy Panel B "Any wild meat" ribbon
* was fit from the DISHES model (line 257 fits total_bushmeat_sold_w under an
* "Any wild meat" title). Here the any-sale ribbon uses the CORRECT any-sale
* model (sold_bushmeat_today100 i.treat##i.sales_date). This changes only the
* leftmost daily panel; Panel A and all tables are unaffected.
*
* Outputs (results/estimates/):
*   phase_effects.csv  - interaction (DiD) term, 6 outcomes x {Contract, Follow-up}
*   coef_terms.csv     - 3-term coefplot data (Treatment, Period, Interaction)
*   daily_margins.csv  - daily treatment effect (dydx treat) by sales_date
*-------------------------------------------------------------------------------
version 16
if "$working_ANALYSIS" == "" {
    di as error "run via run.do (sets working_ANALYSIS to the analysis folder)"
    exit 198
}
cap mkdir "$working_ANALYSIS/results/estimates"
* record the configuration that produces these CSVs (spec audit 2026-10-19)
di as text "04_CONFIG: WINSOR_CUT=[$WINSOR_CUT] PRE_COV=[$PRE_COV] BUSHMEAT_DEF=[$BUSHMEAT_DEF] PHOTO_CORR=[$PHOTO_CORR] ITEM_WINSOR=[$ITEM_WINSOR] SKIP_DAILY=[$SKIP_DAILY]"

*===============================================================================
* 0. Recreate the analysis panel exactly as 02_analysis_intervention_accounting
*    does (lines 2-68): load daily panel, derived vars, pre-period maquis means.
*===============================================================================
use "$working_ANALYSIS/processed/fieldexperiment_daily.dta", clear

bysort maquis_id: egen sold_in_pre = max(cond(phase_num==1, sold_bushmeat_today, .))

gen sold_bushmeat_today100   = sold_bushmeat_today*100
if "$CFA_PER_EUR" == "" global CFA_PER_EUR = 655.957   // EUR reporting unit; see run.do
gen daily_profit_eur       = daily_profit_w / $CFA_PER_EUR
gen daily_bush_revenue_eur = total_bushmeat_revenue_w / $CFA_PER_EUR

lab def phase_lbl 1 "Baseline " 2 "Contract Period" 3 "Follow-up", replace
lab val phase_num phase_lbl

foreach x of varlist summed_revenues_w summed_dish_revenues_w summed_expenses_w daily_profit_w total_bushmeat_revenue_w {
    replace `x' = `x'/$CFA_PER_EUR
}

global accounting_data summed_dishes_w sold_bushmeat_today_w total_bushmeat_sold_w bushmeat_sales_share_w summed_revenues_w total_bushmeat_revenue_w bushmeat_revenue_share_w summed_expenses_w daily_profit_w summed_dish_revenues_w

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

* Non-wild meat dishes (added 2026-09-21 for the daily series; generated here since
* 2026-10-21 so section 1 can also report its phase effect, Figure 1b and SI robustness)
gen double nonwm_dishes = summed_dishes_w - total_bushmeat_sold_w
gen double pre_nonwm_dishes = pre_summed_dishes_w - pre_total_bushmeat_sold_w
lab var nonwm_dishes "Non-wild meat dishes/day"

local z = invnormal(0.975)
tempfile peF ctF dF

*===============================================================================
* 1. Panel A: phase-effect coefficients (intercept-only, clustered)
*===============================================================================
local ys   sold_bushmeat_today100 total_bushmeat_sold_w bushmeat_sales_share_w daily_bush_revenue_eur bushmeat_revenue_share_w daily_profit_eur nonwm_dishes
local pres pre_sold_bushmeat_today_w pre_total_bushmeat_sold_w pre_bushmeat_sales_share_w pre_total_bushmeat_revenue_w pre_bushmeat_revenue_share_w pre_daily_profit_w pre_nonwm_dishes
local lab1 "Any wild-meat sale (pp)"
local lab2 "Wild-meat dishes/day"
local lab3 "Sales share (pp)"
local lab4 "Wild-meat revenue (EUR)"
local lab5 "Revenue share (pp)"
local lab6 "Daily profit (EUR)"
local lab7 "Non-wild meat dishes/day"

tempname pfPE pfCT
postfile `pfPE' str40 outcome str10 phase int order double(estimate conf_low conf_high) long(n_obs n_clust) byte converged using "`peF'", replace
postfile `pfCT' str40 outcome str10 phase str12 term int order double(estimate conf_low conf_high) using "`ctF'", replace

forvalues k = 1/7 {
    local lab "`lab`k''"
    local yv : word `k' of `ys'
    local pv : word `k' of `pres'
    rename `pv' pre_outcome
    * Main = pre-registered model without the baseline-mean covariate (54 restaurants);
    * PRE_COV "1" adds it (53 restaurants with pre-contract days). decisions.md 2026-12-07.
    local cov ""
    if "$PRE_COV" == "1" local cov "pre_outcome"
    quietly mixed `yv' i.treat##i.phase_num `cov' || maquis_id: , vce(cluster maquis_id)
    rename pre_outcome `pv'
    * estimation sample and convergence per model (spec audit 2026-10-19, W1/W2)
    local nN  = e(N)
    local nCl = e(N_clust)
    local cv  = e(converged)
    di as text "04_MODEL `k' `yv': N=`nN' clusters=`nCl' converged=`cv'"
    if `cv' != 1 di as error "04_WARNING: `yv' did not converge"

    local bT  = _b[1.treat]
    local sT  = _se[1.treat]
    local bP2 = _b[2.phase_num]
    local sP2 = _se[2.phase_num]
    local bP3 = _b[3.phase_num]
    local sP3 = _se[3.phase_num]
    local bC  = _b[1.treat#2.phase_num]
    local sC  = _se[1.treat#2.phase_num]
    local bF  = _b[1.treat#3.phase_num]
    local sF  = _se[1.treat#3.phase_num]

    post `pfPE' ("`lab'") ("Contract")  (`=`k'-1') (`bC') (`=`bC'-`z'*`sC'') (`=`bC'+`z'*`sC'') (`nN') (`nCl') (`cv')
    post `pfPE' ("`lab'") ("Follow-up") (`=`k'-1') (`bF') (`=`bF'-`z'*`sF'') (`=`bF'+`z'*`sF'') (`nN') (`nCl') (`cv')

    post `pfCT' ("`lab'") ("Contract")  ("Treatment")   (`=`k'-1') (`bT')  (`=`bT'-`z'*`sT'')   (`=`bT'+`z'*`sT'')
    post `pfCT' ("`lab'") ("Contract")  ("Period")      (`=`k'-1') (`bP2') (`=`bP2'-`z'*`sP2'')  (`=`bP2'+`z'*`sP2'')
    post `pfCT' ("`lab'") ("Contract")  ("Interaction") (`=`k'-1') (`bC')  (`=`bC'-`z'*`sC'')    (`=`bC'+`z'*`sC'')
    post `pfCT' ("`lab'") ("Follow-up") ("Treatment")   (`=`k'-1') (`bT')  (`=`bT'-`z'*`sT'')   (`=`bT'+`z'*`sT'')
    post `pfCT' ("`lab'") ("Follow-up") ("Period")      (`=`k'-1') (`bP3') (`=`bP3'-`z'*`sP3'')  (`=`bP3'+`z'*`sP3'')
    post `pfCT' ("`lab'") ("Follow-up") ("Interaction") (`=`k'-1') (`bF')  (`=`bF'-`z'*`sF'')    (`=`bF'+`z'*`sF'')
}
postclose `pfPE'
postclose `pfCT'

*-------------------------------------------------------------------------------
* 1b. Robustness: the same model with the baseline-mean covariate (the main
*     specification until 2026-12-07; 53 restaurants with pre-contract days).
*     Written on every run so the SI can report it next to the main estimates.
*-------------------------------------------------------------------------------
tempfile pmF
tempname pfPM
postfile `pfPM' str40 outcome str10 phase int order double(estimate conf_low conf_high p) long(n_obs n_clust) byte converged using "`pmF'", replace
forvalues k = 1/7 {
    local lab "`lab`k''"
    local yv : word `k' of `ys'
    local pv : word `k' of `pres'
    quietly mixed `yv' i.treat##i.phase_num `pv' || maquis_id: , vce(cluster maquis_id)
    di as text "04_PREMEAN `k' `yv': N=`e(N)' clusters=`e(N_clust)' converged=`e(converged)'"
    assert e(N_clust) == 53
    foreach ph in 2 3 {
        local b  = _b[1.treat#`ph'.phase_num]
        local se = _se[1.treat#`ph'.phase_num]
        local phl = cond(`ph' == 2, "Contract", "Follow-up")
        post `pfPM' ("`lab'") ("`phl'") (`=`k'-1') (`b') (`=`b'-`z'*`se'') (`=`b'+`z'*`se'') (`=2*normal(-abs(`b'/`se'))') (`e(N)') (`e(N_clust)') (`e(converged)')
    }
}
postclose `pfPM'

*-------------------------------------------------------------------------------
* 1c. Pre-registered sensitivity check (PAP section 6): day-level outcomes winsorized
*     at the 5th and 95th percentile over all restaurant-days, the same cut that
*     01_6 applies with WINSOR_CUT "5 95" (no rows are dropped between that step and
*     this file). Re-winsorized here from the unwinsorized outcomes so that the
*     public package, which starts from the released data, reproduces it.
*     Written on every run (Supplementary Table S8). Added 2026-12-10 (IS: PAP only,
*     replacing scripts/_dev/run_spec_robustness.do).
*-------------------------------------------------------------------------------
preserve
    foreach v in total_bushmeat_sold bushmeat_sales_share total_bushmeat_revenue bushmeat_revenue_share daily_profit summed_dishes {
        winsor2 `v', cuts(5 95) suffix(_w595)
    }
    gen double y2_595 = total_bushmeat_sold_w595
    gen double y3_595 = bushmeat_sales_share_w595
    gen double y4_595 = total_bushmeat_revenue_w595 / $CFA_PER_EUR
    gen double y5_595 = bushmeat_revenue_share_w595
    gen double y6_595 = daily_profit_w595 / $CFA_PER_EUR
    gen double y7_595 = summed_dishes_w595 - total_bushmeat_sold_w595
    gen double y1_595 = sold_bushmeat_today100          // binary: not winsorized
    tempfile w5F
    tempname pfW5
    postfile `pfW5' str40 outcome str10 phase int order double(estimate conf_low conf_high) long(n_obs n_clust) byte converged using "`w5F'", replace
    forvalues k = 1/7 {
        quietly mixed y`k'_595 i.treat##i.phase_num || maquis_id: , vce(cluster maquis_id)
        di as text "04_W595 `k': N=`e(N)' clusters=`e(N_clust)' converged=`e(converged)'"
        foreach ph in 2 3 {
            local b  = _b[1.treat#`ph'.phase_num]
            local se = _se[1.treat#`ph'.phase_num]
            local phl = cond(`ph' == 2, "Contract", "Follow-up")
            post `pfW5' ("`lab`k''") ("`phl'") (`=`k'-1') (`b') (`=`b'-`z'*`se'') (`=`b'+`z'*`se'') (`e(N)') (`e(N_clust)') (`e(converged)')
        }
    }
    postclose `pfW5'
restore

*===============================================================================
* 2. Panel B: daily treatment effect (dydx treat) by sales_date, window 23874..23928
*    (covers contract + follow-up; R splits at dividers 23886 and 23914).
*===============================================================================
local lab1 "Any wild-meat sale (pp)"
local y1 sold_bushmeat_today100
local p1 pre_sold_bushmeat_today_w
local r1 treat
local lab2 "Wild-meat dishes/day"
local y2 total_bushmeat_sold_w
local p2 pre_total_bushmeat_sold_w
local r2 treat
local lab3 "Revenue share (pp)"
local y3 bushmeat_revenue_share_w
local p3 pre_bushmeat_revenue_share_w
local r3 treat
local lab4 "Daily profit (EUR)"
local y4 daily_profit_w
local p4 pre_daily_profit_w
local r4

* Daily series for the two revenue components shown in Figure 2 (added
* 2026-08-12, IS comments 63/64: the alternative figure plots the daily
* treatment-effect evolution for all three Figure 2 outcomes, and only profit
* had one). Definitions mirror 02_robustness_revenue_decomposition.do; both
* revenue variables are already in EUR by this point (rescaled above), so
* non-wild is a direct difference rather than a second division. Random
* intercept only, as in the decomposition models.
gen double rev_wild_eur        = total_bushmeat_revenue_w
gen double rev_nonwild_eur     = summed_dish_revenues_w - total_bushmeat_revenue_w
gen double pre_rev_wild_eur    = pre_total_bushmeat_revenue_w
gen double pre_rev_nonwild_eur = pre_summed_dish_revenues_w - pre_total_bushmeat_revenue_w
lab var rev_wild_eur    "Wild meat revenue (EUR)"
lab var rev_nonwild_eur "Non-wild meat revenue (EUR)"

local lab5 "Wild meat revenue (EUR)"
local y5 rev_wild_eur
local p5 pre_rev_wild_eur
local r5
local lab6 "Non-wild meat revenue (EUR)"
local y6 rev_nonwild_eur
local p6 pre_rev_nonwild_eur
local r6

* Non-wild meat dishes (variables generated before section 1)
local lab7 "Non-wild meat dishes/day"
local y7 nonwm_dishes
local p7 pre_nonwm_dishes
local r7 treat

* Pre-registered dish share (PAP: "daily number of bushmeat dishes divided by total
* sales"), added 2026-10-21 for Figure 1c; same specification as the revenue share.
local lab8 "Dish share (pp)"
local y8 bushmeat_sales_share_w
local p8 pre_bushmeat_sales_share_w
local r8 treat

tempname pfD
postfile `pfD' str40 outcome long sales_date double(estimate conf_low conf_high) using "`dF'", replace

* SKIP_DAILY "1" (set by scripts/_dev/run_main_compare.do) skips the daily margins
* (~30 min per run); phase_effects.csv and coef_terms.csv are unaffected.
if "$SKIP_DAILY" == "1" di "SKIP_DAILY: daily margins not computed"
if "$SKIP_DAILY" != "1" {
forvalues i = 1/8 {
    quietly mixed `y`i'' i.treat##i.sales_date `=cond("$PRE_COV"=="1","`p`i''","")' || maquis_id: `r`i'', vce(cluster maquis_id)
    di as text "04_DAILY `i' `y`i'': N=`e(N)' clusters=`e(N_clust)' converged=`e(converged)'"
    if e(converged) != 1 di as error "04_WARNING: daily `y`i'' did not converge"
    * one full-grid margins call (mirrors the legacy marginsplot); r.treat gives the
    * single treatment-minus-control contrast per date (no base-level 0 columns).
    quietly margins r.treat, at(sales_date = (23874(1)23928)) contrast(nowald)
    matrix T  = r(table)
    matrix AT = r(at)
    local dc = colnumb(AT, "sales_date")
    local nc = colsof(T)
    * Pre-registered model (PRE_COV empty): subtract the mean contrast over the baseline
    * days in the window (sales_date <= 23886), so each day is the difference-in-
    * differences analogue of the phase estimate. Delta method: d = A*b, V(d) = A*V*A'.
    matrix bD = r(b)
    matrix VD = r(V)
    matrix A  = I(`nc')
    if "$PRE_COV" != "1" {
        local nb = 0
        forvalues j = 1/`nc' {
            if (`dc' < .) local dd = AT[`j',`dc']
            else          local dd = 23873 + `j'
            if `dd' <= 23886 local ++nb
        }
        assert `nb' > 0
        forvalues j = 1/`nc' {
            if (`dc' < .) local dd = AT[`j',`dc']
            else          local dd = 23873 + `j'
            if `dd' <= 23886 {
                forvalues r = 1/`nc' {
                    matrix A[`r', `j'] = A[`r', `j'] - 1/`nb'
                }
            }
        }
    }
    matrix dD  = A * bD'
    matrix VdD = A * VD * A'
    forvalues j = 1/`nc' {
        if (`dc' < .) local dd = AT[`j',`dc']
        else          local dd = 23873 + `j'
        local e  = dD[`j', 1]
        local se = sqrt(max(VdD[`j', `j'], 0))
        post `pfD' ("`lab`i''") (`dd') (`e') (`e' - `z'*`se') (`e' + `z'*`se')
    }
}
}
postclose `pfD'

*===============================================================================
* 3. Convert postfile .dta tempfiles to real text CSVs for R
*===============================================================================
use "`peF'", clear
export delimited using "$working_ANALYSIS/results/estimates/phase_effects.csv", replace
use "`ctF'", clear
export delimited using "$working_ANALYSIS/results/estimates/coef_terms.csv", replace
use "`pmF'", clear
export delimited using "$working_ANALYSIS/results/estimates/phase_effects_premean.csv", replace
use "`w5F'", clear
export delimited using "$working_ANALYSIS/results/estimates/phase_effects_w595.csv", replace
use "`dF'", clear
if _N > 0 export delimited using "$working_ANALYSIS/results/estimates/daily_margins.csv", replace

di "EXPORT_ESTIMATES_DONE"
