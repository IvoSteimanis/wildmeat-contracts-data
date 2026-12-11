*===============================================================================
* 02_robustness_pap_checks.do  (2026-10-21)
* Robustness checks committed in the PAP (pre_analysis/fieldstudy_PAP.docx,
* "H1-H4 Robustness checks" and H4 spatial effects) for the Figure 1 outcomes,
* decided by IS on 2026-10-21 (decisions.md). For each outcome, the contract and
* follow-up difference-in-differences from:
*   main      mixed y i.treat##i.phase_num || maquis_id:, vce(cluster)
*             (= 04_export_estimates_for_R.do, section 1; PAP model, 54 restaurants;
*             pre_y only with PRE_COV=1, decisions.md 2026-12-07)
*   premean   main model + the restaurant's baseline mean of the outcome (53)
*   fe        xtreg y i.treat##i.phase_num, fe vce(cluster)  (restaurant fixed
*             effects; the baseline-mean covariate is absorbed)
*   controls  main model + the PAP baseline controls ($pap_controls, below)
*             (the PAP list minus the covariates excluded on coverage, see there)
*   tobit     xttobit y i.treat##i.phase_num, ll(0) re; DiD reported as the
*             average marginal effect on the observed (censored) outcome,
*             margins r.treat#r.phase_num, predict(ystar(0,.)); only for outcomes
*             with zeros (wild meat dishes, dish share). xttobit allows no
*             clustered SEs; the random effect absorbs restaurant correlation.
* H4 spatial (poster restaurants only): mixed y c.dist##i.phase_num, with
*   dist = km to the nearest poster+compensation restaurant, and the number of
*   poster+compensation restaurants within 1 km (processed/control_distances.dta,
*   built by 02_analysis_intervention_accounting2.do).
* Outputs: results/estimates/pap_robustness.csv, results/estimates/spatial_spillover.csv
*===============================================================================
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
gen double nonwm_dishes     = summed_dishes_w - total_bushmeat_sold_w
gen double pre_nonwm_dishes = pre_summed_dishes_w - pre_total_bushmeat_sold_w

* --- baseline covariates (maquis level) ---
preserve
    use "$working_ANALYSIS/processed/2025_field_study_surveys.dta", clear
    keep if wave2 == 1
    * PAP control list (fieldstudy_PAP.docx, "H1-H4 Robustness checks"): daily customers,
    * business age, concern about biodiversity and zoonoses, beliefs about retaining
    * customers without wild meat; plus wild meat dependence as in the PAP take-up list.
    * Left out: the belief item (asked only in the February 2025 round, missing for most
    * participants) and business age (missing for 4 of 56 signers; IS 2026-10-22: keep the
    * restaurants rather than the covariate). decisions.md 2026-10-22. Replaces the
    * selection covariates ($sel_covariates) used on 2026-10-21.
    global pap_controls share_bushmeat1 importance_bushmeat avg_daily_customers opinion_biodiversity opinion_zoonoses
    * One estimation-sample restaurant (maquis 443) did not answer importance_bushmeat but
    * answered both share items; impute its value from a regression on dish share and profit
    * share among baseline sellers (r = 0.65 and 0.54, R2 = 0.49), clamped to the 0-10 scale,
    * so that it is not dropped (IS 2026-10-22; decisions.md). No missing flag: it would be a
    * dummy for a single restaurant and absorb its level.
    quietly reg importance_bushmeat share_bushmeat1 share_bushmeat2 if bushmeat_maquis == 1
    tempvar imp
    quietly predict double `imp' if missing(importance_bushmeat) & !missing(share_bushmeat1, share_bushmeat2)
    quietly replace `imp' = min(max(`imp', 0), 10) if !missing(`imp')
    gen byte importance_imputed = !missing(`imp')
    replace importance_bushmeat = `imp' if importance_imputed
    keep maquis_id importance_imputed share_bushmeat1 importance_bushmeat avg_daily_customers opinion_biodiversity opinion_zoonoses
    duplicates drop maquis_id, force
    tempfile cov
    save `cov'
restore
merge m:1 maquis_id using `cov', keep(master match)
drop _merge
preserve
    keep if est_sample == 1
    duplicates drop maquis_id, force
    quietly count if importance_imputed == 1
    di "PAPCHK restaurants in estimation sample with imputed importance: " r(N)
restore
xtset maquis_id

local y1 total_bushmeat_sold_w
local p1 pre_total_bushmeat_sold_w
local l1 "Wild-meat dishes/day"
local t1 1
local y2 nonwm_dishes
local p2 pre_nonwm_dishes
local l2 "Non-wild meat dishes/day"
local t2 0
local y3 bushmeat_sales_share_w
local p3 pre_bushmeat_sales_share_w
local l3 "Dish share (pp)"
local t3 1
local y4 daily_profit_w
local p4 pre_daily_profit_w
local l4 "Daily profit (EUR)"
local t4 0

* Tobit DiD on the observed (censored) scale: (1 vs 0)#(2 vs 1) = contract,
* (1 vs 0)#(3 vs 1) = follow-up; used directly and inside the cluster bootstrap
capture program drop tobit_did
program define tobit_did, rclass
    syntax, y(varname) id(varname) [p(string)]
    xtset `id'
    xttobit `y' i.treat##i.phase_num `p', ll(0) re
    margins r.treat#r.phase_num, predict(ystar(0,.)) contrast(nowald)
    matrix T = r(table)
    assert colsof(T) == 2
    return scalar c = T[1,1]
    return scalar f = T[1,2]
end

local z = invnormal(0.975)
tempname pf
tempfile out
postfile `pf' str40 outcome str10 spec str10 phase double(estimate conf_low conf_high p) long(n_obs n_clust) using `out', replace

forvalues i = 1/4 {
    * main (reference) and baseline controls
    * premean (added 2026-12-07): the baseline-mean model, main specification until then
    foreach s in main controls premean {
        local cov ""
        if "`s'" == "controls" local cov "$pap_controls"
        local pc `=cond("$PRE_COV"=="1","`p`i''","")'
        if "`s'" == "premean" local pc "`p`i''"
        quietly mixed `y`i'' i.treat##i.phase_num `pc' `cov' || maquis_id:, vce(cluster maquis_id)
        local N = e(N)
        local C = e(N_clust)
        di as text "PAPCHK `s' `y`i'': N=`N' clusters=`C' converged=`e(converged)'"
        foreach ph in 2 3 {
            local b = _b[1.treat#`ph'.phase_num]
            local se = _se[1.treat#`ph'.phase_num]
            local phl = cond(`ph' == 2, "Contract", "Follow-up")
            post `pf' ("`l`i''") ("`s'") ("`phl'") (`b') (`b' - `z'*`se') (`b' + `z'*`se') (2*normal(-abs(`b'/`se'))) (`N') (`C')
        }
    }
    * restaurant fixed effects
    * all 54 restaurants (2026-12-07); the restaurant without pre-contract days (279)
    * enters, but its fixed effect absorbs it from the contract contrast
    quietly xtreg `y`i'' i.treat##i.phase_num if est_sample == 1, fe vce(cluster maquis_id)
    local N = e(N)
    local C = e(N_clust)
    di as text "PAPCHK fe `y`i'': N=`N' clusters=`C'"
    foreach ph in 2 3 {
        local b = _b[1.treat#`ph'.phase_num]
        local se = _se[1.treat#`ph'.phase_num]
        local phl = cond(`ph' == 2, "Contract", "Follow-up")
        post `pf' ("`l`i''") ("fe") ("`phl'") (`b') (`b' - invt(`C'-1, 0.975)*`se') (`b' + invt(`C'-1, 0.975)*`se') (2*ttail(`C'-1, abs(`b'/`se'))) (`N') (`C')
    }
    * panel Tobit (outcomes with zeros only). xttobit has no clustered SEs, so the
    * CI is a restaurant-level cluster bootstrap (IS 2026-10-21): 199 draws of whole
    * restaurants, percentile interval; p from the bootstrap SE (normal approximation).
    if `t`i'' == 1 {
        quietly xttobit `y`i'' i.treat##i.phase_num `=cond("$PRE_COV"=="1","`p`i''","")' if est_sample == 1, ll(0) re
        local N = e(N)
        local C = e(N_g)
        di as text "PAPCHK tobit `y`i'': N=`N' groups=`C' converged=`e(converged)'"
        preserve
            keep if est_sample == 1
            bootstrap c=r(c) f=r(f), reps(199) seed(20261021) cluster(maquis_id) idcluster(bid) nodots: ///
                tobit_did, y(`y`i'') p(`=cond("$PRE_COV"=="1","`p`i''","")') id(bid)
            matrix B  = e(b)
            matrix SE = e(se)
            matrix CI = e(ci_percentile)
            di as text "PAPCHK tobit bootstrap `y`i'': reps=`e(N_reps)' missing=`e(N_misreps)'"
        restore
        xtset maquis_id
        forvalues j = 1/2 {
            local phl = cond(`j' == 1, "Contract", "Follow-up")
            post `pf' ("`l`i''") ("tobit") ("`phl'") (B[1,`j']) (CI[1,`j']) (CI[2,`j']) (2*normal(-abs(B[1,`j']/SE[1,`j']))) (`N') (`C')
        }
    }
}
postclose `pf'

* --- H4 spatial spillover, poster restaurants only ---
merge m:1 maquis_id using "$working_ANALYSIS/processed/control_distances.dta", keep(master match)
drop _merge
tempname ps
tempfile outs
postfile `ps' str40 outcome str20 measure str10 phase double(estimate conf_low conf_high p) long(n_obs n_clust) using `outs', replace
foreach i in 1 3 {
    foreach m in min_dist_treated n_treated_1km {
        quietly mixed `y`i'' c.`m'##i.phase_num `=cond("$PRE_COV"=="1","`p`i''","")' || maquis_id: if treat==0, vce(cluster maquis_id)
        local N = e(N)
        local C = e(N_clust)
        di as text "PAPCHK spatial `y`i'' `m': N=`N' clusters=`C' converged=`e(converged)'"
        foreach ph in 2 3 {
            * Stata may order the interaction either way; take whichever exists
            capture local b = _b[`ph'.phase_num#c.`m']
            if _rc local b = _b[c.`m'#`ph'.phase_num]
            capture local se = _se[`ph'.phase_num#c.`m']
            if _rc local se = _se[c.`m'#`ph'.phase_num]
            local phl = cond(`ph' == 2, "Contract", "Follow-up")
            post `ps' ("`l`i''") ("`m'") ("`phl'") (`b') (`b' - `z'*`se') (`b' + `z'*`se') (2*normal(-abs(`b'/`se'))) (`N') (`C')
        }
    }
}
postclose `ps'

use `out', clear
export delimited using "$working_ANALYSIS/results/estimates/pap_robustness.csv", replace
use `outs', clear
export delimited using "$working_ANALYSIS/results/estimates/spatial_spillover.csv", replace
di "PAP_CHECKS_DONE"
