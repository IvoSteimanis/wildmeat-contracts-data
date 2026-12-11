*-----------------------------------------------
* 02_robustness_small_sample.do
* Randomization inference for main DiD treatment effects
* (BV comment #1037: small-sample inference)
*
* Permute treatment at the maquis level (999 times),
* re-estimate FE DiD, compare observed t-stat to null distribution.
*
* INPUT:  $working_ANALYSIS/processed/fieldexperiment_daily.dta
*         $working_ANALYSIS/processed/pre_averages.dta
* OUTPUT: $working_ANALYSIS/results/estimates/ri_pvalues.csv
*-----------------------------------------------

*--- resolve working dir (standalone-safe) ---------------------------------
* Added 2026-07-31. Without it the first `use` resolves against an empty global
* and the script halts there silently.
if "$working_ANALYSIS" == "" {
    local sd = c(pwd)
    global working_ANALYSIS "`sd'"
}
di as text "working_ANALYSIS = $working_ANALYSIS"

timer clear
timer on 1

use "$working_ANALYSIS/processed/fieldexperiment_daily.dta", clear

bysort maquis_id: egen sold_in_pre = max(cond(phase_num==1, sold_bushmeat_today, .))
gen sold_bushmeat_today100 = sold_bushmeat_today * 100
merge m:1 maquis_id using "$working_ANALYSIS/processed/pre_averages.dta", nogenerate

xtset maquis_id sales_date

local n_outcomes = 3
local y1 "sold_bushmeat_today100"
local y2 "total_bushmeat_sold_w"
local y3 "bushmeat_revenue_share_w"
local pre1 "pre_sold_bushmeat_today_w"
local pre2 "pre_total_bushmeat_sold_w"
local pre3 "pre_bushmeat_revenue_share_w"
local lab1 "Any wild-meat sale (pp)"
local lab2 "Wild-meat dishes/day"
local lab3 "Revenue share (pp)"

* Estimation sample: all restaurants in the regression. Only the baseline-mean model (PRE_COV=1) needs a
* pre-contract mean; under the PAP model 279 (no pre-contract days) is in the observed t, so it must also be in
* the permutations (audit 2026-12-08, W5: observed t from 54, permutations from 53).
local insample = cond("$PRE_COV"=="1", "!missing(pre_sold_bushmeat_today_w)", "!missing(treat)")
preserve
keep if `insample'
bys maquis_id: keep if _n == 1
count
local n_maquis = r(N)
count if treat == 1
local n_treat = r(N)
di "Estimation sample: `n_maquis' maquis (`n_treat' treatment, " `n_maquis'-`n_treat' " control)"
restore

* --- Actual estimates ---
di _n "{hline 70}"
di as result "ACTUAL ESTIMATES (xtreg FE, clustered SE)"
di "{hline 70}"

forvalues k = 1/`n_outcomes' {
    qui xtreg `y`k'' i.treat##i.phase_num `=cond("$PRE_COV"=="1","`pre`k''","")', fe vce(cluster maquis_id)
    local t_contract_`k' = _b[1.treat#2.phase_num] / _se[1.treat#2.phase_num]
    local t_followup_`k' = _b[1.treat#3.phase_num] / _se[1.treat#3.phase_num]
    local b_contract_`k' = _b[1.treat#2.phase_num]
    local b_followup_`k' = _b[1.treat#3.phase_num]
    di "`lab`k''"
    di "  Contract DiD: b=" %7.2f `b_contract_`k'' "  t=" %6.3f `t_contract_`k''
    di "  Follow-up DiD: b=" %7.2f `b_followup_`k'' "  t=" %6.3f `t_followup_`k''
}

* --- Randomization inference ---
local N_PERM = 999
set seed 20260706

di _n "{hline 70}"
di as result "RANDOMIZATION INFERENCE (`N_PERM' permutations, maquis-level)"
di "{hline 70}"

* Initialize counters
forvalues k = 1/`n_outcomes' {
    local exc_c_`k' = 0
    local exc_f_`k' = 0
}

* Save maquis-level crosswalk (estimation sample only)
preserve
keep if `insample'
bys maquis_id: keep if _n == 1
keep maquis_id treat
tempfile maq_base
save `maq_base'
restore

* Save full daily data
tempfile full_data
save `full_data'

* Permutation loop
forvalues p = 1/`N_PERM' {
    if mod(`p', 100) == 0 {
        di "  permutation `p'/`N_PERM'..."
    }

    * Step 1: permute treatment at maquis level
    qui use `maq_base', clear
    qui gen double _u = runiform()
    sort _u
    qui replace treat = (_n <= `n_treat')
    qui keep maquis_id treat
    tempfile perm_treat
    qui save `perm_treat'

    * Step 2: merge into daily data
    qui use `full_data', clear
    qui drop treat
    qui merge m:1 maquis_id using `perm_treat', nogenerate keep(match)

    * Step 3: run regressions with permuted treatment
    forvalues k = 1/`n_outcomes' {
        qui xtreg `y`k'' i.treat##i.phase_num `=cond("$PRE_COV"=="1","`pre`k''","")', fe vce(cluster maquis_id)

        local tp_c = _b[1.treat#2.phase_num] / _se[1.treat#2.phase_num]
        local tp_f = _b[1.treat#3.phase_num] / _se[1.treat#3.phase_num]

        if abs(`tp_c') >= abs(`t_contract_`k'') {
            local exc_c_`k' = `exc_c_`k'' + 1
        }
        if abs(`tp_f') >= abs(`t_followup_`k'') {
            local exc_f_`k' = `exc_f_`k'' + 1
        }
    }
}

* Reload original data
use `full_data', clear

* Compute RI p-values
di _n "{hline 70}"
di as result "RANDOMIZATION INFERENCE RESULTS"
di "{hline 70}"
di _n %40s "Outcome" " | " %10s "Phase" " | " %8s "DiD est" " | " %8s "t-stat" " | " %8s "RI p"
di "{hline 70}"

tempname pf
postfile `pf' str40 outcome str12 phase double(estimate tstat ri_pvalue) ///
    using "$working_ANALYSIS/results/estimates/ri_pvalues.dta", replace

forvalues k = 1/`n_outcomes' {
    local ri_c = (`exc_c_`k'' + 1) / (`N_PERM' + 1)
    local ri_f = (`exc_f_`k'' + 1) / (`N_PERM' + 1)

    di %40s "`lab`k''" " | " %10s "Contract" " | " %8.2f `b_contract_`k'' " | " %8.3f `t_contract_`k'' " | " %8.4f `ri_c'
    di %40s "" " | " %10s "Follow-up" " | " %8.2f `b_followup_`k'' " | " %8.3f `t_followup_`k'' " | " %8.4f `ri_f'

    post `pf' ("`lab`k''") ("Contract") (`b_contract_`k'') (`t_contract_`k'') (`ri_c')
    post `pf' ("`lab`k''") ("Follow-up") (`b_followup_`k'') (`t_followup_`k'') (`ri_f')
}

postclose `pf'

preserve
use "$working_ANALYSIS/results/estimates/ri_pvalues.dta", clear
export delimited using "$working_ANALYSIS/results/estimates/ri_pvalues.csv", replace

*-----------------------------------------------
* SI Table S13: booktabs fragment for si.qmd.
* Added 2026-07-31. The permutation test had been run since 2026-07-06 and
* reported nowhere: an audit found zero occurrences of "randomization
* inference" or "permutation" in either document. Only the wild cluster
* bootstrap reached the paper, so half of what BV asked for in comment #1037 /
* C1193 was invisible.
*-----------------------------------------------
local BS = char(92)

tempname tex
file open `tex' using "$working_ANALYSIS/results/tables/ri_robustness.tex", ///
    write replace text

file write `tex' "`BS'begin{tabular}{llrrr}" _n
file write `tex' "`BS'toprule" _n
file write `tex' " & & DiD & & Randomization `BS'`BS'" _n
file write `tex' "Outcome & Phase & estimate & \$t\$ & inference \$p\$ `BS'`BS'" _n
file write `tex' "`BS'midrule" _n

local N = _N
forvalues i = 1/`N' {
    local out = outcome[`i']
    local ph  = phase[`i']
    local est = trim(string(estimate[`i'],  "%12.2f"))
    local tst = trim(string(tstat[`i'],     "%12.2f"))
    local pv  = trim(string(ri_pvalue[`i'], "%12.3f"))

    * repeat the outcome label only on its first row
    lab_outcome "`out'"
    local rowlab = cond("`ph'" == "Contract", "`s(lab)'", "")
    if "$LAB_T" == "" do "$working_ANALYSIS/scripts/00_labels.do"
    lab_period "`ph'"
    file write `tex' "`rowlab' & `s(lab)' & `est' & `tst' & `pv' `BS'`BS'" _n
    if mod(`i', 2) == 0 & `i' < `N' file write `tex' "`BS'addlinespace" _n
}

file write `tex' "`BS'bottomrule" _n
file write `tex' "`BS'end{tabular}" _n
file close `tex'

di as result "RI .tex written to results/tables/ri_robustness.tex"
restore

timer off 1
timer list
di _n "RI p-values written to results/estimates/ri_pvalues.csv"
di "MARKER_DONE"
