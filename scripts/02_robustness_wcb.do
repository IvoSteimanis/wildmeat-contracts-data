*-----------------------------------------------
* 02_robustness_wcb.do
* Wild cluster bootstrap inference for the main DiD treatment effects.
*
* Motivation: 53 clusters (22C/31T). The existing "wildbootstrap" table was a
* pairs cluster bootstrap; this script adds a true wild cluster bootstrap-t
* (boottest, Rademacher weights, 9,999 replications).
*
* boottest does not support -mixed-; we therefore estimate the linear FE
* analogue (xtreg, fe) of each headline model, exactly as in
* 02_robustness_small_sample.do (randomization inference). The maquis fixed
* effects absorb the treatment main effect and the baseline-mean control;
* the DiD interaction terms are unaffected in expectation.
*
* INPUT:  $working_ANALYSIS/processed/fieldexperiment_daily.dta
*         $working_ANALYSIS/processed/pre_averages.dta
* OUTPUT: $working_ANALYSIS/results/estimates/wcb_pvalues.csv
*         $working_ANALYSIS/results/tables/wcb_robustness.tex   (SI Table S8)
*
* NOTE 2026-07-29: the .tex export was added today. Previously this script wrote
* only the CSV, and wcb_robustness.tex was produced by hand on 2026-07-09 and
* never regenerated. It had therefore gone stale against the corrected
* estimates: 8 of its 12 rows still carried the superseded run (dishes -12.13
* rather than -11.95, profit +1.17 rather than +0.88), so SI Table S8
* contradicted the main text. Regenerating from the postfile closes that.
*
* The estimates here differ slightly from coef_terms.csv by construction, not
* by error: boottest does not support -mixed-, so this runs the linear FE
* analogue (xtreg, fe). Expect agreement to ~0.01, not exact equality.
*-----------------------------------------------

*--- resolve working dir (standalone-safe) ---------------------------------
* Added 2026-07-29 so the script can be run on its own; without it the first
* `use` resolves against an empty global and fails.
if "$working_ANALYSIS" == "" {
    local sd = c(pwd)
    global working_ANALYSIS "`sd'"
}
di as text "working_ANALYSIS = $working_ANALYSIS"

* Ensure boottest is available in the project library
cap which boottest
if _rc {
    di as text "boottest not found - installing into project library"
    net set ado "$working_ANALYSIS/scripts/libraries/stata"
    ssc install boottest, replace
}

use "$working_ANALYSIS/processed/fieldexperiment_daily.dta", clear

gen sold_bushmeat_today100 = sold_bushmeat_today * 100
if "$CFA_PER_EUR" == "" global CFA_PER_EUR = 655.957   // EUR reporting unit; see run.do
gen daily_profit_eur = daily_profit_w / $CFA_PER_EUR
gen daily_bush_revenue_eur = total_bushmeat_revenue_w / $CFA_PER_EUR
merge m:1 maquis_id using "$working_ANALYSIS/processed/pre_averages.dta", nogenerate

xtset maquis_id sales_date

local n_outcomes = 6
local y1 "sold_bushmeat_today100"
local y2 "total_bushmeat_sold_w"
local y3 "bushmeat_sales_share_w"
local y4 "daily_bush_revenue_eur"
local y5 "bushmeat_revenue_share_w"
local y6 "daily_profit_eur"
local pre1 "pre_sold_bushmeat_today_w"
local pre2 "pre_total_bushmeat_sold_w"
local pre3 "pre_bushmeat_sales_share_w"
local pre4 "pre_total_bushmeat_revenue_w"
local pre5 "pre_bushmeat_revenue_share_w"
local pre6 "pre_daily_profit_w"
local lab1 "Any wild-meat sale (pp)"
local lab2 "Wild-meat dishes/day"
local lab3 "Sales share (pp)"
local lab4 "Wild-meat revenue (EUR)"
local lab5 "Revenue share (pp)"
local lab6 "Daily profit (EUR)"

tempname pf
postfile `pf' str40 outcome str12 phase double(estimate se_cluster p_cluster p_wcb ci_low_wcb ci_high_wcb) ///
    using "$working_ANALYSIS/results/estimates/wcb_pvalues.dta", replace

forvalues k = 1/`n_outcomes' {
    qui xtreg `y`k'' i.treat##i.phase_num `=cond("$PRE_COV"=="1","`pre`k''","")', fe vce(cluster maquis_id)

    foreach ph in 2 3 {
        local phname = cond(`ph'==2, "Contract", "Follow-up")
        local b  = _b[1.treat#`ph'.phase_num]
        local se = _se[1.treat#`ph'.phase_num]
        local t  = `b'/`se'
        local pc = 2*ttail(e(df_r), abs(`t'))

        * wild cluster bootstrap-t, Rademacher weights
        boottest 1.treat#`ph'.phase_num, cluster(maquis_id) reps(9999) ///
            seed(20260708) weighttype(rademacher) nograph level(95)
        local pw = r(p)
        matrix _ci = r(CI)
        local cil = _ci[1,1]
        local cih = _ci[1,2]

        di as result "`lab`k'' | `phname' | b=" %8.2f `b' " | p(cluster)=" %6.4f `pc' " | p(WCB)=" %6.4f `pw'
        post `pf' ("`lab`k''") ("`phname'") (`b') (`se') (`pc') (`pw') (`cil') (`cih')
    }
}

postclose `pf'

preserve
use "$working_ANALYSIS/results/estimates/wcb_pvalues.dta", clear
export delimited using "$working_ANALYSIS/results/estimates/wcb_pvalues.csv", replace

*===============================================
* SI Table S8: LaTeX table, generated from the estimates above
*===============================================
* char(36)/char(92) give a literal $ and \ without Stata trying to expand them
* as global macros or escapes inside the written strings.
local D  = char(36)
local BS = char(92)

* Format a number as LaTeX, using $-$ for the minus sign
capture program drop _wcbnum
program define _wcbnum, rclass
    args val dec
    local D = char(36)
    if `val' < 0 {
        return local s = "`D'-`D'" + trim(string(abs(`val'), "%20.`dec'f"))
    }
    else {
        return local s = trim(string(`val', "%20.`dec'f"))
    }
end

* Format a p-value: "<0.001" below the threshold, 3 dp otherwise
capture program drop _wcbp
program define _wcbp, rclass
    args val
    local D = char(36)
    if `val' < 0.001 {
        return local s = "`D'<`D'0.001"
    }
    else {
        return local s = trim(string(`val', "%20.3f"))
    }
end

tempname tex
file open `tex' using "$working_ANALYSIS/results/tables/wcb_robustness.tex", ///
    write replace text

file write `tex' "`BS'begin{tabular}{llrrrrr}" _n
file write `tex' "`BS'toprule" _n
file write `tex' "Outcome & Phase & Estimate & SE (cluster) & " ///
    "`BS'textit{p} (cluster) & `BS'textit{p} (WCB) & 95`BS'% CI (WCB) `BS'`BS'" _n
file write `tex' "`BS'midrule" _n

local N = _N
forvalues i = 1/`N' {
    local out  = outcome[`i']
    local ph   = phase[`i']

    _wcbnum `=estimate[`i']'    2
    local est = "`r(s)'"
    _wcbnum `=se_cluster[`i']'  2
    local se  = "`r(s)'"
    _wcbp   `=p_cluster[`i']'
    local pc  = "`r(s)'"
    _wcbp   `=p_wcb[`i']'
    local pw  = "`r(s)'"
    _wcbnum `=ci_low_wcb[`i']'  1
    local lo  = "`r(s)'"
    _wcbnum `=ci_high_wcb[`i']' 1
    local hi  = "`r(s)'"

    if "$LAB_T" == "" do "$working_ANALYSIS/scripts/00_labels.do"
    lab_outcome "`out'"
    local out "`s(lab)'"
    lab_period "`ph'"
    file write `tex' "`out' & `s(lab)' & `est' & `se' & `pc' & `pw' & [`lo', `hi'] `BS'`BS'" _n

    * blank line between outcome blocks (each outcome has Contract + Follow-up),
    * but not after the final row
    if mod(`i', 2) == 0 & `i' < `N' {
        file write `tex' "`BS'addlinespace" _n
    }
}

file write `tex' "`BS'bottomrule" _n
file write `tex' "`BS'end{tabular}" _n
file close `tex'

capture program drop _wcbnum
capture program drop _wcbp
restore

di _n "WCB p-values written to results/estimates/wcb_pvalues.csv"
di    "SI Table S8 written to results/tables/wcb_robustness.tex"
di "MARKER_DONE"
