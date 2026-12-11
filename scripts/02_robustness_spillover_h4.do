*===============================================================================
* 02_robustness_spillover_h4.do  (2026-10-22)
* H4 (spillover) as pre-registered (pre_analysis/fieldstudy_PAP.docx): "a panel
* regression with time and restaurant fixed effects to test whether bushmeat
* sales in T0 increased during the intervention period compared to the
* pre-intervention period (before-after comparison)".
* Poster restaurants only (treat == 0), estimation sample of 04_export:
*   xtreg y i.phase_num if treat == 0 & est_sample == 1, fe vce(cluster maquis_id)
* Time enters as the study phase (baseline = reference, contract, follow-up).
* Outcomes: the PAP outcomes shown in Figure 1 (wild meat dishes/day, dish share).
* Output: results/estimates/spillover_h4_fe.csv
*===============================================================================
version 16
* standalone runs only: inside run.do this closed the master log (audit 2026-12-08, B9)
if "$working_ANALYSIS" == "" capture log close _all
if "$working_ANALYSIS" == "" {
    capture confirm file "`c(pwd)'/run.do"
    if _rc quietly cd ".."
    global working_ANALYSIS "`c(pwd)'"
}

use "$working_ANALYSIS/processed/fieldexperiment_daily.dta", clear
xtset maquis_id

local z = invnormal(0.975)
tempname pf
tempfile out
postfile `pf' str40 outcome str10 phase double(estimate conf_low conf_high p) long(n_obs n_clust) using `out', replace
local y1 total_bushmeat_sold_w
local l1 "Wild-meat dishes/day"
local y2 bushmeat_sales_share_w
local l2 "Dish share (pp)"
* decomposition of the share change (not pre-registered, for interpretation only)
gen double nonwm_dishes = summed_dishes_w - total_bushmeat_sold_w
local y3 nonwm_dishes
local l3 "Non-wild meat dishes/day"
local y4 summed_dishes_w
local l4 "All dishes/day"
forvalues i = 1/4 {
    quietly xtreg `y`i'' i.phase_num if treat == 0 & est_sample == 1, fe vce(cluster maquis_id)
    local N = e(N)
    local C = e(N_clust)
    local df = e(df_r)
    di as text "H4FE `y`i'': N=`N' clusters=`C'"
    foreach ph in 2 3 {
        local b = _b[`ph'.phase_num]
        local se = _se[`ph'.phase_num]
        local t = invttail(`df', 0.025)
        local phl = cond(`ph' == 2, "Contract", "Follow-up")
        post `pf' ("`l`i''") ("`phl'") (`b') (`b' - `t'*`se') (`b' + `t'*`se') (2*ttail(`df', abs(`b'/`se'))) (`N') (`C')
    }
}
postclose `pf'
use `out', clear
export delimited using "$working_ANALYSIS/results/estimates/spillover_h4_fe.csv", replace
list, clean noobs
di "H4FE_DONE"
