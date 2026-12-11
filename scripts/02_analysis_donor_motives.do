*-----------------------------------------------
* 02_analysis_donor_motives.do
* How donations relate to beliefs about what the intervention achieves.
* (Word comment C1342, Struwe; relates to C1912)
*
* DESCRIPTIVE. The beliefs are NOT exogenous. Read this before using the output.
*
*   The oTree app_sequence is Consent -> Donation -> survey -> Redirect. The
*   donation is made on the second page of the Donation app; the belief items
*   are on the second page of the survey app. Beliefs are therefore elicited
*   AFTER the decision.
*
*   Worse for interpretation, five quiz pages sit in between, ending in
*   Quiz_results, which shows participants the correct answers on biodiversity,
*   zoonoses and science. Beliefs are thus measured after the decision AND after
*   an information intervention.
*
*   Consequently these are associations. Neither the direction of causation nor
*   post-hoc justification can be ruled out, and the language in the SI says so.
*   The randomized `treatment` is the causal object in this experiment and is
*   reported elsewhere; treatment effects ON beliefs belong to the companion
*   paper (IS, 2026-07-31).
*
* ITEMS (survey/__init__.py). Stem: "How effective do you think the
* intervention is at ...":
*   1 stopping sales during the intervention period
*   2 stopping sales for longer-term periods afterwards
*   3 triggering behavioural change in consumers
*   4 reducing biodiversity loss
*   5 reducing the risk of zoonotic outbreaks
*   intervention_trust: trust that the money reaches the owners (1 Not at all
*   to 5 Greatly)
*
* INPUT:  $working_ANALYSIS/data_prolific/prolific_data_rdy.dta
* OUTPUT: $working_ANALYSIS/results/estimates/donor_motives.csv
*         $working_ANALYSIS/results/tables/donor_motives.tex   (SI Table S16)
*-----------------------------------------------

*--- resolve working dir (standalone-safe) ---------------------------------
if "$working_ANALYSIS" == "" {
    local sd = c(pwd)
    global working_ANALYSIS "`sd'"
}
di as text "working_ANALYSIS = $working_ANALYSIS"

use "$working_ANALYSIS/data_prolific/prolific_data_rdy.dta", clear

di _n "{hline 70}"
di as result "SCALES (verify before interpreting the table)"
di "{hline 70}"
summarize donation
local dmin = r(min)
local dmax = r(max)
di "donation ranges `dmin' to `dmax', n = " r(N)

* Express the donation as a percentage of the endowment so the coefficients
* read as "percentage points of the endowment per scale point". The endowment
* is the observed maximum, 1.50, which is the bonus participants could keep.
local endow = `dmax'
gen double donation_pct = 100 * donation / `endow'
label var donation_pct "Donation (% of endowment)"
quietly summarize donation_pct
di "donation as % of endowment: mean " %5.1f r(mean) ", max " %5.1f r(max)

* NOTE: the first item is `intervention_belief', with no trailing 1. Assuming
* the obvious `intervention_belief1' throws r(111).
foreach v of varlist intervention_belief intervention_belief2 ///
                     intervention_belief3 intervention_belief4 ///
                     intervention_belief5 intervention_trust {
    quietly summarize `v'
    di "  " %-24s "`v'" "  n=" %5.0f r(N) "  range " %2.0f r(min) " to " %2.0f r(max) ///
       "  mean " %5.2f r(mean)
}

* Short labels for the table
local lab1 "Stops sales during the contract"
local lab2 "Stops sales after the contract"
local lab3 "Changes consumer behaviour"
local lab4 "Reduces biodiversity loss"
local lab5 "Reduces zoonotic risk"
local lab6 "Trusts money reaches owners"

tempname pf
postfile `pf' str34 item double(n mean sd rho rho_p beta beta_se beta_p) ///
    using "$working_ANALYSIS/results/estimates/donor_motives.dta", replace

* --- Joint model: all six entered together --------------------------------
* Reported alongside the marginal correlations because the belief items are
* themselves strongly correlated; a marginal association can reflect a general
* optimism about the programme rather than the specific belief named.
quietly regress donation_pct intervention_belief intervention_belief2 ///
    intervention_belief3 intervention_belief4 intervention_belief5 ///
    intervention_trust, robust
local r2 = e(r2)
local nobs = e(N)
estimates store joint

di _n "{hline 70}"
di as result "DONATION AND BELIEFS (marginal correlation, then joint model)"
di "{hline 70}"
di %34s "Item" " | " %6s "mean" " | " %7s "rho" " | " %8s "beta"

local k = 0
foreach v of varlist intervention_belief intervention_belief2 ///
                     intervention_belief3 intervention_belief4 ///
                     intervention_belief5 intervention_trust {
    local ++k
    quietly summarize `v'
    local n = r(N)
    local m = r(mean)
    local s = r(sd)

    quietly spearman donation_pct `v'
    local rho = r(rho)
    local rp  = r(p)

    quietly estimates restore joint
    local b  = _b[`v']
    local se = _se[`v']
    local bp = 2*normal(-abs(`b'/`se'))

    di %34s "`lab`k''" " | " %6.2f `m' " | " %7.3f `rho' " | " %8.3f `b'
    post `pf' ("`lab`k''") (`n') (`m') (`s') (`rho') (`rp') (`b') (`se') (`bp')
}
postclose `pf'

di _n "Joint model: n = `nobs', R-squared = " %5.3f `r2'

* --- Export ----------------------------------------------------------------
preserve
use "$working_ANALYSIS/results/estimates/donor_motives.dta", clear
export delimited using "$working_ANALYSIS/results/estimates/donor_motives.csv", replace
list item n mean rho beta, noobs separator(0)

local BS = char(92)

capture program drop _star
program define _star, rclass
    args p
    if `p' < 0.001      return local s = "***"
    else if `p' < 0.01  return local s = "**"
    else if `p' < 0.05  return local s = "*"
    else                return local s = ""
end

tempname tex
file open `tex' using "$working_ANALYSIS/results/tables/donor_motives.tex", ///
    write replace text

file write `tex' "`BS'begin{tabular}{lrrrr}" _n
file write `tex' "`BS'toprule" _n
file write `tex' " & Mean & & Spearman & Coefficient `BS'`BS'" _n
file write `tex' "Belief about the programme & (SD) & & `BS'(`BS'rho`BS') & (joint model) `BS'`BS'" _n
file write `tex' "`BS'midrule" _n

local N = _N
forvalues i = 1/`N' {
    local it = item[`i']
    local ms = trim(string(mean[`i'], "%12.2f")) + " (" + trim(string(sd[`i'], "%12.2f")) + ")"
    _star `=rho_p[`i']'
    local rs = trim(string(rho[`i'], "%12.3f")) + "`r(s)'"
    _star `=beta_p[`i']'
    local bs = trim(string(beta[`i'], "%12.3f")) + "`r(s)'"
    local ses = "(" + trim(string(beta_se[`i'], "%12.3f")) + ")"
    file write `tex' "`it' & `ms' & & `rs' & `bs' `ses' `BS'`BS'" _n
}

file write `tex' "`BS'bottomrule" _n
file write `tex' "`BS'end{tabular}" _n
file close `tex'
capture program drop _star
restore

di _n "Donor motives -> results/estimates/donor_motives.csv"
di "              -> results/tables/donor_motives.tex"
di "MARKER_DONE"

