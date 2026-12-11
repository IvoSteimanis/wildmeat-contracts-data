*-----------------------------------------------
* 02_robustness_attrition_bounds.do
* Lee (2009) attrition bounds for the DiD treatment effects
* (BV comment #1037 / Word comment C1193)
*
* INPUT:  $working_ANALYSIS/processed/fieldexperiment_daily.dta
* OUTPUT: $working_ANALYSIS/results/estimates/lee_bounds.csv
*         $working_ANALYSIS/results/tables/attrition_bounds.tex  (SI Table S12)
*
* REWRITTEN 2026-07-31. The previous version was wrong in three ways and its
* output should not be compared with earlier runs:
*
*   (i)  It was not Lee (2009). It dropped exactly one control maquis, the one
*        with the highest (or lowest) outcome, which is 1/22 = 4.5% rather than
*        the trimming proportion implied by differential attrition.
*   (ii) It bounded the CONTRACT period, where attrition is zero in both arms
*        (22 C / 32 T all observed), so there was nothing to bound. Differential
*        attrition is at FOLLOW-UP: 3 of 32 treatment maquis are unobserved
*        against 0 of 22 control.
*   (iii) It compared raw contract-period means across arms, with no baseline
*        differencing. That is not the DiD the manuscript reports, which is why
*        its "naive" any-sale figure was -70.40 against the headline -72.41.
*
* This version bounds the DiD directly. The unit-level statistic is the change
* from each maquis' own baseline mean, so the arm difference in that change is
* the two-period DiD. Bounds are computed with -leefrac- (see the 2026-12-09 note below).
* 2026-12-09 (audit 2026-12-08, B8): bounds from -leefrac- (scripts/libraries/stata/leefrac.ado),
* not -leebounds-. leebounds trims tied values at the cutoff as whole units, so its bounds moved
* with float vs double storage; leefrac trims fractionally (exact Lee 2009), takes SEs from 999
* bootstrap draws stratified by arm (seed 20261209), and reports the Imbens-Manski (2004) 95% CI
* for the effect. ci_low/ci_high hold that CI on both bound rows.
*
* Sample: the 53 maquis with baseline accounting data (22 C / 31 T). Maquis 279
* is excluded throughout because it has no baseline period; it is dropped from
* the main estimates for the same reason, and its absence is a missing baseline
* rather than attrition from the endline.
*-----------------------------------------------

*--- resolve working dir (standalone-safe) ---------------------------------
if "$working_ANALYSIS" == "" {
    local sd = c(pwd)
    global working_ANALYSIS "`sd'"
}
di as text "working_ANALYSIS = $working_ANALYSIS"
adopath ++ "$working_ANALYSIS/scripts/libraries/stata"

use "$working_ANALYSIS/processed/fieldexperiment_daily.dta", clear

* --- Outcomes (same three as the main DiD table) ---
gen y1 = sold_bushmeat_today * 100
gen y2 = total_bushmeat_sold_w
gen y3 = bushmeat_revenue_share_w
local labs `" "Any wild-meat sale (pp)" "Wild-meat dishes/day" "Revenue share (pp)" "'

* --- Collapse to maquis x phase means, then widen ---
collapse (mean) y1 y2 y3, by(maquis_id treat phase_num)
reshape wide y1 y2 y3, i(maquis_id treat) j(phase_num)

* --- Restrict to maquis with a baseline period ---
gen has_base = !missing(y11)
quietly count
di _n "maquis in daily file            = " r(N)
quietly count if has_base
di "with baseline (bounds sample)    = " r(N)
keep if has_base

* --- Attrition structure within the bounds sample ---
gen obs_fu = !missing(y13)
di _n "{hline 70}"
di as result "ATTRITION WITHIN THE BOUNDS SAMPLE (maquis with baseline)"
di "{hline 70}"
foreach t in 0 1 {
    quietly count if treat == `t'
    local n`t' = r(N)
    quietly count if treat == `t' & obs_fu
    local k`t' = r(N)
    local arm = cond(`t' == 0, "Control  ", "Treatment")
    di "`arm': `k`t'' of `n`t'' observed at follow-up (retention " ///
        %5.3f (`k`t''/`n`t'') ")"
}
local ret0 = `k0'/`n0'
local ret1 = `k1'/`n1'
local trim = (`ret0' - `ret1')/`ret0'
di "Differential attrition trims the control arm by " %5.3f `trim' ///
    " (= (q - p)/q, Lee 2009)"
di "Contract period: all maquis observed, so bounds there are degenerate."

* --- Changes from own baseline: the arm difference in these IS the DiD ---
forvalues k = 1/3 {
    gen d`k'_contract = y`k'2 - y`k'1
    gen d`k'_followup = y`k'3 - y`k'1
}

* Bounds are reported with bootstrap standard errors (leefrac). They are
* identification bounds on the point estimate, not confidence intervals, and
* without the SEs a reader would take "the identified set excludes zero" for
* statistical significance. For the follow-up dishes outcome the upper bound is
* in fact not distinguishable from zero, which is what the manuscript reports.
tempname pf
postfile `pf' str40 outcome str12 phase str12 bound ///
    double(estimate se ci_low ci_high) ///
    using "$working_ANALYSIS/results/estimates/lee_bounds.dta", replace

forvalues k = 1/3 {
    local lab : word `k' of `labs'
    di _n "{hline 70}"
    di as result "`lab'"
    di "{hline 70}"

    * ---- Contract period: no attrition, so the DiD is point identified ----
    quietly regress d`k'_contract treat
    local naive_c  = _b[treat]
    local naive_cs = _se[treat]
    di "  Contract  DiD (no attrition, bounds degenerate): " %8.2f `naive_c'
    foreach b in Naive Lower Upper {
        post `pf' ("`lab'") ("Contract") ("`b'") (`naive_c') (`naive_cs') ///
            (`naive_c' - 1.96*`naive_cs') (`naive_c' + 1.96*`naive_cs')
    }

    * ---- Follow-up: differential attrition, Lee bounds ----
    quietly regress d`k'_followup treat
    local naive_f  = _b[treat]
    local naive_fs = _se[treat]
    di "  Follow-up DiD (complete cases):               " %8.2f `naive_f'
    post `pf' ("`lab'") ("Follow-up") ("Naive") (`naive_f') (`naive_fs') ///
        (`naive_f' - 1.96*`naive_fs') (`naive_f' + 1.96*`naive_fs')

    leefrac d`k'_followup, treat(treat) select(obs_fu)
    foreach b in lower upper {
        local B = proper("`b'")
        di "  Lee (2009) `b' bound: " %8.2f r(`b') "  (bootstrap SE " %5.2f r(se_`b') ")"
        post `pf' ("`lab'") ("Follow-up") ("`B'") (r(`b')) (r(se_`b')) ///
            (r(ci_lower)) (r(ci_upper))
    }
}

postclose `pf'

preserve
use "$working_ANALYSIS/results/estimates/lee_bounds.dta", clear
export delimited using "$working_ANALYSIS/results/estimates/lee_bounds.csv", replace
list, noobs separator(0)

*-----------------------------------------------
* SI Table S12: booktabs fragment for si.qmd
*-----------------------------------------------
local BS = char(92)

tempname tex
file open `tex' using "$working_ANALYSIS/results/tables/attrition_bounds.tex", ///
    write replace text

file write `tex' "`BS'begin{tabular}{llrcc}" _n
file write `tex' "`BS'toprule" _n
file write `tex' " & & Estimated & Identified & 95`BS'% CI `BS'`BS'" _n
file write `tex' "Outcome & Period & effect & set & (Imbens-Manski) `BS'`BS'" _n
file write `tex' "`BS'midrule" _n

* explicit order, matching the main text; -levelsof- would sort alphabetically
* and put revenue share ahead of dishes
local outs `" "Any wild-meat sale (pp)" "Wild-meat dishes/day" "Revenue share (pp)" "'
local first = 1
foreach o of local outs {
    if `first' == 0 file write `tex' "`BS'addlinespace" _n
    local first = 0
    foreach ph in "Contract" "Follow-up" {
        quietly summarize estimate if outcome == "`o'" & phase == "`ph'" & bound == "Naive", meanonly
        local nv = trim(string(r(mean), "%12.2f"))
        quietly summarize estimate if outcome == "`o'" & phase == "`ph'" & bound == "Lower", meanonly
        local lo = trim(string(r(mean), "%12.2f"))
        quietly summarize estimate if outcome == "`o'" & phase == "`ph'" & bound == "Upper", meanonly
        local hi = trim(string(r(mean), "%12.2f"))
        * Imbens-Manski 95% CI for the effect (stored on both bound rows; 2026-12-09)
        quietly summarize ci_low if outcome == "`o'" & phase == "`ph'" & bound == "Lower", meanonly
        local cl = trim(string(r(mean), "%12.2f"))
        quietly summarize ci_high if outcome == "`o'" & phase == "`ph'" & bound == "Upper", meanonly
        local ch = trim(string(r(mean), "%12.2f"))

        lab_outcome "`o'"
        local rowlab = cond("`ph'" == "Contract", "`s(lab)'", "")
        if "`ph'" == "Contract" {
            * no attrition: the effect is point identified, so there is no set
            if "$LAB_T" == "" do "$working_ANALYSIS/scripts/00_labels.do"
            lab_period "`ph'"
            file write `tex' "`rowlab' & `s(lab)' & `nv' & point identified & [`cl', `ch'] `BS'`BS'" _n
        }
        else {
            lab_period "`ph'"
            file write `tex' "`rowlab' & `s(lab)' & `nv' & [`lo', `hi'] & [`cl', `ch'] `BS'`BS'" _n
        }
    }
}

file write `tex' "`BS'bottomrule" _n
file write `tex' "`BS'end{tabular}" _n
file close `tex'
restore

di _n "Lee bounds written to results/estimates/lee_bounds.csv"
di "Attrition bounds .tex written to results/tables/attrition_bounds.tex"
di "MARKER_DONE"
