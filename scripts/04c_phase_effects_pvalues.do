*-----------------------------------------------
* 04c_phase_effects_pvalues.do  (2026-11-20)
* Adds standard errors and two-sided p-values to the DiD phase effects and the
* daily margins, so the main text can report estimate, 95% CI and p for every
* number (IS comment 58, round 2026-11-13).
*
* The CIs in phase_effects.csv / daily_margins.csv are normal-Wald intervals
* from the mixed model with restaurant-clustered SEs (estimate +/- 1.96 SE; the
* recovered SE reproduces the SEs in main_did_accounting.tex, e.g. 9.11 for the
* contract-period any-sale effect). p is therefore recovered exactly as
* 2*Phi(-|estimate/SE|).
*
* INPUT:  results/estimates/phase_effects.csv, daily_margins.csv
* OUTPUT: results/estimates/phase_effects_p.csv, daily_margins_lastday_p.csv
*-----------------------------------------------
if "$working_ANALYSIS" == "" {
    local sd = c(pwd)
    global working_ANALYSIS "`sd'"
}

import delimited "$working_ANALYSIS/results/estimates/phase_effects.csv", varnames(1) asdouble clear
gen double se = (conf_high - conf_low) / (2 * invnormal(0.975))
gen double p  = 2 * normal(-abs(estimate / se))
* symmetry check: a normal-Wald CI is centred on the estimate
assert abs((conf_high + conf_low) / 2 - estimate) < 1e-6
export delimited using "$working_ANALYSIS/results/estimates/phase_effects_p.csv", replace

import delimited "$working_ANALYSIS/results/estimates/daily_margins.csv", varnames(1) asdouble clear
quietly summarize sales_date
keep if sales_date == r(max)
gen double se = (conf_high - conf_low) / (2 * invnormal(0.975))
gen double p  = 2 * normal(-abs(estimate / se))
assert abs((conf_high + conf_low) / 2 - estimate) < 1e-6
format sales_date %td
export delimited using "$working_ANALYSIS/results/estimates/daily_margins_lastday_p.csv", replace
di "MARKER_DONE"
