*-----------------------------------------------
* 02_analysis_persistence_decomposition.do (added 2026-10-16; decisions.md same date)
* DESCRIPTIVE, not pre-registered. Who drives the drop in the share of days with
* any wild meat sale? For each maquis (estimation sample), the share of recorded
* days with a wild meat sale in the baseline (B), contract (C) and follow-up (F)
* periods. Maquis with B > 0 ("baseline sellers") are classified per period as
*   stopped (no sale day), reduced (0 < share < B), same or more (share >= B),
*   no data (no records in that period). Maquis with B = 0 are split into
*   started (any sale in the period) and never_sold (none in the period).
* Contribution of each group to the treated arm's mean drop: sum of (B - X) in
* the group divided by the number of treated maquis observed in that period
* (maquis with B = 0 are in the denominator and contribute 0).
* Conditioning on recorded baseline sales (measured after assignment) makes this
* descriptive; it is not an effect estimate.
*
* INPUT:  processed/fieldexperiment_daily.dta
* OUTPUT: results/estimates/persistence_decomposition.csv
*         (block, arm, period, group, n, mean_base, mean_period, contrib_pp,
*          share_of_drop); block "arm_means" holds the raw arm means.
* AGGREGATE OUTPUT ONLY.
*-----------------------------------------------
if "$working_ANALYSIS" == "" {
    capture log close _all
    global working_ANALYSIS "`c(pwd)'"
}
version 16
set more off

use maquis_id treat phase_num has_baseline sold_bushmeat_today ///
    using "$working_ANALYSIS/processed/fieldexperiment_daily.dta", clear
keep if has_baseline == 1
collapse (mean) s = sold_bushmeat_today, by(maquis_id treat phase_num)
replace s = 100 * s
reshape wide s, i(maquis_id treat) j(phase_num)
rename (s1 s2 s3) (B C F)
gen str6 arm = cond(treat == 1, "PC", "Poster")
quietly count
di "Maquis: " r(N)

tempname pf
postfile `pf' str10 block str6 arm str9 period str14 group double(n mean_base mean_period contrib_pp share_of_drop) ///
    using "$working_ANALYSIS/results/estimates/persistence_decomposition.dta", replace

foreach p in C F {
    local lab = cond("`p'" == "C", "contract", "follow-up")
    * raw arm means (maquis observed in that period)
    foreach a in PC Poster {
        quietly summarize B if arm == "`a'" & !missing(`p')
        local mb = r(mean)
        local n  = r(N)
        quietly summarize `p' if arm == "`a'" & !missing(`p')
        post `pf' ("arm_means") ("`a'") ("`lab'") ("all") (`n') (`mb') (r(mean)) (.) (.)
        di "`a' `lab': n = `n', B = " %5.1f `mb' ", X = " %5.1f r(mean)
    }
    * groups among baseline sellers, both arms
    gen str14 g = ""
    * no recorded sale at baseline: split by whether the maquis records any
    * wild meat sale in this period (2026-10-16, Ivo)
    replace g = "never_sold"   if B == 0 & (missing(`p') | `p' == 0)
    replace g = "started"      if B == 0 & !missing(`p') & `p' > 0
    replace g = "no_data"      if B > 0 & missing(`p')
    replace g = "stopped"      if B > 0 & !missing(`p') & `p' == 0
    replace g = "reduced"      if B > 0 & !missing(`p') & `p' > 0 & `p' < B
    replace g = "same_or_more" if B > 0 & !missing(`p') & `p' >= B
    foreach a in PC Poster {
        quietly count if arm == "`a'" & !missing(`p')
        local N = r(N)
        quietly summarize B if arm == "`a'" & !missing(`p')
        local totdrop = r(sum)
        quietly summarize `p' if arm == "`a'" & !missing(`p')
        local totdrop = `totdrop' - r(sum)
        foreach gg in never_sold started stopped reduced same_or_more no_data {
            quietly count if arm == "`a'" & g == "`gg'"
            local ng = r(N)
            if `ng' == 0 continue
            quietly summarize B if arm == "`a'" & g == "`gg'"
            local mb = r(mean)
            local sb = r(sum)
            if "`gg'" == "no_data" {
                post `pf' ("groups") ("`a'") ("`lab'") ("`gg'") (`ng') (`mb') (.) (.) (.)
                continue
            }
            quietly summarize `p' if arm == "`a'" & g == "`gg'"
            local mx = r(mean)
            local c  = (`sb' - r(sum)) / `N'
            local sh = (`sb' - r(sum)) / `totdrop'
            post `pf' ("groups") ("`a'") ("`lab'") ("`gg'") (`ng') (`mb') (`mx') (`c') (`sh')
            di "  `a' `lab' `gg': n = `ng', B = " %5.1f `mb' ", X = " %5.1f `mx' ", contrib = " %5.1f `c' " pp, share = " %5.2f `sh'
        }
    }
    drop g
}
postclose `pf'
use "$working_ANALYSIS/results/estimates/persistence_decomposition.dta", clear
export delimited using "$working_ANALYSIS/results/estimates/persistence_decomposition.csv", replace
di "PERSISTENCE_DECOMP_DONE"
