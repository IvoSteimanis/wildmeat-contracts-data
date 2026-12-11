*-----------------------------------------------
* Zero sellers: restaurants recording no wild meat sale on ANY observed day of
* a phase (IS comments 41/42, 2026-08-12).
*
* The DiD estimates describe average frequency and volume. This counts the
* extensive margin at the restaurant level, which is what the comment asks for:
* how many treated restaurants stopped altogether, and stayed stopped after
* payments ended.
*
* Uses the raw binary sold_bushmeat_today rather than the winsorized variant,
* because the question is whether any sale occurred, not how large it was.
*
* INPUT:  processed/fieldexperiment_daily.dta
* OUTPUT: results/estimates/followup_zero_sellers.csv
* AGGREGATE OUTPUT ONLY.
*-----------------------------------------------

if "$working_ANALYSIS" == "" {
    capture log close _all
    global working_ANALYSIS "`c(pwd)'"
}
di "working_ANALYSIS = $working_ANALYSIS"

version 16
set more off

use "$working_ANALYSIS\processed\fieldexperiment_daily.dta", clear

* estimation sample only (2026-10-16): maquis without baseline days (279) are
* excluded, consistent with the 31 treated maquis used elsewhere.
keep if est_sample == 1

collapse (max) any_sale = sold_bushmeat_today ///
         (count) days_obs = sold_bushmeat_today, by(maquis_id treat phase_num)

gen byte zero_seller = (any_sale == 0) if !missing(any_sale)

label define phaselbl 1 "Baseline" 2 "Contract" 3 "Follow-up", replace
label values phase_num phaselbl

di "--- zero sellers by phase and arm ---"
collapse (sum) n_zero_sellers = zero_seller ///
         (count) n_maquis = zero_seller ///
         (mean) mean_days_obs = days_obs, by(phase_num treat)
gen double share_zero = n_zero_sellers / n_maquis
order phase_num treat n_maquis n_zero_sellers share_zero mean_days_obs
list, clean noobs
export delimited using "$working_ANALYSIS/results/estimates/followup_zero_sellers.csv", replace

di "ZEROSELLERS_DONE"
