*-----------------------------------------------
* 02_analysis_followup_persistence.do
* EXPLORATORY (not in PAP): treatment-vs-control comparison at the
* 12-month follow-up survey (May 2026).
*
* The manuscript's persistence results (H3) cover only the 2-week
* post-contract accounting phase. This script provides the first formal
* estimate of whether treatment-control differences remain 12 months later,
* plus minimum detectable effects (MDES) to quantify the low power.
*
* Sample: original experiment maquis (Control / Treatment) who consented
* to the 2026 follow-up. Assignment from the baseline file overrides
* self-recall (mirrors 03_followup_wta_allocation.do).
*
* Outcomes:
*   primary   still selling wild meat, past 14 days (bushmeat_current_check)
*   secondary share_bushmeat1, share_bushmeat2, importance_bushmeat
*             (among current sellers), openness_index, intention_index
*
* INPUT:  $working_ANALYSIS/processed/2026_followup_rdy.dta
*         $working_ANALYSIS/processed/2025_field_study_surveys.dta (IDs + assignment only)
* OUTPUT: $working_ANALYSIS/results/estimates/followup_persistence.csv
*
* AGGREGATE OUTPUT ONLY - no respondent-level values printed.
* NOTE: results are for author review; not cited in the manuscript yet.
*-----------------------------------------------

use "$working_ANALYSIS/processed/2026_followup_rdy.dta", clear

*--- attach true assignment (baseline overrides self-recall) ---
capture confirm file "$working_ANALYSIS/processed/2025_field_study_surveys.dta"
if _rc {
    di as error "Baseline assignment file not found - aborting"
    exit 601
}
preserve
use maquis_id participation started_project using "$working_ANALYSIS/processed/2025_field_study_surveys.dta", clear
bys maquis_id: keep if _n == 1
tempfile baseline_part
save `baseline_part'
restore
merge m:1 maquis_id using `baseline_part', keep(master match) nogenerate

* Groups from the assignment records, not self-report (IS 2026-10-28): an arm only if assigned AND
* started the contract; everyone else (incl. workshop attendees who withdrew) is a non-participant.
gen byte group3 = 0
replace group3 = 1 if participation == 1 & started_project == 1
replace group3 = 2 if participation == 2 & started_project == 1
label define grp3 0 "Non-participant" 1 "Control" 2 "Treatment", replace
label values group3 grp3

count if !missing(group3) & participation_recall != group3 & !missing(participation_recall)
di as text "Self-recall corrected for " r(N) " respondents (baseline assignment wins)"

*--- Non-participant 12-month rate (DESCRIPTIVE; not randomized) ---------------
* Computed BEFORE the participant-only keep below so the T-vs-C analysis sample
* stays byte-identical. NP = group3==0 (baseline non-participants; self-recall
* fills the unmatched IDs). They were interviewed at the 12-month follow-up but
* never entered the experiment, so this is a descriptive contrast only.
quietly count if fu_consent==1 & group3==0 & !missing(bushmeat_current_check)
local n_np = r(N)
quietly sum bushmeat_current_check if fu_consent==1 & group3==0
local mean_np = r(mean)
di as text "NP 12-month still-selling: n=`n_np' mean=" %5.3f `mean_np'

*--- analysis sample: consented original experiment PARTICIPANTS ---
* (assigned at the workshop AND signed/started the offered contract;
*  matches the manuscript's "experiment participants" concept)
count if fu_consent==1 & inlist(group3,1,2)
di as text "assigned & consented at follow-up (incl. contract decliners): " r(N)
keep if fu_consent==1 & inlist(group3,1,2) & started_project==1
gen byte treat2 = (group3==2)
count if treat2==1
local nT = r(N)
count if treat2==0
local nC = r(N)
di as result _n "12-month persistence sample (signed contracts): `nT' treatment, `nC' control"

gen byte still_selling = bushmeat_current_check
gen byte stopped = 1 - still_selling if !missing(still_selling)

tempname pf
postfile `pf' str40 outcome double(n_treat n_control mean_treat mean_control diff se_diff p_ols p_exact mdes n_np mean_np) ///
    using "$working_ANALYSIS/results/estimates/followup_persistence.dta", replace

*--- helper: MDES (80% power, alpha=.05, two-sided): 2.8*SE-scale ---

*--- (1) binary outcomes: Fisher exact + LPM ---
foreach v in still_selling stopped {
    quietly count if treat2==1 & !missing(`v')
    local nt = r(N)
    quietly count if treat2==0 & !missing(`v')
    local nc = r(N)
    quietly sum `v' if treat2==1
    local mt = r(mean)
    quietly sum `v' if treat2==0
    local mc = r(mean)
    quietly tab treat2 `v', exact
    local pex = r(p_exact)
    quietly reg `v' treat2, vce(hc3)
    local b  = _b[treat2]
    local se = _se[treat2]
    local pols = 2*ttail(e(df_r), abs(`b'/`se'))
    * MDES for two proportions at pooled p
    local pbar = (`mt'*`nt' + `mc'*`nc')/(`nt'+`nc')
    local mdes = 2.8*sqrt(`pbar'*(1-`pbar')*(1/`nt' + 1/`nc'))
    * NP columns carry the descriptive Non-participant rate on the still_selling
    * row only (the sole outcome fig_persistence.R panel d consumes); missing else.
    if "`v'" == "still_selling" {
        post `pf' ("`v'") (`nt') (`nc') (`mt') (`mc') (`b') (`se') (`pols') (`pex') (`mdes') (`n_np') (`mean_np')
    }
    else {
        post `pf' ("`v'") (`nt') (`nc') (`mt') (`mc') (`b') (`se') (`pols') (`pex') (`mdes') (.) (.)
    }
    di as result "`v': T=" %5.3f `mt' " C=" %5.3f `mc' " diff=" %6.3f `b' " p(exact)=" %5.3f `pex' " MDES=" %5.3f `mdes'
}

*--- (2) continuous / ordinal outcomes ---
* among current sellers: intensity and dependence
* among all consented: attitude indices
foreach spec in "share_bushmeat1 sellers" "share_bushmeat2 sellers" "importance_bushmeat sellers" "openness_index all" "intention_index all" {
    local v    : word 1 of `spec'
    local samp : word 2 of `spec'
    capture confirm variable `v'
    if _rc {
        di as text "`v' not found - skipped"
        continue
    }
    local cond ""
    if "`samp'"=="sellers" local cond "& still_selling==1"
    quietly count if treat2==1 & !missing(`v') `cond'
    local nt = r(N)
    quietly count if treat2==0 & !missing(`v') `cond'
    local nc = r(N)
    if `nt' < 2 | `nc' < 2 {
        di as text "`v': insufficient observations (`nt' T / `nc' C) - skipped"
        continue
    }
    quietly sum `v' if treat2==1 `cond'
    local mt = r(mean)
    quietly sum `v' if treat2==0 `cond'
    local mc = r(mean)
    quietly reg `v' treat2 if 1==1 `cond', vce(hc3)
    local b  = _b[treat2]
    local se = _se[treat2]
    local pols = 2*ttail(e(df_r), abs(`b'/`se'))
    quietly ranksum `v' if 1==1 `cond', by(treat2)
    local pex = 2*normprob(-abs(r(z)))
    * MDES in outcome units: 2.8 * SD * sqrt(1/nt+1/nc)
    quietly sum `v' if 1==1 `cond'
    local mdes = 2.8*r(sd)*sqrt(1/`nt' + 1/`nc')
    post `pf' ("`v' [`samp']") (`nt') (`nc') (`mt') (`mc') (`b') (`se') (`pols') (`pex') (`mdes') (.) (.)
    di as result "`v' [`samp']: T=" %5.2f `mt' " C=" %5.2f `mc' " diff=" %6.2f `b' " p(OLS)=" %5.3f `pols' " p(ranksum)=" %5.3f `pex' " MDES=" %5.2f `mdes'
}

postclose `pf'

preserve
use "$working_ANALYSIS/results/estimates/followup_persistence.dta", clear
export delimited using "$working_ANALYSIS/results/estimates/followup_persistence.csv", replace
restore

di _n "Persistence estimates written to results/estimates/followup_persistence.csv"
di "MARKER_DONE"
