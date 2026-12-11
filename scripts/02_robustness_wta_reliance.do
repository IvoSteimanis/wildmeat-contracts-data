*-----------------------------------------------
* 02_robustness_wta_reliance.do
* EXPLORATORY (not in PAP): is 12-month willingness-to-accept (WTA) a contract
* associated with BASELINE wild-meat reliance, among current sellers who completed
* the MPL?
*
* Motivation: the at-scale cost-effectiveness projection multiplies enrolled vendors
* by the experiment's avoided-supply effect. If low-WTA (cheap-to-enroll) vendors are
* also low-reliance, coverage bought at the study price delivers below-average avoided
* supply per euro -> the projection is optimistic (adverse selection along the demand
* curve). A positive WTA-reliance rank correlation would flag this; a null (given low
* power) is only weak evidence against it.
*
* Sample: 2026 follow-up respondents, current sellers (bushmeat_current_check==1) with
*         a usable MPL WTA. Prior group from baseline (baseline overrides self-recall).
* WTA:    wta_followup (main coding: first acceptance since 2026-12-09, decisions.md; CFA/week);
*         always_reject coded 70000
*         (right-censored above the 65,000 ceiling) for ranking only.
* Reliance:
*   PRIMARY   (survey, full T/C/NP): baseline-2025 share_bushmeat1 (+ importance_bushmeat)
*   ROBUST    (accounting, experimental subset): pre-intervention bushmeat_sales_share
* Statistic: Spearman rank rho (scale-free, robust to censoring & small N) + p + n.
*
* INPUT:  $working_ANALYSIS/processed/2026_followup_rdy.dta
*         $working_ANALYSIS/processed/2025_field_study_surveys.dta (IDs + assignment)
*         $working_ANALYSIS/processed/2025_baseline_rdy.dta        (survey reliance)
*         accounting phase file (auto-detected)                    (accounting reliance)
* OUTPUT: $working_ANALYSIS/results/estimates/wta_reliance_corr.csv   (rho/p/n table)
*         $working_ANALYSIS/results/estimates/wta_reliance_points.csv (de-identified
*                                                                      pairs for R scatter)
*
* AGGREGATE / DE-IDENTIFIED OUTPUT ONLY - no names, GPS, phone, or respondent-level IDs
* are printed or exported. maquis_id is NOT written to the points file.
*-----------------------------------------------

version 16
set more off

*--- resolve working dir (standalone-safe) ---------------------------------
* Mirror the pipeline: prefer an already-set global, else use current dir.
* NOTE: `confirm` has no `global` subcommand, so the previous guard
* (capture confirm global working_ANALYSIS) always set _rc != 0 and silently
* clobbered a correctly-set global with c(pwd). Test the macro directly.
if "$working_ANALYSIS" == "" {
    * Standalone only, same guard as _audit_waterfall.do. Closing the log
    * unconditionally here closed run.do's master log with nothing to reopen
    * it, so every script registered after this one ran unlogged. Found
    * 2026-08-12: the log ended at 26 of 29 scripts while the run itself
    * completed and wrote all its output.
    capture log close _all
    local sd = c(pwd)
    global working_ANALYSIS "`sd'"
}
di as text "working_ANALYSIS = $working_ANALYSIS"

*==========================================================================
* 1. Load follow-up + attach true prior-study assignment
*==========================================================================
use "$working_ANALYSIS/processed/2026_followup_rdy.dta", clear

capture confirm file "$working_ANALYSIS/processed/2025_field_study_surveys.dta"
if _rc {
    di as error "Baseline assignment file not found - aborting"
    exit 601
}
preserve
    use maquis_id participation started_project using ///
        "$working_ANALYSIS/processed/2025_field_study_surveys.dta", clear
    bys maquis_id: keep if _n == 1
    tempfile base_part
    save `base_part'
restore
merge m:1 maquis_id using `base_part', keep(master match) nogenerate

* Groups from the assignment records, not self-report (IS 2026-10-28), as in 02_analysis_wta_participation.do
gen byte group3 = 0
replace group3 = 1 if participation == 1 & started_project == 1
replace group3 = 2 if participation == 2 & started_project == 1
label define grp3 0 "Non-participant" 1 "Control" 2 "Treatment", replace
label values group3 grp3

*==========================================================================
* 2. Build the WTA measure (current sellers with usable MPL)
*==========================================================================
* has_mpl: completed the price list
capture confirm variable accept_10000
if _rc {
    di as error "accept_10000 not found - MPL vars missing; aborting"
    exit 111
}
gen byte has_mpl = (accept_10000 != .)

* wta_rank: continuous WTA for ranking. always_reject (WTA>65k) -> 70000.
gen double wta_rank = wta_followup
capture confirm variable always_reject
if !_rc replace wta_rank = 70000 if always_reject == 1 & has_mpl == 1

* current sellers only, with a usable WTA
gen byte insample = (bushmeat_current_check == 1) & has_mpl == 1 & !missing(wta_rank)

quietly count if insample
di as text "Current sellers with usable WTA (n) = " r(N)
quietly count if insample & always_reject == 1
di as text "  of which right-censored (WTA>65k)  = " r(N)

*==========================================================================
* 3. PRIMARY: survey baseline reliance (share_bushmeat1), full T/C/NP
*==========================================================================
* Merge baseline-2025 survey reliance (do not overwrite 2026-measured copies).
preserve
    capture confirm file "$working_ANALYSIS/processed/2025_baseline_rdy.dta"
    if _rc {
        di as error "2025_baseline_rdy.dta not found - skipping survey arm"
        tempfile bsurv
        clear
        set obs 0
        gen double maquis_id = .
        save `bsurv'
    }
    else {
        use "$working_ANALYSIS/processed/2025_baseline_rdy.dta", clear
        keep maquis_id share_bushmeat1 share_bushmeat2 importance_bushmeat
        bys maquis_id: keep if _n == 1
        rename share_bushmeat1     bl_share_bushmeat1
        rename share_bushmeat2     bl_share_bushmeat2
        rename importance_bushmeat bl_importance_bushmeat
        tempfile bsurv
        save `bsurv'
    }
restore
merge m:1 maquis_id using `bsurv', keep(master match) nogenerate

*==========================================================================
* 4. ROBUSTNESS: accounting pre-intervention reliance (experimental subset)
*==========================================================================
* Auto-detect the phase-level accounting file that holds phase_num +
* bushmeat_sales_share, collapse the baseline phase (phase_num==1) per maquis.
local acct_found 0
foreach f in phase_collapsed weekly_data fieldexperiment_daily {
    capture confirm file "$working_ANALYSIS/processed/`f'.dta"
    if !_rc & `acct_found'==0 {
        preserve
            use "$working_ANALYSIS/processed/`f'.dta", clear
            capture confirm variable phase_num
            local ok_phase = (_rc==0)
            capture confirm variable bushmeat_sales_share
            local ok_share = (_rc==0)
            if `ok_phase' & `ok_share' {
                keep if phase_num == 1
                collapse (mean) bl_acct_bushmeat_share = bushmeat_sales_share, by(maquis_id)
                tempfile bacct
                save `bacct'
                local acct_found 1
                di as text "Accounting baseline reliance sourced from: `f'.dta"
            }
        restore
    }
}
if `acct_found' {
    merge m:1 maquis_id using `bacct', keep(master match) nogenerate
}
else {
    di as text "No phase-level accounting file with bushmeat_sales_share found - accounting arm skipped"
    gen double bl_acct_bushmeat_share = .
}

* 2026-10-16 (decisions.md, same date): baseline VOLUME, wild-meat dishes per day,
* pre-intervention mean of total_bushmeat_sold_w (the winsorized outcome of the
* main specification). The cost-of-stopping argument is about volume, not share.
preserve
    use maquis_id phase_num total_bushmeat_sold_w using ///
        "$working_ANALYSIS/processed/fieldexperiment_daily.dta", clear
    keep if phase_num == 1
    collapse (mean) bl_acct_dishes = total_bushmeat_sold_w, by(maquis_id)
    tempfile bdish
    save `bdish'
restore
merge m:1 maquis_id using `bdish', keep(master match) nogenerate

*==========================================================================
* 5. Correlations -> CSV (aggregate only)
*==========================================================================
tempname pf
file open `pf' using "$working_ANALYSIS/results/estimates/wta_reliance_corr.csv", write replace
file write `pf' "arm,reliance_var,sample,n,spearman_rho,spearman_p,pearson_r,pearson_p,rho_ci_lo,rho_ci_hi" _n

* 95% CI for a Spearman rho: Fisher z with the Bonett-Wright (2000) variance
* (1 + rho^2/2)/(n - 3 - k), k = number of partialled-out covariates (added 2026-10-16).
capture program drop _rhoci
program define _rhoci, rclass
    args rho n k
    local z  = atanh(`rho')
    local se = sqrt((1 + `rho'^2/2)/(`n' - 3 - `k'))
    return scalar lo = tanh(`z' - invnormal(0.975)*`se')
    return scalar hi = tanh(`z' + invnormal(0.975)*`se')
end

* helper program: writes one row given a reliance var + sample condition + label
capture program drop _corrrow
program define _corrrow
    args pf relvar samplecond armlab samplab
    quietly count if (`samplecond') & !missing(`relvar')
    local n = r(N)
    if `n' >= 4 {
        quietly spearman wta_rank `relvar' if (`samplecond') & !missing(`relvar')
        local rho = r(rho)
        local sp  = r(p)
        quietly correlate wta_rank `relvar' if (`samplecond') & !missing(`relvar')
        matrix C = r(C)
        local pr = C[2,1]
        * pearson p via ttail
        local tstat = `pr'*sqrt((`n'-2)/(1-`pr'^2))
        local pp = 2*ttail(`n'-2, abs(`tstat'))
        _rhoci `rho' `n' 0
        local lo = r(lo)
        local hi = r(hi)
        file write `pf' "`armlab',`relvar',`samplab',`n',`rho',`sp',`pr',`pp',`lo',`hi'" _n
        di as text "`armlab' | `relvar' | `samplab' | n=`n' | rho=" %5.3f `rho' " p=" %5.3f `sp' " CI [" %5.2f `lo' ", " %5.2f `hi' "]"
    }
    else {
        file write `pf' "`armlab',`relvar',`samplab',`n',.,.,.,.,.,." _n
        di as text "`armlab' | `relvar' | `samplab' | n=`n' (too few - skipped)"
    }
end

* PRIMARY (survey reliance, full current-seller sample)
_corrrow `pf' bl_share_bushmeat1     "insample"                    "survey"     "all_sellers"
_corrrow `pf' bl_importance_bushmeat "insample"                    "survey"     "all_sellers"
* PRIMARY excluding right-censored (WTA<=65k only)
_corrrow `pf' bl_share_bushmeat1     "insample & always_reject!=1" "survey"     "uncensored"
* by prior group (treatment / control) - descriptive
_corrrow `pf' bl_share_bushmeat1     "insample & group3==2"        "survey"     "treatment"
_corrrow `pf' bl_share_bushmeat1     "insample & group3==1"        "survey"     "control"
* ROBUSTNESS (accounting reliance, experimental subset)
_corrrow `pf' bl_acct_bushmeat_share "insample"                    "accounting" "experimental"
* VOLUME (accounting dishes/day, experimental subset; added 2026-10-16)
_corrrow `pf' bl_acct_dishes         "insample"                    "accounting" "experimental"

*--------------------------------------------------------------------------
* 5b. BASELINE (2025) WTA x reliance (added 2026-10-16; decisions.md same date)
*     Hypothetical stated WTA, ordinal 1-8 (8 = "not at any price"; 0 is
*     missing as coded in 01_2), wild-meat maquis of the 2025 baseline survey.
*     Contract length (2/4/8 weeks) was randomized per respondent, so the
*     partial rows residualize both ranks on contract length.
*--------------------------------------------------------------------------
preserve
    use "$working_ANALYSIS/processed/2025_baseline_rdy.dta", clear
    keep if bushmeat_maquis == 1 & !missing(wta_stop_bushmeat)
    keep maquis_id wta_stop_bushmeat contract_length share_bushmeat1
    bys maquis_id: keep if _n == 1
    merge m:1 maquis_id using `bdish', keep(master match) nogenerate
    gen double wta_rank = wta_stop_bushmeat
    gen byte all = 1
    quietly count
    di as text "Baseline WTA, wild-meat maquis with a WTA (n) = " r(N)

    _corrrow `pf' share_bushmeat1 "all" "baseline_wta" "all_wm_maquis"
    _corrrow `pf' bl_acct_dishes  "all" "baseline_wta" "experimental"

    * partial Spearman net of contract length
    foreach rv in share_bushmeat1 bl_acct_dishes {
        tempvar rw rr ew er
        quietly egen double `rw' = rank(wta_rank)  if !missing(`rv', contract_length)
        quietly egen double `rr' = rank(`rv')      if !missing(`rw')
        quietly regress `rw' i.contract_length
        quietly predict double `ew' if e(sample), residuals
        quietly regress `rr' i.contract_length
        quietly predict double `er' if e(sample), residuals
        quietly correlate `ew' `er'
        local n   = r(N)
        local rho = r(rho)
        quietly levelsof contract_length if !missing(`ew')
        local k = r(r) - 1
        local tstat = `rho'*sqrt((`n'-2-`k')/(1-`rho'^2))
        local sp = 2*ttail(`n'-2-`k', abs(`tstat'))
        _rhoci `rho' `n' `k'
        local lo = r(lo)
        local hi = r(hi)
        file write `pf' "baseline_wta,`rv',partial_contract_length,`n',`rho',`sp',.,.,`lo',`hi'" _n
        di as text "baseline_wta | `rv' | partial | n=`n' | rho=" %5.3f `rho' " p=" %5.3f `sp' " CI [" %5.2f `lo' ", " %5.2f `hi' "]"
        drop `rw' `rr' `ew' `er'
    }
restore

file close `pf'
di as text "Wrote wta_reliance_corr.csv"

*==========================================================================
* 6. De-identified pairs for R scatter (NO maquis_id, NO PII)
*==========================================================================
preserve
    keep if insample
    * group label as string for the figure; reliance + WTA only
    gen str12 prior_group = ""
    replace prior_group = "Treatment"       if group3==2
    replace prior_group = "Control"         if group3==1
    replace prior_group = "Non-participant" if group3==0
    gen byte censored = (always_reject==1)
    keep wta_followup wta_rank censored prior_group ///
         bl_share_bushmeat1 bl_importance_bushmeat bl_acct_bushmeat_share bl_acct_dishes
    order prior_group wta_followup wta_rank censored ///
          bl_share_bushmeat1 bl_importance_bushmeat bl_acct_bushmeat_share bl_acct_dishes
    export delimited using ///
        "$working_ANALYSIS/results/estimates/wta_reliance_points.csv", replace
restore
di as text "Wrote wta_reliance_points.csv (de-identified)"

*--- completion sentinel (survives capture log close) ---
capture file close _all
tempname done
file open `done' using "$working_ANALYSIS/results/estimates/_wta_reliance_DONE.txt", write replace
file write `done' "MARKER_DONE" _n
file close `done'
di "MARKER_DONE"
