*-----------------------------------------------
* _audit_waterfall.do
* Authoritative sample-size waterfall for the manuscript reconciliation.
* Standalone: sets up globals itself (same logic as _run_ri.do).
*
* Counts every stage of the sample flow from the baseline census to the
* estimation samples and the 2026 follow-up funnel. AGGREGATE OUTPUT ONLY:
* no respondent-level values are listed or printed.
*
* INPUT:  processed/2025_field_study_surveys_anon.dta
*         processed/fieldexperiment_daily.dta + processed/pre_averages.dta
*         processed/2026_followup_rdy.dta (+ processed/2025_field_study_surveys.dta, IDs/assignment only)
* OUTPUT: results/estimates/sample_waterfall_counts.csv
*-----------------------------------------------
*--- standalone setup, skipped when called from run.do ----------------------
* Registered in run.do 2026-07-29. The setup below is destructive inside a
* pipeline run: `log close _all` would close run.do's log and the `log using`
* would silently redirect every subsequent script into waterfall_batch.log
* (this script has no matching `log close`). The adopath reset would likewise
* be re-applied needlessly. Run it only when the global is not already set,
* which is exactly the standalone case.
if "$working_ANALYSIS" == "" {

    capture log close _all

    * Auto-detect paths (same logic as run.do)
    local _running_script `"`c(filename)'"'
    if `"`_running_script'"' != "" {
        local _last_sep = max(strrpos(`"`_running_script'"', "/"), strrpos(`"`_running_script'"', "\"))
        if `_last_sep' > 0 {
            local _scripts_dir = substr(`"`_running_script'"', 1, `_last_sep' - 1)
        }
        else {
            local _scripts_dir "`c(pwd)'"
        }
    }
    else {
        local _scripts_dir "`c(pwd)'"
    }
    global working_ANALYSIS = subinstr("`_scripts_dir'", "/scripts", "", 1)
    global working_ANALYSIS = subinstr("$working_ANALYSIS", "\scripts", "", 1)

    tokenize `"$S_ADO"', parse(";")
    while `"`1'"' != "" {
        if `"`1'"'!="BASE" cap adopath - `"`1'"'
        macro shift
    }
    adopath ++ "$working_ANALYSIS/scripts/libraries/stata"
    sysdir set PERSONAL "$working_ANALYSIS/scripts/libraries/stata"

    cap mkdir "$working_ANALYSIS/scripts/logs"
    log using "$working_ANALYSIS/scripts/logs/waterfall_batch.log", text replace
}
di "working_ANALYSIS = $working_ANALYSIS"

version 16
set more off

tempname wf
postfile `wf' str80 metric str20 group double value ///
    using "$working_ANALYSIS/results/estimates/sample_waterfall_counts.dta", replace

*===============================================
* A. BASELINE + ENDLINE SURVEY (2025)
*===============================================
use "$working_ANALYSIS/processed/2025_field_study_surveys_anon.dta", clear

count if wave2==1
post `wf' ("baseline survey rows (incl. refusals)") ("all") (r(N))
count if wave2==1 & consent==0
post `wf' ("baseline refusals") ("all") (r(N))
count if wave2==1 & consent==1
post `wf' ("baseline consented") ("all") (r(N))
count if wave2==1 & consent==1 & bushmeat_maquis==1
post `wf' ("baseline consented wild-meat vendors") ("all") (r(N))
count if wave2==1 & consent==1 & bushmeat_maquis==0
post `wf' ("baseline consented non-vendors") ("all") (r(N))
* 2026-11-25: 11 workshop attendees recruited by other owners / outreach focus groups withdrew
* before their baseline interview; their rows carry consent==1 but no interview (start missing).
* 2026-12-10: the public data release replaces the start timestamp by the 0/1 flag interviewed
* (= start not missing), so the same counts come from either file.
capture confirm variable interviewed
if _rc gen byte interviewed = !missing(start)
count if wave2==1 & consent==1 & interviewed==1
post `wf' ("baseline interviewed") ("all") (r(N))
count if wave2==1 & consent==1 & interviewed==1 & bushmeat_maquis==1
post `wf' ("baseline interviewed wild-meat vendors") ("all") (r(N))
count if wave2==1 & consent==1 & interviewed==0
post `wf' ("recruited sellers never interviewed") ("all") (r(N))
assert r(N) == 11

* participation assignment among wild-meat vendors at baseline
forvalues g = 0/2 {
    count if wave2==1 & consent==1 & bushmeat_maquis==1 & participation==`g'
    post `wf' ("baseline vendors by assignment") ("part=`g'") (r(N))
}
* participation among all baseline rows regardless of bushmeat flag
forvalues g = 0/2 {
    count if wave2==1 & consent==1 & participation==`g'
    post `wf' ("baseline all by assignment") ("part=`g'") (r(N))
}

* contract take-up: started_project by assignment (offered = participation 1/2)
forvalues g = 1/2 {
    count if wave2==1 & participation==`g'
    post `wf' ("offered contract (baseline rows)") ("part=`g'") (r(N))
    count if wave2==1 & participation==`g' & started_project==1
    post `wf' ("accepted+started contract") ("part=`g'") (r(N))
    count if wave2==1 & participation==`g' & started_project==0
    post `wf' ("did not start contract") ("part=`g'") (r(N))
    count if wave2==1 & participation==`g' & missing(started_project)
    post `wf' ("started_project missing") ("part=`g'") (r(N))
}

* endline
count if wave2==2
post `wf' ("endline survey rows (incl. refusals)") ("all") (r(N))
count if wave2==2 & consent==0
post `wf' ("endline refusals") ("all") (r(N))
count if wave2==2 & consent==1
post `wf' ("endline consented") ("all") (r(N))
forvalues g = 0/2 {
    count if wave2==2 & consent==1 & participation==`g'
    post `wf' ("endline consented by assignment") ("part=`g'") (r(N))
}
* endline still-selling by assignment (self-report, matches fig-endline-survey A)
capture confirm variable bushmeat_current_check
if !_rc {
    forvalues g = 0/2 {
        count if wave2==2 & consent==1 & participation==`g' & !missing(bushmeat_current_check)
        post `wf' ("endline current-check nonmissing") ("part=`g'") (r(N))
        quietly sum bushmeat_current_check if wave2==2 & consent==1 & participation==`g'
        post `wf' ("endline share selling (mean x100)") ("part=`g'") (r(mean)*100)
    }
}

*===============================================
* B. ACCOUNTING PANEL (design vs estimation sample)
*===============================================
use "$working_ANALYSIS/processed/fieldexperiment_daily.dta", clear
merge m:1 maquis_id using "$working_ANALYSIS/processed/pre_averages.dta", nogenerate

* design: any accounting data
preserve
bys maquis_id: keep if _n==1
count
post `wf' ("accounting design maquis") ("all") (r(N))
count if treat==0
post `wf' ("accounting design maquis") ("control") (r(N))
count if treat==1
post `wf' ("accounting design maquis") ("treatment") (r(N))
* estimation sample (2026-12-07): all restaurants that started (est_sample, 54);
* has_baseline counts the 53 with pre-contract days (baseline-mean robustness model)
count if has_baseline == 1
post `wf' ("maquis with pre-contract days") ("all") (r(N))
count if est_sample == 1
post `wf' ("estimation sample maquis") ("all") (r(N))
count if est_sample == 1 & treat==0
post `wf' ("estimation sample maquis") ("control") (r(N))
count if est_sample == 1 & treat==1
post `wf' ("estimation sample maquis") ("treatment") (r(N))
restore

count if est_sample == 1
post `wf' ("estimation sample daily obs") ("all") (r(N))
count
post `wf' ("all daily obs") ("all") (r(N))

* phase-specific obs in estimation sample
forvalues p = 1/3 {
    count if est_sample == 1 & phase_num==`p'
    post `wf' ("daily obs phase `p'") ("all") (r(N))
    count if est_sample == 1 & phase_num==`p' & treat==1
    post `wf' ("daily obs phase `p'") ("treatment") (r(N))
}

* any-sale shares by phase and arm (resolves 65 vs 67, 2.5, 32)
forvalues p = 1/3 {
    forvalues t = 0/1 {
        quietly sum sold_bushmeat_today if est_sample == 1 & phase_num==`p' & treat==`t'
        post `wf' ("share any-sale phase `p' (x100)") ("treat=`t'") (r(mean)*100)
    }
    quietly sum sold_bushmeat_today if est_sample == 1 & phase_num==`p'
    post `wf' ("share any-sale phase `p' (x100)") ("pooled") (r(mean)*100)
}

* daily wild-meat dishes, treatment arm, by phase (14.1 / 0.3 / 5.4 checks)
forvalues p = 1/3 {
    quietly sum total_bushmeat_sold_w if est_sample == 1 & phase_num==`p' & treat==1
    post `wf' ("treat mean dishes phase `p'") ("treatment") (r(mean))
    quietly sum total_bushmeat_revenue_w if est_sample == 1 & phase_num==`p' & treat==1
    post `wf' ("treat mean WM revenue CFA phase `p'") ("treatment") (r(mean))
}

* profit levels by arm and phase in CFA (18,700 vs 18,600 check; +2,800 check)
forvalues p = 1/3 {
    forvalues t = 0/1 {
        quietly sum daily_profit_w if est_sample == 1 & phase_num==`p' & treat==`t'
        post `wf' ("mean daily profit CFA phase `p'") ("treat=`t'") (r(mean))
    }
}

* baseline-profit label check: full 8 weeks vs baseline phase only (19,915 question)
quietly sum daily_profit_w, d
post `wf' ("daily profit CFA full period mean") ("all") (r(mean))
post `wf' ("daily profit CFA full period median") ("all") (r(p50))
post `wf' ("daily profit CFA full period sd") ("all") (r(sd))
quietly sum daily_profit_w if phase_num==1, d
post `wf' ("daily profit CFA baseline phase mean") ("all") (r(mean))
post `wf' ("daily profit CFA baseline phase median") ("all") (r(p50))
post `wf' ("daily profit CFA baseline phase sd") ("all") (r(sd))

* operating days per week (5.6/5.7 and median 6 check), maquis level, baseline phase
preserve
keep if phase_num==1
* project weeks (7-day weeks from 12 May 2025), 2026-10-16. Stata's week()
* counts calendar weeks from 1 January and split the 14-day baseline into three
* partial bins (2, 7 and 5 days), which understated days per week (3.64).
gen weekno = floor((sales_date - td(12may2025))/7)
collapse (count) days_obs=sales_date, by(maquis_id weekno)
collapse (mean) days_per_week=days_obs, by(maquis_id)
quietly sum days_per_week, d
post `wf' ("days per week maquis mean") ("all") (r(mean))
post `wf' ("days per week maquis median") ("all") (r(p50))
restore

* weekly collapse model sample (Table S6 N)
preserve
collapse (mean) sold_bushmeat_today100=sold_bushmeat_today pre_sold_bushmeat_today_w est_sample, by(week_number treat maquis_id)
count if est_sample == 1
post `wf' ("weekly collapse obs (estimation)") ("all") (r(N))
bys maquis_id: gen _first = _n==1
count if _first & est_sample == 1
post `wf' ("weekly collapse clusters (estimation)") ("all") (r(N))
restore

* phase collapse model sample (Table S7 N)
preserve
collapse (mean) sold_bushmeat_today100=sold_bushmeat_today pre_sold_bushmeat_today_w est_sample, by(phase_num treat maquis_id)
count if est_sample == 1
post `wf' ("phase collapse obs (estimation)") ("all") (r(N))
bys maquis_id: gen _first = _n==1
count if _first & est_sample == 1
post `wf' ("phase collapse clusters (estimation)") ("all") (r(N))
restore

*===============================================
* C. FOLLOW-UP 2026 FUNNEL
*===============================================
use "$working_ANALYSIS/processed/2026_followup_rdy.dta", clear

* attach true assignment (IDs + assignment only; baseline overrides recall)
capture confirm file "$working_ANALYSIS/processed/2025_field_study_surveys.dta"
if !_rc {
    preserve
    use maquis_id participation started_project using "$working_ANALYSIS/processed/2025_field_study_surveys.dta", clear
    bys maquis_id: keep if _n == 1
    tempfile baseline_part
    save `baseline_part'
    restore
    merge m:1 maquis_id using `baseline_part', keep(master match) nogenerate
    * groups from the assignment records (IS 2026-10-28): an arm only if assigned AND started
    gen group3 = 0
    replace group3 = 1 if participation == 1 & started_project == 1
    replace group3 = 2 if participation == 2 & started_project == 1
}
else {
    gen group3 = participation_recall
}

count
post `wf' ("followup cleaned rows") ("all") (r(N))
count if fu_found==1
post `wf' ("followup located") ("all") (r(N))
count if fu_consent==1
post `wf' ("followup consented") ("all") (r(N))
forvalues g = 0/2 {
    count if fu_consent==1 & group3==`g'
    post `wf' ("followup consented by group") ("part=`g'") (r(N))
    count if fu_consent==1 & group3==`g' & bushmeat_current_check==1
    post `wf' ("followup still selling by group") ("part=`g'") (r(N))
}
count if fu_consent==1 & bushmeat_current_check==1
post `wf' ("followup still selling") ("all") (r(N))
count if fu_consent==1 & bushmeat_current_check==0
post `wf' ("followup stopped selling") ("all") (r(N))
count if accept_10000 != .
post `wf' ("followup MPL respondents") ("all") (r(N))
count if fu_mpl_completed==1
post `wf' ("followup MPL completed flag") ("all") (r(N))

postclose `wf'

preserve
use "$working_ANALYSIS/results/estimates/sample_waterfall_counts.dta", clear
export delimited using "$working_ANALYSIS/results/estimates/sample_waterfall_counts.csv", replace
restore

di _n "Waterfall counts written to results/estimates/sample_waterfall_counts.csv"
di "MARKER_DONE"
