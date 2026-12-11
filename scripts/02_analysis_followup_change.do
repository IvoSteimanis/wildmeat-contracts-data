*-----------------------------------------------
* 02_analysis_followup_change.do  (2026-10-22)
* EXPLORATORY (the 12-month follow-up is exploratory throughout).
* Question (Esther, 22 Oct): were wild meat sales at 12 months lower than BEFORE
* the intervention, not only similar across arms?
*
* (1) Self-reported trend since March 2025 (bushmeat_trend, follow-up only):
*     "Compared to before our project started (March 2025), how much bushmeat
*     does your maquis handle now?" 1 much more ... 5 much less, 6 stopped,
*     -88 don't know (excluded).
* (2) Within-restaurant change from the 2025 baseline survey (wave2 == 1) to
*     the 12-month survey in the items asked identically in both:
*       share_bushmeat1  dishes out of 10 that contain wild meat
*       share_bushmeat2  share of daily profit from wild meat (ordinal)
*       importance_bushmeat  dependence on wild meat (0-10)
*     At 12 months these are asked of current sellers only; owners who stopped
*     selling are set to 0 ("all" rows); "sellers" rows keep current sellers.
* Groups: poster+compensation and poster restaurants that signed (as in
* 02_analysis_followup_persistence.do), and baseline wild meat sellers that
* never participated (descriptive benchmark, not randomized).
* Caveat: every owner was selected for selling at baseline, so declines are
* expected from regression to the mean alone; compare across groups.
* OUTPUT: results/estimates/followup_change.csv (aggregate only)
*-----------------------------------------------
version 16
* standalone runs only: inside run.do this closed the master log (audit 2026-12-08, B9)
if "$working_ANALYSIS" == "" capture log close _all
if "$working_ANALYSIS" == "" {
    capture confirm file "`c(pwd)'/run.do"
    if _rc quietly cd ".."
    global working_ANALYSIS "`c(pwd)'"
}

* --- baseline values and assignment ---
use maquis_id wave2 participation started_project share_bushmeat1 share_bushmeat2 importance_bushmeat ///
    using "$working_ANALYSIS/processed/2025_field_study_surveys.dta", clear
keep if wave2 == 1
drop wave2
foreach v in share_bushmeat1 share_bushmeat2 importance_bushmeat {
    rename `v' bl_`v'
}
tempfile bl
save `bl'

use "$working_ANALYSIS/processed/2026_followup_rdy.dta", clear
keep if fu_consent == 1
merge m:1 maquis_id using `bl', keep(master match)
gen byte has_bl = _merge == 3
drop _merge
* Groups from the assignment records, not self-report (IS 2026-10-28): an arm only if assigned AND
* started the contract; everyone else interviewed (incl. workshop attendees who withdrew before the
* start) is a non-participant.
gen byte grp = 0
replace grp = 2 if participation == 2 & started_project == 1
replace grp = 1 if participation == 1 & started_project == 1
gen byte group3 = grp
label define grp 0 "Non-participant" 1 "Poster" 2 "Poster+compensation", replace
label values grp grp
keep if !missing(grp)
tab grp has_bl

* --- 12-month values; 0 for owners who stopped selling ---
foreach v in share_bushmeat1 share_bushmeat2 importance_bushmeat {
    gen double fu_`v'_all = `v'
    * "none" is 0 on the 0-10 items but category 1 ("None (0%)") on the 1-6 profit-share item
    local none = cond("`v'" == "share_bushmeat2", 1, 0)
    replace fu_`v'_all = `none' if bushmeat_current_check == 0 & missing(`v')
    gen double fu_`v'_sel = `v' if bushmeat_current_check == 1
}

tempname pf
tempfile out
postfile `pf' str32 block str40 outcome str24 group double(n mean_base mean_fu change p_change diff_tc p_diff_tc) using `out', replace

* --- (1) self-reported trend ---
gen trend = bushmeat_trend if inrange(bushmeat_trend, 1, 6)
gen byte less_or_stopped = inrange(trend, 4, 6) if !missing(trend)
gen byte stopped_tr = trend == 6 if !missing(trend)
gen byte more = inrange(trend, 1, 2) if !missing(trend)
gen byte same = trend == 3 if !missing(trend)
quietly count if !missing(bushmeat_trend) & missing(trend)
di as text "trend: don't know excluded: " r(N)
foreach v in less_or_stopped stopped_tr same more {
    quietly tab grp `v' if inlist(grp, 1, 2), exact
    local pex = r(p_exact)
    quietly sum `v' if grp == 2
    local m2 = r(mean)
    quietly sum `v' if grp == 1
    local d = `m2' - r(mean)
    forvalues g = 0/2 {
        quietly sum `v' if grp == `g'
        local tc = .
        local ptc = .
        if `g' == 2 {
            local tc = `d'
            local ptc = `pex'
        }
        post `pf' ("trend") ("`v'") ("`: label grp `g''") (r(N)) (.) (r(mean)) (.) (.) (`tc') (`ptc')
    }
}

* --- (2) within-restaurant change, baseline survey -> 12 months ---
foreach v in share_bushmeat1 share_bushmeat2 importance_bushmeat {
    foreach s in all sel {
        gen double ch = fu_`v'_`s' - bl_`v'
        quietly reg ch i.grp if inlist(grp, 1, 2), vce(hc3)
        local tc = _b[2.grp]
        local ptc = 2 * ttail(e(df_r), abs(_b[2.grp] / _se[2.grp]))
        forvalues g = 0/2 {
            quietly count if grp == `g' & !missing(ch)
            local n = r(N)
            if `n' < 2 continue
            quietly sum bl_`v' if grp == `g' & !missing(ch)
            local mb = r(mean)
            quietly sum fu_`v'_`s' if grp == `g' & !missing(ch)
            local mf = r(mean)
            quietly ttest ch == 0 if grp == `g'
            local mc = r(mu_1)
            local pc = r(p)
            local a = .
            local b = .
            if `g' == 2 {
                local a = `tc'
                local b = `ptc'
            }
            post `pf' ("change_`s'") ("`v'") ("`: label grp `g''") (`n') (`mb') (`mf') (`mc') (`pc') (`a') (`b')
        }
        drop ch
    }
}
postclose `pf'
use `out', clear
export delimited using "$working_ANALYSIS/results/estimates/followup_change.csv", replace
list, clean noobs abbreviate(14)
di "FUCHANGE_DONE"
