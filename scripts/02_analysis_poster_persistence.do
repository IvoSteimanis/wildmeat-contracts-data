*-----------------------------------------------
* 02_analysis_poster_persistence.do
* Poster display and 12-month selling status
* (WCERE conference comment 6; manuscript TODO(verify) on "95% poster display")
*
* EXPLORATORY / DESCRIPTIVE. Not pre-registered.
*
* (1) Poster display rates from enumerator observation, at BOTH waves:
*     the 2025 endline (~2 weeks post-intervention) and the 2026 follow-up
*     (12 months). Same instrument block in both: intervention_audit, a
*     select_multiple observation checklist completed by the enumerator.
*
*     This SOURCES the manuscript's "95% of maquis owners continued to
*     prominently display the program poster" (manuscript.qmd L55, L126),
*     which is flagged TODO(verify). Endline: 97.6% prominently displayed
*     overall (n=42), 100% of control (19) and 95.7% of treatment (23). The
*     manuscript's 95% is the treatment-arm figure.
*
*     The decay between waves is the substantive result: near-universal
*     display right after the intervention, much lower a year later. The
*     cross-wave comparison is restricted to maquis observed in BOTH waves
*     so it is a balanced panel, not two different samples.
* (2) Association between still displaying the poster and still selling.
* (3) Enumerator-observed bushmeat evidence vs self-reported selling, an
*     objective cross-check on the 12-month self-report.
*
* THREAT TO VALIDITY (must be stated wherever (2) is reported): this is a
* cross-sectional association measured at a single point in time on ~44
* self-selected restaurants. It cannot separate "the poster sustains
* compliance" from "owners who stopped selling find it costless to keep the
* poster up" from "owners still selling take the poster down to avoid
* dissonance". Report as association only; no causal language.
*
* Note: intervention_audit is an ENUMERATOR OBSERVATION checklist, not a
* self-report. Codes (2026 XLSForm):
*   1 Poster prominently displayed   2 Poster visible but hidden/damaged
*   3 No poster visible              4 Bushmeat on written menu/board
*   5 Bushmeat in prep area/kitchen  6 Bushmeat in storage/freezer
*   7 Customers ordering bushmeat    8 No bushmeat evidence observed
*
* INPUT:  $working_ANALYSIS/processed/2026_followup_rdy.dta
*         $working_ANALYSIS/processed/2025_field_study_surveys.dta (assignment)
* OUTPUT: $working_ANALYSIS/results/estimates/poster_persistence.csv
*         $working_ANALYSIS/results/tables/poster_persistence.tex
*-----------------------------------------------

use "$working_ANALYSIS/processed/2026_followup_rdy.dta", clear

*--- attach true assignment (baseline overrides self-recall), as in
*    02_analysis_followup_persistence.do ---
capture confirm file "$working_ANALYSIS/processed/2025_field_study_surveys.dta"
if _rc {
    di as error "Baseline assignment file not found - aborting"
    exit 601
}

preserve
    use "$working_ANALYSIS/processed/2025_field_study_surveys.dta", clear
    keep maquis_id participation started_project
    bys maquis_id: keep if _n == 1
    tempfile assign
    save `assign', replace
restore

merge m:1 maquis_id using `assign', keep(master match) nogenerate

*--- analysis sample: signed contracts with follow-up consent ---
* Non-participants never received a poster, so the poster questions do not
* apply to them; they are excluded here (unlike the persistence script's
* descriptive non-participant column).
keep if fu_consent==1 & inlist(participation,1,2) & started_project==1
gen byte treat2 = (participation==2)

quietly count
di as result _n "Poster analysis sample (signed contracts, consented): " r(N)

*--- outcomes ---
gen byte still_selling   = bushmeat_current_check
gen byte poster_prom     = (intervention_audit1==1) if intervention_audit1!=.
gen byte poster_any      = (intervention_audit1==1 | intervention_audit2==1) ///
                              if intervention_audit1!=.
gen byte poster_none     = (intervention_audit3==1) if intervention_audit3!=.

* Enumerator-observed bushmeat evidence (any of menu / prep / storage / ordering)
egen byte bm_observed = rowmax(intervention_audit4 intervention_audit5 ///
                               intervention_audit6 intervention_audit7)
replace bm_observed = . if intervention_audit4==.
gen byte bm_none_observed = (intervention_audit8==1) if intervention_audit8!=.

lab var still_selling "Still selling wild meat (self-report)"
lab var poster_prom   "Poster prominently displayed (observed)"
lab var poster_any    "Any poster still present (observed)"
lab var bm_observed   "Wild meat evidence observed by enumerator"

*===============================================
* SECTION 1: Poster display rates  (sources the "95%" claim)
*===============================================
di _n "{hline 70}"
di as result "POSTER DISPLAY AT 12 MONTHS (2026 follow-up)"
di "{hline 70}"

foreach v in poster_prom poster_any poster_none {
    quietly sum `v'
    di "  `v': mean = " %5.3f r(mean) "  (N = " r(N) ")"
}
di _n "By arm (0 = control, 1 = treatment):"
tabstat poster_prom poster_any, by(treat2) stat(mean n) format(%5.3f)

*--- 2025 endline display rates, same instrument block ---
preserve
    use "$working_ANALYSIS/processed/2025_endline_rdy.dta", clear
    keep maquis_id intervention_audit1 intervention_audit2 intervention_audit3
    rename intervention_audit1 e_aud1
    rename intervention_audit2 e_aud2
    rename intervention_audit3 e_aud3
    keep if !missing(e_aud1)
    tempfile endaudit
    save `endaudit', replace
restore

preserve
    use `endaudit', clear
    * NB: merge against the deduplicated assignment tempfile built above.
    * 2025_field_study_surveys.dta holds 546 rows across waves, so maquis_id
    * is not unique there and a 1:1 merge fails.
    merge m:1 maquis_id using `assign', keepusing(participation) ///
        keep(master match) nogenerate
    gen byte e_prom = (e_aud1==1)
    gen byte e_any  = (e_aud1==1 | e_aud2==1)
    di _n "{hline 70}"
    di as result "POSTER DISPLAY AT ENDLINE (2025, ~2 weeks post-intervention)"
    di "{hline 70}"
    quietly sum e_prom
    di "  Prominently displayed: " %5.3f r(mean) "  (N = " r(N) ")"
    quietly sum e_any
    di "  Any poster present   : " %5.3f r(mean) "  (N = " r(N) ")"
    di _n "By arm (1 = control, 2 = treatment):"
    tabstat e_prom e_any, by(participation) stat(mean n) format(%5.3f)
restore

*--- balanced-panel decay: maquis observed in BOTH waves ---
preserve
    merge 1:1 maquis_id using `endaudit', keep(match) nogenerate
    gen byte e_prom = (e_aud1==1)
    gen byte e_any  = (e_aud1==1 | e_aud2==1)
    quietly count
    di _n "{hline 70}"
    di as result "POSTER DECAY, BALANCED PANEL (observed at both waves, N = " r(N) ")"
    di "{hline 70}"
    quietly sum e_prom
    local ep = r(mean)
    quietly sum poster_prom
    local fp = r(mean)
    quietly sum e_any
    local ea = r(mean)
    quietly sum poster_any
    local fa = r(mean)
    di "  Prominently displayed: " %5.3f `ep' " (endline) -> " %5.3f `fp' " (12 months)"
    di "  Any poster present   : " %5.3f `ea' " (endline) -> " %5.3f `fa' " (12 months)"
    * McNemar test on the paired change in prominent display
    di _n "  Paired change (McNemar):"
    mcc e_prom poster_prom
    local mcp_Prominent = r(p_exact)
    * and on any poster present; each row of poster_decay gets its own measure's p (audit 2026-12-08: the
    * 'Any' rows used to carry the p of 'Prominent')
    mcc e_any poster_any
    local mcp_Any = r(p_exact)

    * Tidy export for fig_persistence.R panel c. Wilson intervals, which behave
    * sensibly near the boundary (endline display is close to 1).
    quietly count
    local npanel = r(N)
    tempname pd
    postfile `pd' str12 wave str24 measure double(share conf_low conf_high n mcnemar_p) ///
        using "$working_ANALYSIS/results/estimates/poster_decay.dta", replace
    foreach spec in "Endline e_prom Prominent" "Endline e_any Any" ///
                    "12 months poster_prom Prominent" "12 months poster_any Any" {
        gettoken w rest : spec
        if "`w'" == "12" {
            gettoken w2 rest : rest
            local w "12 months"
        }
        gettoken v rest : rest
        gettoken m rest : rest
        quietly ci proportions `v', wilson
        post `pd' ("`w'") ("`m'") (r(proportion)) (r(lb)) (r(ub)) (`npanel') (`mcp_`m'')
    }
    postclose `pd'
restore

preserve
use "$working_ANALYSIS/results/estimates/poster_decay.dta", clear
export delimited using "$working_ANALYSIS/results/estimates/poster_decay.csv", replace
list, noobs
restore

*===============================================
* SECTION 2: Poster display x still selling
*===============================================
di _n "{hline 70}"
di as result "POSTER DISPLAY x STILL SELLING (association only)"
di "{hline 70}"

tab poster_any still_selling, row exact
tab poster_prom still_selling, row exact

* Linear probability model, robust SE. Small N: report as descriptive.
reg still_selling poster_any treat2, vce(hc3)
local b_any  = _b[poster_any]
local se_any = _se[poster_any]
local p_any  = 2*ttail(e(df_r), abs(`b_any'/`se_any'))

reg still_selling poster_prom treat2, vce(hc3)
local b_pr  = _b[poster_prom]
local se_pr = _se[poster_prom]
local p_pr  = 2*ttail(e(df_r), abs(`b_pr'/`se_pr'))

*===============================================
* SECTION 3: Observed evidence vs self-report
*===============================================
di _n "{hline 70}"
di as result "ENUMERATOR-OBSERVED WILD MEAT vs SELF-REPORTED SELLING"
di "{hline 70}"
tab still_selling bm_observed, row exact
di _n "Discordance = self-reports NOT selling but wild meat observed:"
count if still_selling==0 & bm_observed==1
local n_disc = r(N)
count if still_selling==0 & !missing(bm_observed)
local n_notsell = r(N)
di "  `n_disc' of `n_notsell' non-sellers show observed wild-meat evidence"

*===============================================
* Export
*===============================================
tempname pf
postfile `pf' str32 metric double(value n) ///
    using "$working_ANALYSIS/results/estimates/poster_persistence.dta", replace

foreach v in poster_prom poster_any poster_none still_selling bm_observed {
    quietly sum `v'
    post `pf' ("`v'_mean") (r(mean)) (r(N))
}
foreach t in 0 1 {
    quietly sum poster_any if treat2==`t'
    post `pf' ("poster_any_arm`t'") (r(mean)) (r(N))
    quietly sum poster_prom if treat2==`t'
    post `pf' ("poster_prom_arm`t'") (r(mean)) (r(N))
}
post `pf' ("lpm_poster_any_b")  (`b_any') (.)
post `pf' ("lpm_poster_any_se") (`se_any') (.)
post `pf' ("lpm_poster_any_p")  (`p_any') (.)
post `pf' ("lpm_poster_prom_b")  (`b_pr') (.)
post `pf' ("lpm_poster_prom_se") (`se_pr') (.)
post `pf' ("lpm_poster_prom_p")  (`p_pr') (.)
post `pf' ("discordant_nonsellers") (`n_disc') (`n_notsell')
postclose `pf'

preserve
use "$working_ANALYSIS/results/estimates/poster_persistence.dta", clear
export delimited using "$working_ANALYSIS/results/estimates/poster_persistence.csv", replace
list, noobs
restore

di _n "Poster persistence -> results/estimates/poster_persistence.csv"
di "MARKER_DONE"
