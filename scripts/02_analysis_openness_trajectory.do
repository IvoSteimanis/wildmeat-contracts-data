*-----------------------------------------------
* 02_analysis_openness_trajectory.do
* Openness-to-change index at the 2025 endline and the 2026 follow-up,
* restricted to maquis observed in BOTH waves (balanced panel), by arm.
*
* Motivation: fig_persistence panel c previously showed the endline
* cross-section only. Showing an endline -> 12-month trajectory on the
* unrestricted samples would compare different restaurants at each end
* (endline n = 77 across three groups; follow-up n = 44 across two), so any
* movement could be composition rather than change. This restricts to the
* balanced set, matching the treatment of poster display in
* 02_analysis_poster_persistence.do.
*
* The index is rebuilt identically in both waves with
*   alpha openness1 openness2_r openness3-openness7, asis gen(openness_index), openness2_r = 6 - openness2
* which is the construction used in 01_7_clean_followup2026.do:291 and
* 02_analysis_intervention_survey.do:209.
*
* CAVEATS (the figure and text must not overstate this):
*   - Descriptive and exploratory. The balanced panel is small and is a
*     self-selected subset of those reachable at both waves.
*   - The within-arm change over time is NOT a treatment effect: both arms
*     may drift for reasons unrelated to the intervention. The interpretable
*     quantity is the treatment-control difference at each wave.
*   - Openness was not measured at baseline (2025_baseline_rdy.dta has no
*     openness items), so no pre-intervention anchor exists.
*
* INPUT:  $working_ANALYSIS/processed/2026_followup_rdy.dta
*         $working_ANALYSIS/processed/2025_endline_rdy.dta
*         $working_ANALYSIS/processed/2025_field_study_surveys.dta (assignment)
* OUTPUT: $working_ANALYSIS/results/estimates/openness_trajectory.csv
*-----------------------------------------------

*--- resolve working dir (standalone-safe) ---------------------------------
if "$working_ANALYSIS" == "" {
    local sd = c(pwd)
    global working_ANALYSIS "`sd'"
}
di as text "working_ANALYSIS = $working_ANALYSIS"

*--- arm assignment (baseline overrides self-recall) ------------------------
preserve
    use "$working_ANALYSIS/processed/2025_field_study_surveys.dta", clear
    keep maquis_id participation started_project
    bys maquis_id: keep if _n == 1
    tempfile assign
    save `assign', replace
restore

*--- endline openness -------------------------------------------------------
preserve
    use "$working_ANALYSIS/processed/2025_endline_rdy.dta", clear
    capture drop openness_index
    * openness2 reversed as 6 - x, 'asis' (audit 2026-12-08, B1; see 02_analysis_intervention_survey.do)
    assert inrange(openness2, 1, 5) | missing(openness2)
    gen openness2_r = 6 - openness2
    alpha openness1 openness2_r openness3 openness4 openness5 openness6 openness7, ///
        asis gen(openness_index)
    keep maquis_id openness_index
    rename openness_index open_end
    keep if !missing(open_end)
    bys maquis_id: keep if _n == 1
    tempfile endopen
    save `endopen', replace
restore

*--- follow-up openness, signed participants only ---------------------------
use "$working_ANALYSIS/processed/2026_followup_rdy.dta", clear
merge m:1 maquis_id using `assign', keep(master match) nogenerate
keep if fu_consent==1 & inlist(participation,1,2) & started_project==1
gen byte treat2 = (participation==2)
rename openness_index open_fu
keep maquis_id treat2 open_fu
keep if !missing(open_fu)
bys maquis_id: keep if _n == 1

*--- balanced panel: observed in both waves ---------------------------------
merge 1:1 maquis_id using `endopen', keep(match) nogenerate

quietly count
local n_bal = r(N)
di as result _n "{hline 70}"
di as result "OPENNESS TRAJECTORY, BALANCED PANEL (both waves): N = `n_bal'"
di as result "{hline 70}"
tabstat open_end open_fu, by(treat2) stat(mean sd n) format(%5.3f)

*--- collect wave x arm means with 95% CIs ---------------------------------
tempname pf
postfile `pf' str12 wave str12 arm double(mean se conf_low conf_high n) ///
    using "$working_ANALYSIS/results/estimates/openness_trajectory.dta", replace

foreach t in 0 1 {
    local armlab = cond(`t'==0, "Control", "Treatment")
    foreach w in end fu {
        local wavelab = cond("`w'"=="end", "Endline", "12 months")
        quietly ci means open_`w' if treat2==`t'
        post `pf' ("`wavelab'") ("`armlab'") (r(mean)) (r(se)) (r(lb)) (r(ub)) (r(N))
    }
}
postclose `pf'

*--- treatment-control gap at each wave (the interpretable contrast) --------
* Exported so the manuscript quotes the same estimate and interval the figure
* shows, rather than a hand-computed one.
tempname gf
postfile `gf' str12 wave double(diff se conf_low conf_high pvalue n) ///
    using "$working_ANALYSIS/results/estimates/openness_gap.dta", replace

di _n "Treatment - control difference, by wave (balanced panel):"
foreach w in end fu {
    local wavelab = cond("`w'"=="end", "Endline", "12 months")
    quietly ttest open_`w', by(treat2)
    local d  = r(mu_2) - r(mu_1)
    local se = r(se)
    local df = r(df_t)
    local tc = invttail(`df', 0.025)
    post `gf' ("`wavelab'") (`d') (`se') (`d' - `tc'*`se') (`d' + `tc'*`se') (r(p)) (r(N_1)+r(N_2))
    di "  `wavelab': diff = " %6.3f `d' "  95% CI [" %6.3f `d'-`tc'*`se' ", " %6.3f `d'+`tc'*`se' "]" ///
       "  p = " %5.3f r(p) "  (n = " r(N_1)+r(N_2) ")"
}
postclose `gf'

preserve
    use "$working_ANALYSIS/results/estimates/openness_gap.dta", clear
    export delimited using ///
        "$working_ANALYSIS/results/estimates/openness_gap.csv", replace
restore

*--- paired within-maquis change (descriptive only) -------------------------
gen double d_open = open_fu - open_end
di _n "Within-maquis change (12 months minus endline), descriptive:"
tabstat d_open, by(treat2) stat(mean sd n) format(%6.3f)

preserve
    use "$working_ANALYSIS/results/estimates/openness_trajectory.dta", clear
    export delimited using ///
        "$working_ANALYSIS/results/estimates/openness_trajectory.csv", replace
    list, clean noobs
restore

di _n "Openness trajectory written to results/estimates/openness_trajectory.csv"
di "MARKER_DONE"
