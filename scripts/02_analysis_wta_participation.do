*-------------------------------------------------------------------------------
* 02_analysis_wta_participation.do  (2026-10-20, EXPLORATORY)
* Twelve-month WTA for a new no-wild-meat contract: participants (poster and
* poster+compensation pooled) vs non-participants.
*
* Status: exploratory. The follow-up design (follow_up_research_design.md, RQ4)
* plans heterogeneity across THREE groups; the pooled two-group contrast was
* requested after the three-group result was known (decisions.md 2026-10-20).
* Participation is self-selected, so any difference is descriptive, not an
* effect of participating. Report next to the three-group result.
*
* Sample: as the demand curve (fig_demand_curve.R): follow-up respondents who
* answered the price list (accept_10000 non-missing).
* Group: baseline assignment (participation), recall where missing (as
* 02_robustness_wta_reliance.do); recall-only grouping as sensitivity.
* WTA interval from wta_followup (main: first acceptance; decisions.md 2026-12-09) on the
* 5,000 CFA grid, and the same rows for the stable switch point wta_stable (suffix _stable):
*   (p - 5,000, p]; p = 10,000 left-censored; no stable acceptance up to
*   65,000 right-censored (> 65,000), as the demand curve counts them.
* Outputs: results/estimates/wta_participation.csv (aggregates only).
*-------------------------------------------------------------------------------
version 16
if "$working_ANALYSIS" == "" {
    capture confirm file "`c(pwd)'/run.do"
    if _rc quietly cd ".."
    global working_ANALYSIS "`c(pwd)'"
}
local EUR = 655.957

use "$working_ANALYSIS/processed/2026_followup_rdy.dta", clear
preserve
    use maquis_id participation started_project using "$working_ANALYSIS/processed/2025_field_study_surveys.dta", clear
    bys maquis_id: keep if _n == 1
    tempfile bp
    save `bp'
restore
merge m:1 maquis_id using `bp', keep(master match) nogenerate
preserve
    use maquis_id share_bushmeat1 using "$working_ANALYSIS/processed/2025_baseline_rdy.dta", clear
    bys maquis_id: keep if _n == 1
    rename share_bushmeat1 bl_share
    tempfile bs
    save `bs'
restore
merge m:1 maquis_id using `bs', keep(master match) nogenerate

keep if accept_10000 != .
* Groups from the assignment records, not self-report (IS 2026-10-28): an owner is a former
* participant only if the records show she was assigned an arm AND started her contract.
* Everyone else is a non-participant, including the two interviewed workshop attendees who
* signed the poster contract at the workshop but withdrew before the start (no baseline
* record under their 2026 ids; IS decision). Self-report is kept only as a diagnostic.
gen byte group3 = 0
replace group3 = 1 if participation == 1 & started_project == 1
replace group3 = 2 if participation == 2 & started_project == 1
gen byte particip   = inlist(group3, 1, 2)
gen byte particip_r = inlist(participation_recall, 1, 2) if inlist(participation_recall, 0, 1, 2)

tempname pf
tempfile out
postfile `pf' str40 analysis str40 group double(estimate ci_lo ci_hi p n) using `out', replace

* Both codings of the price list (decisions.md 2026-12-09, audit B4): main = wta_followup
* (first acceptance), rows as before; stable switch = wta_stable, rows suffixed _stable.
foreach rule in main stable {
local W = cond("`rule'" == "main", "wta_followup", "wta_stable")
local SFX = cond("`rule'" == "main", "", "_stable")
capture drop wta_lo wta_hi acc50 _rk
* WTA interval in EUR
gen double wta_lo = (`W' - 5000) / `EUR' if `W' > 10000 & `W' < .
gen double wta_hi = `W' / `EUR' if `W' < .
replace wta_lo = 65000 / `EUR' if `W' == .
gen byte acc50 = (`W' <= 50000) if !missing(group3)

di "WTAP: n MPL respondents"
count
tab group3, missing
tab particip, missing
di "WTAP: grouping agreement (assigned vs recall)"
count if particip != particip_r & !missing(particip, particip_r)

* 1. Acceptance curves (share with stable WTA <= price), by pooled group
forvalues p = 10000(5000)65000 {
    gen byte _a = (`W' <= `p')
    foreach g in 0 1 {
        quietly ci proportions _a if particip == `g', wilson
        post `pf' ("accept_`p'`SFX'") ("`=cond(`g', "Participants", "Non-participants")'") ///
            (r(proportion)) (r(lb)) (r(ub)) (.) (r(N))
    }
    drop _a
}

* 2. Study price (50,000 CFA = EUR 76): difference and Fisher exact test
quietly tab acc50 particip, exact
local pfish = r(p_exact)
quietly sum acc50 if particip == 1
local m1 = r(mean)
local n1 = r(N)
quietly sum acc50 if particip == 0
local m0 = r(mean)
local n0 = r(N)
* Wald 95% CI for the difference in proportions (added 2026-11-20 so the text can report
* estimate, CI and p; p stays the Fisher exact test)
local dci_lo = (`m1' - `m0') - invnormal(0.975) * sqrt(`m1'*(1-`m1')/`n1' + `m0'*(1-`m0')/`n0')
local dci_hi = (`m1' - `m0') + invnormal(0.975) * sqrt(`m1'*(1-`m1')/`n1' + `m0'*(1-`m0')/`n0')
post `pf' ("diff_accept_50000`SFX'") ("Participants - Non-participants") (`m1' - `m0') (`dci_lo') (`dci_hi') (`pfish') (`n1' + `n0')
di "WTAP `rule': accept at 50000: participants " %5.3f `m1' " (n=" `n1' "), non-participants " %5.3f `m0' " (n=" `n0' "), Fisher p=" %5.3f `pfish'

* Study price: former poster + compensation (group3 == 2) vs former poster (group3 == 1)
* (worklist B3, 2026-11-20). Same Fisher exact test, Wald CI for the difference.
quietly tab acc50 group3 if inlist(group3, 1, 2), exact
local pfish_arm = r(p_exact)
quietly sum acc50 if group3 == 2
local a2 = r(mean)
local k2 = r(N)
quietly sum acc50 if group3 == 1
local a1 = r(mean)
local k1 = r(N)
local se_arm = sqrt(`a2'*(1-`a2')/`k2' + `a1'*(1-`a1')/`k1')
post `pf' ("diff_accept_50000_arm`SFX'") ("P+C - Poster") (`a2' - `a1') (`a2' - `a1' - invnormal(0.975)*`se_arm') ///
    (`a2' - `a1' + invnormal(0.975)*`se_arm') (`pfish_arm') (`k2' + `k1')
di "WTAP `rule': accept at 50000: P+C " %5.3f `a2' " (n=" `k2' "), poster " %5.3f `a1' " (n=" `k1' "), Fisher p=" %5.3f `pfish_arm'

* three-group shares at the study price, for reference
forvalues g = 0/2 {
    quietly sum acc50 if group3 == `g'
    post `pf' ("accept_50000_group3`SFX'") ("`g'") (r(mean)) (.) (.) (.) (r(N))
}

* 3. Interval regression of WTA (EUR/week) on participation
quietly intreg wta_lo wta_hi particip, vce(robust)
post `pf' ("intreg_pooled`SFX'") ("Participants") (_b[particip]) (_b[particip] - invnormal(0.975)*_se[particip]) ///
    (_b[particip] + invnormal(0.975)*_se[particip]) (2*normal(-abs(_b[particip]/_se[particip]))) (e(N))
di "WTAP `rule': intreg pooled b=" %6.2f _b[particip] " se=" %6.2f _se[particip] " N=" e(N)
quietly intreg wta_lo wta_hi particip bl_share, vce(robust)
post `pf' ("intreg_pooled_blshare`SFX'") ("Participants") (_b[particip]) (_b[particip] - invnormal(0.975)*_se[particip]) ///
    (_b[particip] + invnormal(0.975)*_se[particip]) (2*normal(-abs(_b[particip]/_se[particip]))) (e(N))
di "WTAP `rule': intreg pooled + baseline share b=" %6.2f _b[particip] " se=" %6.2f _se[particip] " N=" e(N)
quietly intreg wta_lo wta_hi i.group3, vce(robust)
foreach g in 1 2 {
    post `pf' ("intreg_group3`SFX'") ("`g' vs 0") (_b[`g'.group3]) (_b[`g'.group3] - invnormal(0.975)*_se[`g'.group3]) ///
        (_b[`g'.group3] + invnormal(0.975)*_se[`g'.group3]) (2*normal(-abs(_b[`g'.group3]/_se[`g'.group3]))) (e(N))
}
* sensitivity: recall-based grouping (as the published demand curve)
quietly intreg wta_lo wta_hi particip_r, vce(robust)
post `pf' ("intreg_pooled_recall`SFX'") ("Participants") (_b[particip_r]) (_b[particip_r] - invnormal(0.975)*_se[particip_r]) ///
    (_b[particip_r] + invnormal(0.975)*_se[particip_r]) (2*normal(-abs(_b[particip_r]/_se[particip_r]))) (e(N))
* rank test on the interval upper bound (right-censored set to 70,000 CFA; ordinal only)
gen double _rk = cond(`W' < ., `W', 70000)
quietly ranksum _rk, by(particip)
post `pf' ("ranksum_wta`SFX'") ("Participants vs Non-participants") (.) (.) (.) (2*normal(-abs(r(z)))) (r(N_1) + r(N_2))
}
postclose `pf'

use `out', clear
export delimited using "$working_ANALYSIS/results/estimates/wta_participation.csv", replace
di "WTA_PARTICIPATION_DONE"
