*-----------------------------------------------
* 02_robustness_selection.do
* Probit models for selection into (1) workshop attendance
* and (2) contract acceptance (BV comments #1037, #1294)
*
* INPUT:  $working_ANALYSIS/processed/2025_field_study_surveys_anon.dta
* OUTPUT: $working_ANALYSIS/results/tables/probit_selection.rtf
*         $working_ANALYSIS/results/tables/selection_models.tex   (SI Table S11)
*
* NOTE 2026-07-31: covariate set realigned to the one behind fig_selection.R
* (Figure 1 panel b) and a .tex export added, so the SI table and the main
* figure describe the same variables and the table can be included in si.qmd.
*
* The old set was  female opening_days workers avg_daily_customers
* importance_bushmeat empirical_expectations zoonosis_risk bio_risk_bushmeat.
* `empirical_expectations` has only 266 of 546 observations non-missing against
* 374-493 for the others, so listwise deletion truncated the estimation sample.
* The R pipeline replaced it with `opinion_zoonoses` (493 non-missing) on
* 2026-07-09; this script had not been updated, which is the standing todo
* "update Stata to match R selection variable set".
*
* The figure reports univariate standardized mean differences; this script is
* the multivariate complement BV asked for in C1493, not a substitute.
*-----------------------------------------------

*--- resolve working dir (standalone-safe) ---------------------------------
if "$working_ANALYSIS" == "" {
    local sd = c(pwd)
    global working_ANALYSIS "`sd'"
}
di as text "working_ANALYSIS = $working_ANALYSIS"

use "$working_ANALYSIS/processed/2025_field_study_surveys_anon.dta", clear
keep if wave2 == 1

* --- Define covariates ---------------------------------------------------
* The figure (r/fig_selection.R) contrasts six variables univariately. Two of
* them, avg_daily_customers and the avg_daily_busmeat_sales built from it,
* cannot enter a joint model here: coverage is 119/172 in the attendance frame
* and only 18/68 in the acceptance frame, so listwise deletion would estimate
* the acceptance model on a quarter of the attendees (complete cases 115 and 17
* with them, 157 and 56 without). Both are therefore excluded and the exclusion
* is stated in the table notes. Decision by IS, 2026-07-31.
* Moved to scripts/_sel_covariates.do on 2026-08-13 so that this script and
* 02_analysis_intervention_survey.do cannot drift apart again. The list and the
* labels are unchanged; see that file for why these four and not others.
* 2026-12-11: the coverage counts above are from July. In the frozen data avg_daily_customers
* is observed for 161 of the 172 sellers (all interviewed sellers). The attendance model keeps
* the four covariates as decided; whether to add daily customers is an open question (IS).
do "$working_ANALYSIS/scripts/_sel_covariates.do"

* Coverage report for the estimation frames, so the sample sizes below are
* auditable rather than incidental.
di _n "{hline 70}"
di as result "COVERAGE IN THE ESTIMATION FRAMES"
di "{hline 70}"
quietly count if bushmeat_maquis == 1
di "Attendance frame (wild meat sellers at baseline) = " r(N)
quietly count if bushmeat_maquis == 1 & !missing(importance_bushmeat, opening_days, opinion_zoonoses, workers)
di "  complete cases on the four covariates        = " r(N)
quietly count if participation > 0 & !missing(participation)
di "Acceptance frame (workshop attendees)          = " r(N)
quietly count if participation > 0 & !missing(participation) & !missing(importance_bushmeat, opening_days, opinion_zoonoses, workers)
di "  complete cases on the four covariates        = " r(N)
* Coverage of the two excluded survey variables (report only, 2026-10-16: the
* construction in 01_2 was moved after the append; the covariate set is unchanged)
foreach v in avg_daily_busmeat_sales avg_daily_customers {
    capture confirm variable `v'
    if _rc {
        di "COVERAGE `v': variable not in this file"
        continue
    }
    quietly count if bushmeat_maquis == 1 & !missing(`v')
    di "COVERAGE `v': attendance frame non-missing = " r(N)
    quietly count if participation > 0 & !missing(participation) & !missing(`v')
    di "COVERAGE `v': acceptance frame non-missing = " r(N)
    quietly count if bushmeat_maquis == 1 & !missing(importance_bushmeat, opening_days, opinion_zoonoses, workers, `v')
    di "COVERAGE `v': attendance complete cases with it = " r(N)
    quietly count if participation > 0 & !missing(participation) & !missing(importance_bushmeat, opening_days, opinion_zoonoses, workers, `v')
    di "COVERAGE `v': acceptance complete cases with it = " r(N)
}

* --- (1) Workshop attendance among wild meat sellers ---
* participation: 0=non-participant, 1=control, 2=treatment
* attended workshop = 1 if participation > 0
*
* r/fig_selection.R was aligned onto this same definition on 2026-08-03. It had
* used participate_ft == 1. The two were verified equivalent before the change:
* among the 172 wild meat sellers both select the same 68 attendees, with zero
* disagreements in either 2025_baseline_rdy.dta or this file. No estimate moved.
gen attended = (participation > 0) if bushmeat_maquis == 1
lab var attended "Attended workshop (=1)"

di _n "{hline 70}"
di as result "PROBIT: WORKSHOP ATTENDANCE (N = wild meat sellers at baseline)"
di "{hline 70}"

probit attended $sel_covariates if bushmeat_maquis == 1, robust
eststo workshop_probit
margins, dydx(*) post
eststo workshop_ame

di _n "Average marginal effects:"
estimates restore workshop_ame
esttab workshop_ame, se(%9.3f) star(* 0.1 ** 0.05 *** 0.01) label

* --- (2) Contract acceptance among workshop attendees ---
* LPM instead of probit: several covariates perfectly predict acceptance
* in the small sample (N~56), causing probit separation failure (r(2000)).
di _n "{hline 70}"
di as result "LPM: CONTRACT ACCEPTANCE (N = workshop attendees)"
di "{hline 70}"

eststo contract_lpm: reg started_project $sel_covariates if participation > 0, robust

di _n "LPM coefficients:"
esttab contract_lpm, se(%9.3f) star(* 0.1 ** 0.05 *** 0.01) label

* --- (3) PAP H1: take-up by contract offered (added 2026-10-21, IS) ---
* Probit of contract take-up on the arm offered, among owners offered a contract;
* average marginal effect as the discrete change poster+compensation vs poster.
* With one binary regressor the probit is saturated, so the AME equals the
* difference in take-up shares (33/36 vs 23/32); only the robust SE is model-based.
probit started_project i.participation if inlist(participation, 1, 2), robust
margins, dydx(participation) post
eststo takeup_h1
label var started_project "Contract take-up"

* --- (4) PAP "determinants of contract take-up" (added 2026-10-22, IS) ---
* PAP: take-up on baseline wild meat dependence (dish share, importance), number of
* customers, business age, concern about biodiversity and zoonoses, beliefs about
* retaining customers without wild meat, and baseline openness (median split).
* Estimated among all wild meat sellers at baseline (take-up = attended the workshop
* AND signed), because the acceptance decision among attendees cannot be modelled:
* 11 of the 12 decliners left after the workshop and have no baseline interview.
* Two PAP covariates cannot enter (decisions.md 2026-10-22):
*   consequences_customers was asked only in the February 2025 round; owners
*     interviewed in May 2025 (most of them attendees, around the workshops) got
*     the short form without it, so its missingness depends on the outcome;
*   openness was not asked in the 2025 baseline (first at endline); the 2023 survey's five
*     openness items cover only 35 of the 172 sellers and 6 of the 68 attendees
*     (_dev/check_2023_openness_v2.do).
* started_project is missing (not 0) for owners who never attended, so take-up over the
* whole frame needs its own indicator; without it the model keeps attendees only.
capture drop takeup_all
gen byte takeup_all = (started_project == 1) if bushmeat_maquis == 1
lab var takeup_all "Attended and signed a contract"
capture drop bio_concern
gen bio_concern = opinion_biodiversity
lab var bio_concern "Wild meat threatens wildlife (1-5)"
lab var share_bushmeat1 "Wild meat dishes out of 10"
lab var avg_daily_customers "Daily customers"
* The probit separated in an earlier version of the data (Stata 16 r(2000): owners with 10 of
* 10 wild meat dishes and two business-age categories never took up); in that case the PAP
* model falls back to a linear probability model with robust SEs. In the frozen data (run of
* 2026-12-11) the probit converges and the table reports probit average marginal effects.
capture noisily probit takeup_all share_bushmeat1 importance_bushmeat avg_daily_customers i.business_age ///
    bio_concern opinion_zoonoses if bushmeat_maquis == 1, robust
local pap_est = cond(_rc, "LPM", "probit AME")
if "`pap_est'" == "LPM" {
    reg takeup_all share_bushmeat1 importance_bushmeat avg_daily_customers i.business_age ///
        bio_concern opinion_zoonoses if bushmeat_maquis == 1, robust
    eststo takeup_pap
}
else {
    margins, dydx(*) post
    eststo takeup_pap
}
di "PAPTAKEUP estimator = `pap_est' ; N = " e(N)
quietly count if e(sample) & takeup_all == 1
di "PAPTAKEUP takers in sample: " r(N)

* --- (4b) MAIN since 2026-12-11 (IS): keep the 18 interviewed sellers with one missing covariate ---
* Complete case above (4) drops 11 never-interviewed sellers (unavoidable) and 18 interviewed sellers who
* miss exactly one covariate: business age (14) or importance of wild meat (4). Their missingness is
* not related to attendance or take-up (decisions.md 2026-12-11). This model, on all 161 interviewed
* sellers, is the main take-up determinants model; complete case (4) is reported next to it in the SI.
* Business age gets a "not reported" category (9) and importance is mean-imputed among interviewed
* sellers with a missing indicator. Same estimator and SEs. Variables are recoded in place inside
* preserve so the column lines up with the complete-case one in the table.
preserve
    keep if bushmeat_maquis == 1 & !missing(share_bushmeat1)        // interviewed sellers (161)
    assert _N == 161
    quietly replace business_age = 9 if missing(business_age)
    gen byte imp_missing = missing(importance_bushmeat)
    lab var imp_missing "Importance of wild meat not reported"
    quietly summarize importance_bushmeat
    quietly replace importance_bushmeat = r(mean) if imp_missing
    if "`pap_est'" == "LPM" {
        reg takeup_all share_bushmeat1 importance_bushmeat imp_missing avg_daily_customers i.business_age ///
            bio_concern opinion_zoonoses, robust
    }
    else {
        probit takeup_all share_bushmeat1 importance_bushmeat imp_missing avg_daily_customers i.business_age ///
            bio_concern opinion_zoonoses, robust
        margins, dydx(*) post
    }
    eststo takeup_pap_all
    di "PAPTAKEUP_ALL N = " e(N)
    assert e(N) == 161
restore

* --- Export combined table ---
esttab workshop_ame contract_lpm using ///
    "$working_ANALYSIS/results/tables/probit_selection.rtf", ///
    se(%9.3f) star(* 0.1 ** 0.05 *** 0.01) label ///
    mtitles("Workshop attendance (AME, probit)" "Contract acceptance (LPM)") ///
    nonotes addnotes("Col 1: average marginal effects from probit, robust SE." ///
    "Col 2: linear probability model, robust SE (probit fails due to separation)." ///
    "* p<0.1, ** p<0.05, *** p<0.01." ///
    "Col 1 sample: wild meat sellers at baseline. Col 2: workshop attendees.") ///
    replace

* --- Export SI Table S11 (booktabs fragment for si.qmd) ---
* No `fragment` option: the manuscript \input{}s this file, so it needs its own
* \begin{tabular} wrapper. Omitting that was the defect found in
* 02_robustness_revenue_decomposition.do on 2026-07-29.
* 2026-10-21: column for the PAP H1 take-up probit added first; star scale of the
* paper (* 0.05, ** 0.01, *** 0.001) instead of the earlier 0.1/0.05/0.01
* 2026-10-22: the contract-acceptance LPM among attendees is dropped from the SI table
* (only 1 of 12 decliners has baseline data, so it cannot show anything about who
* declines); the PAP take-up model (4) takes its place.
* 2026-12-11: the take-up model on all 161 interviewed sellers (4b) is column 3 (main); complete case is column 4.
esttab takeup_h1 workshop_ame takeup_pap_all takeup_pap using ///
    "$working_ANALYSIS/results/tables/selection_models.tex", ///
    se(%9.3f) star(* 0.05 ** 0.01 *** 0.001) label booktabs ///
    keep(2.participation $sel_covariates share_bushmeat1 avg_daily_customers 2.business_age 3.business_age 4.business_age 9.business_age imp_missing bio_concern) ///
    order(2.participation share_bushmeat1 importance_bushmeat imp_missing avg_daily_customers 2.business_age 3.business_age 4.business_age 9.business_age bio_concern opinion_zoonoses) ///
    coeflabels(2.participation "Offered poster+compensation (vs poster)" 9.business_age "Business age not reported" imp_missing "Importance not reported (imputed at mean)") ///
    mtitles("Take-up by offer (AME)" "Workshop attendance (AME)" "Take-up, PAP covariates (`pap_est')" "Take-up, complete cases (`pap_est')") ///
    stats(N, labels("Observations") fmt(%9.0f)) ///
    nonotes nonumbers replace

di _n "Probit selection table written to results/tables/probit_selection.rtf"
di "Selection .tex written to results/tables/selection_models.tex"
di "MARKER_DONE"
