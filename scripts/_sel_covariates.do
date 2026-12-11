*-------------------------------------------------------------------------------------------------------
* _sel_covariates.do
*
* THE single definition of the selection / take-up covariate set. Sourced by
* 02_robustness_selection.do (SI Table S11) and by 02_analysis_intervention_survey.do
* (take-up determinants). Do not retype this list anywhere else.
*
* Created 2026-08-13 (IS). Before this file the two scripts carried different
* covariate sets and had drifted badly: the survey script still used
* empirical_expectations, which R dropped on 2026-07-09, and avg_daily_customers,
* which 02_robustness_selection.do had excluded on 2026-07-31 for coverage. The
* result was a take-up model estimated on TEN observations with nine regressors,
* after the probit failed outright and fell back to a linear probability model.
*
* WHY THESE FOUR, and why the obvious additions are absent:
*   - avg_daily_customers and the avg_daily_busmeat_sales derived from it are not
*     in the list. They were excluded on 2026-07-31 (IS) because coverage then
*     appeared to be 119/172 in the attendance frame and 18/68 in the acceptance
*     frame. That was an artefact: 01_2 built the average before the May 2025
*     short-form survey was appended, so its respondents (mostly attendees) had the
*     two items but no average. Fixed on 2026-10-16; coverage is now 161/172, the
*     11 missing being the never-interviewed sellers. The list was left unchanged;
*     daily customers are not added because the attendance model is not
*     pre-registered; the PAP take-up model includes them (decisions.md 2026-12-11).
*   - empirical_expectations is excluded for the same reason, 266/546 non-missing.
*     R dropped it on 2026-07-09; Stata had not followed until today.
*   - opinion_zoonoses is the SINGLE survey item. Do not substitute zoonosis_risk,
*     which is the two-item alpha scale built in 01_4 from opinion_zoonoses and
*     opinion_zoonoses2. r/fig_selection.R uses the single item, so the scale would
*     silently reintroduce the mismatch this file exists to prevent.
*
* The exclusions were fixed in advance of these estimates, not
* choices made to obtain a result. Keep it that way: if a covariate is added or
* removed here, record the reason and the coverage in decisions.md.
*-------------------------------------------------------------------------------------------------------

global sel_covariates importance_bushmeat opening_days opinion_zoonoses workers

* Short display labels. The stored label on opinion_zoonoses is the full survey
* item ("Diseases can spread from wild animals to humans through contact...") and
* overruns the table column. These match r/fig_selection.R, and use "wild meat"
* rather than "bushmeat" per the manuscript's terminology.
lab var importance_bushmeat "Importance of wild meat (0-10)"
lab var opening_days        "Days open per week"
lab var opinion_zoonoses    "Perceived zoonotic risk (1-5)"
lab var workers             "Number of workers"

** EOF
