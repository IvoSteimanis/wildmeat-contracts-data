*-----------------------------------------------
* 01_7_clean_followup2026.do
* Clean 2026 follow-up survey data (Yopougon)
*
* INPUT:  $DATA_RAW/civ/field_study_yopougon_follow-up_2026/ (XLSX)
* FORM:   $INSTRUMENTS/civ_field_study/follow_up_2026/2026_followup_yopougon.xlsx
* OUTPUT: $working_ANALYSIS/processed/2026_followup_rdy.dta
*-----------------------------------------------

clear all
cap mkdir "$working_ANALYSIS/processed"

* Instruments folder (two levels up from analysis, then into 02_instruments)
local _here "`c(pwd)'"
quietly cd "$working_ANALYSIS/../.."
global INSTRUMENTS "`c(pwd)'/02_instruments"
quietly cd "`_here'"


*===============================================
* SECTION 1: IMPORT VIA KOBO2STATA
*===============================================
* TODO: Download XLSX export from KoboToolbox and place in DATA_RAW folder
* kobo2stata applies variable and value labels from the XLSForm automatically
local data_xlsx "$DATA_RAW/civ/field_study_yopougon_follow-up_2026/2026_Follow-up_Survey_Yopougon.xlsx"
local xlsform   "$INSTRUMENTS/civ_field_study/follow_up_2026/2026_followup_yopougon.xlsx"

capture confirm file "`data_xlsx'"
if _rc {
    di as error "XLSX data export not found: `data_xlsx'"
    di as error "Download from KoboToolbox (XLS format) and place in the DATA_RAW folder."
    di as error "Falling back to CSV import (no automatic labels)."
    import delimited "$DATA_RAW/civ/field_study_yopougon_follow-up_2026/2026_Follow-up_Survey_Yopougon_-_all_versions_-_False_-_2026-05-26-10-27-21.csv", delimiter(";") bindquote(strict) varnames(1) clear
}
else {
    kobo2stata using "`data_xlsx'", xlsform("`xlsform'") surveylabel("label::English") choiceslabel("label::English(en)") dropnotes
}

di _N " observations imported"
describe, short


*===============================================
* SECTION 2: DROP TEST AND OUT-OF-WINDOW SUBMISSIONS
*===============================================
* enumerator == 99 marks test entries
capture destring enumerator, replace force
drop if enumerator == 99

* Data collection started 19 May 2026. Submissions BEFORE that date are
* pre-deployment tests by authors using real maquis IDs (not flagged
* enumerator=99). Later dates are kept: enumerators uploaded some final
* interviews with a delay (e.g., 23 May), and these are real observations
* (confirmed IS 2026-07-08).
gen _date = date(today, "YMD")
format _date %td
count if _date < date("2026-05-19", "YMD")
if r(N) > 0 {
    di as text "Dropping " r(N) " pre-deployment test submissions (before 19 May 2026):"
    list maquis_id enumerator today if _date < date("2026-05-19", "YMD"), noobs
    drop if _date < date("2026-05-19", "YMD")
}
drop _date

di _N " observations after dropping test and out-of-window submissions"


*===============================================
* SECTION 3: DROP INVALID AND HANDLE DUPLICATES
*===============================================
* Drop rows with blank or non-numeric maquis_id
drop if maquis_id == "" | maquis_id == " "
destring maquis_id, replace force
drop if maquis_id == .

* Handle duplicate submissions: keep the completed interview per maquis.
* Revisits occurred when the owner was absent on the first visit.
duplicates tag maquis_id, gen(_dup)
tab _dup
if r(N) > 0 {
	capture destring complete, replace force
	* Rank: complete interviews first, then latest date as tiebreaker
	* A missing 'complete' (80 of 161 rows) means not recorded as complete: code it 0, not missing, because Stata
	* sorts missing last, which kept the unrecorded row over the completed one for IDs 53 and 562 (audit 2026-12-08, B3).
	gen _is_complete = (complete == 1)
	bys maquis_id (_is_complete today): gen _sub_order = _n
	bys maquis_id: gen _n_subs = _N
	di "Duplicate submissions (keeping most complete):"
	list maquis_id enumerator today complete _sub_order if _n_subs > 1, noobs
	keep if _sub_order == _n_subs
	drop _sub_order _n_subs _is_complete
}
drop _dup

di _N " observations after deduplication"


*===============================================
* SECTION 4: FIELDWORK TRACKING
*===============================================
gen wave = "followup_2026"

capture destring maquis_found consent participation_recall complete mpl_order, replace force

gen fu_found    = (maquis_found == 1) if maquis_found != .
gen fu_consent  = (consent == 1)      if consent != .
gen fu_complete = (complete == 1)     if complete != .
gen fu_mpl_completed = (mpl_order != .) if mpl_order != .

lab var fu_found        "Maquis found at follow-up"
lab var fu_consent      "Consent obtained"
lab var fu_complete     "Survey completed"
lab var fu_mpl_completed "Completed MPL module"

di "Fieldwork summary:"
tab fu_found
tab fu_consent  if fu_found == 1
tab fu_complete if fu_consent == 1
tab fu_mpl_completed if fu_consent == 1


*===============================================
* SECTION 5: DESTRING AND RECODE MISSINGS
*===============================================
* Destring all remaining string variables that can be numeric
ds, has(type string)
foreach v in `r(varlist)' {
	capture destring `v', replace
}

* Recode -88 (don't know) and -99 (refuse) to Stata missing
ds, has(type numeric)
foreach v in `r(varlist)' {
	replace `v' = . if `v' == -88
	replace `v' = . if `v' == -99
}


*===============================================
* SECTION 6: RENAME MULTI-SELECT COLUMNS
*===============================================
* import delimited replaces / with _ and - with _
* KoBo codes: -66 = other, -88 = don't know, -99 = refuse
* These become double-underscore names (e.g., meats_offered__66)

* --- meats_offered ---
capture rename meats_offered__66 meats_offered_other_flag
capture rename meats_offered__88 meats_offered_dk
capture rename meats_offered__99 meats_offered_refuse

* --- reasons_stopped ---
capture rename reasons_stopped__66 reasons_stopped_other_flag
capture rename reasons_stopped__88 reasons_stopped_dk

* --- customer_reaction_stop ---
capture rename customer_reaction_stop__66 customer_reaction_other_flag
capture rename customer_reaction_stop__88 customer_reaction_dk

* --- why_stopped_accounting ---
capture rename why_stopped_accounting__66 why_stopped_acct_other_flag

* --- info_exchange ---
capture rename info_exchange__66 info_exchange_other_flag

* --- intervention_audit (no negative codes) ---

* --- reason_no_consent ---
capture rename reason_no_consent__66 reason_no_consent_other_flag

* --- reason_not_found ---
capture rename reason_not_found__66 reason_not_found_other_flag


*===============================================
* SECTION 7: MPL HARMONIZATION
*===============================================
* The MPL was presented in ascending (mpl_order==1) or descending (mpl_order==0) order.
* Create unified accept_XXXXX variables (1=Yes, 0=No) at each price level.

local prices "10000 15000 20000 25000 30000 35000 40000 45000 50000 55000 60000 65000"

foreach p of local prices {
	* Ensure source columns are numeric
	capture destring mpl_asc_`p', replace force
	capture destring mpl_desc_`p', replace force

	gen accept_`p' = .
	replace accept_`p' = mpl_asc_`p'  if mpl_order == 1
	replace accept_`p' = mpl_desc_`p' if mpl_order == 0
	lab var accept_`p' "Accept contract at `p' CFA/week (1=Yes, 0=No)"
}

* Verify: each MPL respondent has data from exactly one source
gen _check = (mpl_asc_10000 != . & mpl_desc_65000 != .) if accept_10000 != .
assert _check == 0 if _check != .
drop _check

di "MPL harmonization complete. Respondents with MPL data:"
count if accept_10000 != .


*===============================================
* SECTION 8: WTA DERIVATION AND QUALITY FLAGS
*===============================================

* --- Count total acceptances ---
egen n_accept = rowtotal(accept_10000 accept_15000 accept_20000 accept_25000 accept_30000 accept_35000 accept_40000 accept_45000 accept_50000 accept_55000 accept_60000 accept_65000) if accept_10000 != .

* --- Boundary flags ---
gen always_reject = (n_accept == 0) if accept_10000 != .
gen always_accept = (n_accept == 12) if accept_10000 != .
lab var n_accept     "Number of price levels accepted"
lab var always_reject "Never accepts (WTA > 65,000 CFA)"
lab var always_accept "Accepts at all prices (WTA <= 10,000 CFA)"

* --- MPL quality classification ---
capture destring mpl_switches, replace force
gen mpl_quality = .
replace mpl_quality = 0 if mpl_switches == 0 & accept_10000 != .
replace mpl_quality = 1 if mpl_switches == 1
replace mpl_quality = 2 if mpl_switches == 2
replace mpl_quality = 3 if mpl_switches >= 3 & mpl_switches != .
lab def mpl_qual_lbl 0 "No switch (always reject)" 1 "Clean (1 switch)" 2 "Minor inconsistency (2)" 3 "Problematic (3+)", replace
lab val mpl_quality mpl_qual_lbl
lab var mpl_quality "MPL response quality"

di "MPL quality distribution:"
tab mpl_quality

* --- WTA codings (decisions.md 2026-12-09, audit B4) ---
* 16 of 58 price-list respondents switch more than once; most accept 50,000 (the 2025 contract
* price) but reject higher prices. Two codings:
*   wta_first_accept = lowest accepted price (MAIN since 2026-12-09, IS): assumes acceptance at
*                      every higher price, the upper end for demand;
*   wta_stable       = lowest price accepted together with every higher price (main until
*                      2026-12-09): the lower end for demand.
* wta_followup, used by every downstream script, follows $WTA_RULE: "first" (default) or "stable".
* --- WTA: stable switch from top ---
* WTA = lowest price at which respondent accepts AND accepts all higher prices.
* For multiple-switchers, this ignores isolated acceptances below the stable range.
* For always-reject, WTA remains missing (right-censored above 65,000).

* Step 1: compute stable acceptance indicators (from 65k downward)
gen _stable_65000 = (accept_65000 == 1) if accept_65000 != .
gen _stable_60000 = (accept_60000 == 1 & _stable_65000 == 1) if accept_60000 != .
gen _stable_55000 = (accept_55000 == 1 & _stable_60000 == 1) if accept_55000 != .
gen _stable_50000 = (accept_50000 == 1 & _stable_55000 == 1) if accept_50000 != .
gen _stable_45000 = (accept_45000 == 1 & _stable_50000 == 1) if accept_45000 != .
gen _stable_40000 = (accept_40000 == 1 & _stable_45000 == 1) if accept_40000 != .
gen _stable_35000 = (accept_35000 == 1 & _stable_40000 == 1) if accept_35000 != .
gen _stable_30000 = (accept_30000 == 1 & _stable_35000 == 1) if accept_30000 != .
gen _stable_25000 = (accept_25000 == 1 & _stable_30000 == 1) if accept_25000 != .
gen _stable_20000 = (accept_20000 == 1 & _stable_25000 == 1) if accept_20000 != .
gen _stable_15000 = (accept_15000 == 1 & _stable_20000 == 1) if accept_15000 != .
gen _stable_10000 = (accept_10000 == 1 & _stable_15000 == 1) if accept_10000 != .

* Step 2: WTA = lowest price with stable acceptance through 65k
gen wta_stable = .
replace wta_stable = 10000 if _stable_10000 == 1
replace wta_stable = 15000 if _stable_15000 == 1 & wta_stable == .
replace wta_stable = 20000 if _stable_20000 == 1 & wta_stable == .
replace wta_stable = 25000 if _stable_25000 == 1 & wta_stable == .
replace wta_stable = 30000 if _stable_30000 == 1 & wta_stable == .
replace wta_stable = 35000 if _stable_35000 == 1 & wta_stable == .
replace wta_stable = 40000 if _stable_40000 == 1 & wta_stable == .
replace wta_stable = 45000 if _stable_45000 == 1 & wta_stable == .
replace wta_stable = 50000 if _stable_50000 == 1 & wta_stable == .
replace wta_stable = 55000 if _stable_55000 == 1 & wta_stable == .
replace wta_stable = 60000 if _stable_60000 == 1 & wta_stable == .
replace wta_stable = 65000 if _stable_65000 == 1 & wta_stable == .

drop _stable_*
lab var wta_stable "WTA switching point, CFA/week (stable from top)"

* --- Alternative WTA: first acceptance (for sensitivity) ---
gen wta_first_accept = .
foreach p of local prices {
	replace wta_first_accept = `p' if accept_`p' == 1 & wta_first_accept == .
}
lab var wta_first_accept "WTA first acceptance, CFA/week (any accept)"

* --- main coding ---
if "$WTA_RULE" == "" global WTA_RULE "first"
assert inlist("$WTA_RULE", "first", "stable")
gen wta_followup = cond("$WTA_RULE" == "first", wta_first_accept, wta_stable)
lab var wta_followup "WTA, CFA/week (main coding: $WTA_RULE)"
di "WTA main coding: $WTA_RULE"

* --- Flag where the two measures diverge ---
gen wta_diverges = (wta_stable != wta_first_accept) if wta_first_accept != .
lab var wta_diverges "Stable and first-accept WTA differ (multiple-switcher)"

di "WTA summary (stable switch):"
tab wta_followup if accept_10000 != .
di "WTA summary (first accept):"
tab wta_first_accept if accept_10000 != .
di "Divergence between methods:"
tab wta_diverges if accept_10000 != .


*===============================================
* SECTION 9: INDEX CONSTRUCTION
*===============================================
* Match existing endline construction (02_analysis_intervention_survey.do lines 156, 167)
capture destring openness1 openness2 openness3 openness4 openness5 openness6 openness7, replace force
capture destring intention1 intention2 intention3, replace force

* openness2 is worded negatively ([R] in the codebook): reverse it on the 1-5 scale as 6 - x. 'asis' stops
* alpha from flipping signs itself, which reversed it as -x and shifted the index by -6/7 (audit 2026-12-08, B1).
assert inrange(openness2, 1, 5) | missing(openness2)
gen openness2_r = 6 - openness2
alpha openness1 openness2_r openness3 openness4 openness5 openness6 openness7, asis gen(openness_index)
drop openness2_r
alpha intention1 intention2 intention3, asis gen(intention_index)

lab var openness_index  "Openness to change index (Cronbach alpha)"
lab var intention_index "Intention to reduce bushmeat index (Cronbach alpha)"


*===============================================
* SECTION 10: LABEL CONSTRUCTED VARIABLES
*===============================================
* kobo2stata labels survey variables from the XLSForm;
* only constructed variables need manual labels here.
lab var wave                "Survey wave"

lab def participation_lbl 0 "Non-participant" 1 "Control" 2 "Treatment" 3 "Unknown", replace
lab val participation_recall participation_lbl


*===============================================
* SECTION 11: DROP METADATA AND SAVE
*===============================================
* Drop KoBo system variables
capture drop _id _uuid _submission_time _validation_status _notes _status _submitted_by __version__ _tags meta_rootuuid _index

* Drop note/header/intro fields (display-only in the survey)
capture drop note*
capture drop start_info consent_info debriefing_info note_openness note_pressure mobile_money_intro info_treatment_intro info_treatment_image
capture drop mpl_intro mpl_asc_header mpl_desc_header

* Drop the raw ascending/descending MPL columns (unified into accept_*)
foreach p of local prices {
	capture drop mpl_asc_`p'
	capture drop mpl_desc_`p'
}

* Drop MPL warning fields (diagnostic, already captured in mpl_quality)
capture drop mpl_warning mpl_direction_warning mpl_wrong_direction

* Order key variables first
order maquis_id wave enumerator participation_recall maquis_found consent ///
      fu_found fu_consent fu_complete fu_mpl_completed ///
      bushmeat_current_check daily_profit share_bushmeat1 share_bushmeat2 importance_bushmeat ///
      mpl_order n_accept mpl_quality mpl_switches wta_followup wta_first_accept wta_diverges ///
      always_reject always_accept ///
      openness_index intention_index

compress
save "$working_ANALYSIS/processed/2026_followup_rdy.dta", replace

di _n "=== CLEANING COMPLETE ==="
di "Total observations: " _N
count if fu_mpl_completed == 1
di "  with MPL data: " r(N)
count if wta_followup != .
di "  with valid WTA (stable): " r(N)
count if always_reject == 1
di "  always reject (WTA > 65k): " r(N)
tab participation_recall if fu_mpl_completed == 1


** EOF
