*-----------------------------
* (1) IMPORT DATA FROM KOBO
*------------------------------
clear all
** Import dataset and automatically label dataset from survey xls form using kobo2stata
kobo2stata using "$DATA_RAW/civ/field_study_yopougon_2025_endline/endline_2025_07_17.xlsx", xlsform("$DATA_RAW/civ/field_study_yopougon_2025_endline/2025_endline_questions.xlsx") surveylabel("label::English") choiceslabel("label::English(en)") dropnotes
*creates seperate .dta files in long-format for each repeat group question that need to be combined ("merged") with the main dataset

use "$DATA_RAW/civ/field_study_yopougon_2025_endline/endline_2025_07_17-Enquête finale.dta"
*clean double submissions for the same maquis_id
tab maquis_id
* remove two submissions for same maquis_id
drop if maquis_id==182 & consent==0
drop if _index== 84 // enum tried to contact the same maquis twice, both times not available, just keep the first observation
drop if _index== 107 // enum tried to contact the same maquis twice, both times not available, just keep the first observation
drop if _index== 78 // enum tried to contact the same maquis twice, both times not available, just keep the first observation

drop if respondent_same_other=="Julian test"


gen wave = "endline" 


*recode don't knows and will not say answers
ds, has(type numeric)

foreach v in `r(varlist)' {
	replace `v' = . if `v' == -88 
	replace `v' = . if `v' == -99
}


*drop all missing obvesration with no maquis_id (from)
drop if maquis_id==.

missings report
*drop all variables that have only missing values
missings dropvars, force

**there are some duplicates and I don't know why: maquis_id's: 96, 312, 609, 624
duplicates list maquis_id wave enumerator 


*Define "second interview", and keep the second interview as assitants confirmed they went back and did a second interview with these four maquis
*
* NON-DETERMINISM FIX 2026-07-28: sorting on `today' alone is not sufficient.
* Maquis 312 was interviewed TWICE ON THE SAME DAY (2025-07-07, start 11:59 and
* 12:40), so `today' ties and Stata's sort order within ties is arbitrary. The
* record kept then depended on incidental upstream changes to the dataset, and
* the two records disagree on the outcome (bushmeat_current_check = 0 in the
* first interview, 1 in the second). That single restaurant moved the endline
* treatment selling share between 52% and 56%, and shifted the openness and
* intention index contrasts and their p-values.
*
* Sorting on `start' (ISO8601, sorts correctly as a string) breaks the tie
* deterministically and implements the stated intent: keep the LATER interview.
* For maquis 312 that is the 12:40 interview, giving 56%, which matches
* manuscript/reconciliation/sample_waterfall.md.
capture confirm variable start
if _rc {
    di as error "WARNING: variable -start- not found; falling back to -today- only."
    di as error "Same-day duplicate interviews will be resolved arbitrarily."
    bys maquis_id (today): gen interview_order = _n
}
else {
    bys maquis_id (today start): gen interview_order = _n
}
bys maquis_id: gen n_interviews = _N
keep if interview_order == n_interviews

* Guard: the tie-break must be unique, otherwise the line above is silently
* arbitrary again for any future same-day duplicate.
* NB: use a real varname and drop it explicitly. A tempvar would survive into
* the -save- below and be written into 2025_endline_rdy.dta.
capture drop _dupflag
duplicates tag maquis_id, gen(_dupflag)
quietly count if _dupflag > 0
local n_still_dup = r(N)
drop _dupflag
if `n_still_dup' > 0 {
    di as error "ERROR: `n_still_dup' rows still share a maquis_id after dedup."
    di as error "The interview tie-break did not resolve uniquely - inspect before proceeding."
    exit 459
}

*checke for duplicates
duplicates list maquis_id enumerator participation_recall
*looks good for now.


*save non-anonymized
save "$working_ANALYSIS\processed\2025_endline_rdy.dta", replace


