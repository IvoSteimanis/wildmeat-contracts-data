*---------------------
* DATA CLEANING
*---------------------
use "$working_ANALYSIS\processed\daily_sales_rdy.dta", clear

*Merge weekly qualitative data (multiple weeks per maquis)
sort maquis_id week_id
merge m:1 maquis_id week_id using "$working_ANALYSIS\processed\weekly_data.dta", keepusing(maquis_id week_id days_open best_dish special_events problems accounting_feedback)

drop if _merge!=3
sort maquis_id sales_date


**data validation
duplicates report maquis_id sales_date
*some duplicates (i.e. more than one entry per day)

*missing values
misstable summarize
misstable patterns



*create a table to check certain data and potentially re-entry
duplicates tag maquis_id sales_date, gen(dup_group)

sort maquis_id sales_date

list maquis_id maquis_name sales_date enumerator daily_revenue_reported daily_expenses_reported daily_profit_reported if dup_group > 0, sepby(maquis_id sales_date) noobs

preserve
keep if dup_group > 0
keep maquis_id day_id maquis_name week_number  sales_date enumerator  daily_revenue_reported daily_expenses_reported daily_profit_reported

sort enumerator maquis_id sales_date
* after the photo-review corrections no (maquis, date) duplicate should remain;
* export excel fails on an empty dataset, so only export when there is one
di "  remaining (maquis, date) duplicate days: " _N
if _N > 0 export excel using "$working_ANALYSIS\results\tables\duplicates_report.xlsx", firstrow(variables) replace
else capture erase "$working_ANALYSIS\results\tables\duplicates_report.xlsx"
restore

drop dup_group
* The hand-coded day drops and date fixes that used to follow here (L40-102,
* by enumerator) were moved on 2026-10-13 into the corrections file
* (data_corrections/review_results/legacy_01_6_corrections.csv, applied in 01_5
* before the 12-May filter, also when PHOTO_CORR is off). Changes against the old
* list, from the photo review: 589 day 704 is kept (its own 15.05 sheet, re-dated)
* and 589 days 537 and 539 are dropped (foreign series); the rule
* "drop if daily_revenue_reported == 100" became an explicit list of placeholder days.
* Remaining duplicates (maquis, date) are reported below and must be zero.
duplicates tag maquis_id sales_date, gen(dup_group)
quietly count if dup_group > 0
di "Remaining duplicate (maquis, date) days after corrections: " r(N)
preserve
keep if dup_group > 0
keep maquis_id day_id sales_date enumerator daily_revenue_reported daily_expenses_reported
capture export delimited using "$working_ANALYSIS\processed\data_audit\remaining_duplicate_days.csv", replace nolabel
restore
drop dup_group

/* OLD HAND-CODED BLOCK, kept for reference only (not executed)
*enumerator 22
drop if daily_revenue_reported == 100
drop if day_id==1737
drop if day_id==2106
drop if day_id==2107
drop if day_id==2109
drop if day_id==951
drop if day_id==952

*enumerator 23
replace sales_date = td(30jun2025) if day_id==1839 // 30.05 selected instead of 30.06

*enumerator 24
drop if day_id==1956 // wrong week, entered twice
drop if day_id==170 // entered twice
drop if day_id==425 // entered twice
drop if day_id==426 // entered twice
drop if day_id==427 // entered twice
drop if day_id==428 // entered twice
drop if day_id==429 // entered twice

*enumerator 26
drop if day_id==1037 // entered twice
drop if day_id==1038 // entered twice
drop if day_id==1039 // entered twice
drop if day_id==1040 // entered twice

*enumerator 29
drop if day_id==538 // entered twice, kept correct entry
replace sales_date = td(16may2025) if day_id==703 // 15.05 selected instead of 16.05 
drop if day_id==540
drop if day_id==704
drop if day_id==541 // entered twice
drop if day_id==542 // entered twice
drop if day_id==711 // entered twice
drop if day_id==513 // entered twice
drop if day_id==506 // entered twice
drop if day_id==515 // entered twice

*enumerator 30
replace sales_date=td(27may2025) if day_id==631 // 17may2025 instead of 27may2025 as on sales sheet (photo)

drop if day_id==1969
drop if day_id==1968
drop if day_id==1967
drop if day_id==1966

*enumerator 39
drop if day_id==258
drop if day_id==259
drop if day_id==260
drop if day_id==261

*check whether there are still duplicates
duplicates tag maquis_id sales_date, gen(dup_group)

sort maquis_id sales_date

list maquis_id day_id maquis_name sales_date enumerator daily_revenue_reported daily_expenses_reported daily_profit_reported if dup_group > 0, sepby(maquis_id sales_date) noobs
drop if day_id ==1512
drop if day_id==2108
drop if day_id==1294
END OF OLD BLOCK */


*Check if actual daily data exists consistent with reported days
bysort maquis_id intervention_week: gen actual_daily_entries = _N 
gen data_vs_reported = actual_daily_entries - days_open
gen data_vs_entered = actual_daily_entries - total_days_to_enter
gen flag_data_inconsistent = (abs(data_vs_reported) > 1) | (abs(data_vs_entered) > 1)

list maquis_id intervention_week enumerator days_open total_days_to_enter actual_daily_entries data_vs_reported data_vs_entered if flag_data_inconsistent == 1
*it seems assistants mostly entered more data than they selected they have collected data for. Excep for two restaurants in one week each: 602 and 615 (2 days less entered than what we have images for)
tabstat days_open total_days_to_enter actual_daily_entries data_vs_reported data_vs_entered, by(flag_data_inconsistent) stat(n mean sd min max)

*Wrong intervention week selected by assistants --> correct those
gen correct_week_number = .
replace correct_week_number = 1 if sales_date >= date("12may2025", "DMY") & sales_date <= date("18may2025", "DMY")
replace correct_week_number = 2 if sales_date >= date("19may2025", "DMY") & sales_date <= date("25may2025", "DMY")
replace correct_week_number = 3 if sales_date >= date("26may2025", "DMY") & sales_date <= date("01jun2025", "DMY")
replace correct_week_number = 4 if sales_date >= date("02jun2025", "DMY") & sales_date <= date("08jun2025", "DMY")
replace correct_week_number = 5 if sales_date >= date("09jun2025", "DMY") & sales_date <= date("15jun2025", "DMY")
replace correct_week_number = 6 if sales_date >= date("16jun2025", "DMY") & sales_date <= date("22jun2025", "DMY")
replace correct_week_number = 7 if sales_date >= date("23jun2025", "DMY") & sales_date <= date("29jun2025", "DMY")
replace correct_week_number = 8 if sales_date >= date("30jun2025", "DMY") & sales_date <= date("06jul2025", "DMY")

*Create correct intervention_week string
gen correct_intervention_week = ""
replace correct_intervention_week = "Semaine 1 (12.05 au 18.05)" if correct_week_number == 1
replace correct_intervention_week = "Semaine 2 (19.05 au 25.05)" if correct_week_number == 2
replace correct_intervention_week = "Semaine 3 (26.05 au 01.06)" if correct_week_number == 3
replace correct_intervention_week = "Semaine 4 (02.06 au 08.06)" if correct_week_number == 4
replace correct_intervention_week = "Semaine 5 (09.06 au 15.06)" if correct_week_number == 5
replace correct_intervention_week = "Semaine 6 (16.06 au 22.06)" if correct_week_number == 6
replace correct_intervention_week = "Semaine 7 (23.06 au 29.06)" if correct_week_number == 7
replace correct_intervention_week = "Semaine 8 (30.06 au 06.07)" if correct_week_number == 8

* Identify mismatches
gen week_mismatch = (week_number != correct_week_number) & !missing(sales_date) & !missing(week_number)
gen intervention_week_mismatch = (intervention_week != correct_intervention_week) & !missing(sales_date) & intervention_week != ""

* Report mismatches
di "=== WEEK ASSIGNMENT MISMATCHES ==="
count if week_mismatch == 1
di "week_number mismatches: " r(N)
count if intervention_week_mismatch == 1  
di "intervention_week mismatches: " r(N)

* Show examples of mismatches
list maquis_id enumerator sales_date week_number correct_week_number intervention_week correct_intervention_week if week_mismatch == 1 | intervention_week_mismatch == 1, sep(0)

*Summary by maquis
bysort maquis_id: egen total_mismatches = total(week_mismatch)
tab maquis_id total_mismatches

* Export mismatch report
preserve
    keep if week_mismatch == 1 | intervention_week_mismatch == 1
    keep maquis_id enumerator daily_revenue_reported daily_expenses_reported  sales_date  intervention_week correct_intervention_week
    di "  days whose date does not match their reporting week: " _N
    if _N > 0 export excel using "$working_ANALYSIS\processed\week_mismatches.xlsx", firstrow(variables) replace
restore


* After reviewing the mismatches, apply corrections
replace week_number = correct_week_number if !missing(correct_week_number)
replace intervention_week = correct_intervention_week if correct_intervention_week != ""


* Clean up
* one at a time: dup_group is no longer re-created since the hand-coded block moved
* to the corrections file (2026-10-15)
foreach v in _merge dup_group correct_week_number actual_daily_entries data_vs_reported data_vs_entered flag_data_inconsistent correct_intervention_week week_mismatch intervention_week_mismatch total_mismatches {
    capture drop `v'
}
	
	
	
	
*Day-level outcomes, extreme values (decisions.md 2026-10-13, 2026-10-19, 2026-10-21, 2026-12-09):
* main specification = NOT winsorized, as registered in the PAP (section 6: "No exclusions are
* planned, but sensitivity analyses will test robustness to winsorizing extreme values (above the
* 95th percentile/below the 5th percentile)"). From 19 Oct to 9 Dec 2026 the main specification
* was 1/99; it returned to the PAP after the pre-submission audit (2026-12-08, B7), since entry
* errors are corrected at source from the photographed sheets. The PAP sensitivity check (5/95)
* is computed in 04_export_estimates_for_R.do, section 1c, from the unwinsorized outcomes, so the
* public package reproduces it (2026-12-10). WINSOR_CUT "5 95" here gives the same cut.
* The _w suffix is kept on all outcome names: it marks the analysis version of a variable.
* Item-level winsorizing in 01_5 was removed: entry errors are now corrected at
* source from the photographed sheets, and the item caps cut verified values.
* The binary any-sale indicator is not winsorized (copied to _w unchanged).
if "$WINSOR_CUT" == "" global WINSOR_CUT "none"
di "Day-level winsorizing: $WINSOR_CUT"
global outcomes summed_sales summed_revenues summed_dishes summed_dish_revenues summed_expenses daily_profit total_bushmeat_revenue total_bushmeat_sold bushmeat_revenue_share bushmeat_sales_share bushmeat_revenue_share_all bushmeat_sales_share_all
sum $outcomes
foreach v of varlist $outcomes {
	if "$WINSOR_CUT" == "none" gen `v'_w = `v'
	else winsor2 `v', cuts($WINSOR_CUT)
}
gen sold_bushmeat_today_w = sold_bushmeat_today

* Non-wild meat outcomes, defined ONCE here (decisions.md 2026-11-02): food only, drinks excluded. Downstream scripts
* use these variables and never rebuild them. The _all versions keep every line (SI robustness rows).
gen double nonbushmeat_dishes_w      = summed_dishes_w - total_bushmeat_sold_w
gen double nonbushmeat_revenue_w     = summed_dish_revenues_w - total_bushmeat_revenue_w
gen double nonbushmeat_dishes_all_w  = summed_sales_w - total_bushmeat_sold_w
gen double nonbushmeat_revenue_all_w = summed_revenues_w - total_bushmeat_revenue_w
lab var nonbushmeat_dishes_w      "Non-wild meat dishes per day (food only, winsorized totals)"
lab var nonbushmeat_revenue_w     "Non-wild meat revenue per day, CFA (food only)"
lab var nonbushmeat_dishes_all_w  "Non-wild meat items per day incl. drinks (robustness)"
lab var nonbushmeat_revenue_all_w "Non-wild meat revenue per day incl. drinks, CFA (robustness)"

global outcomes_w summed_sales_w summed_revenues_w summed_dishes_w summed_dish_revenues_w summed_expenses_w daily_profit_w total_bushmeat_revenue_w total_bushmeat_sold_w sold_bushmeat_today_w bushmeat_revenue_share_w bushmeat_sales_share_w nonbushmeat_dishes_w nonbushmeat_revenue_w
sum $outcomes_w

*new variables and labels
lab def treat_lab 0 "Control" 1 "No Bushmeat", replace
lab val treat treat_lab


*--- Generate intervention phase identifier ---
gen phase = ""
* Pre-intervention: 12.05 to 25.05
replace phase = "pre-intervention" if sales_date >= date("12may2025", "DMY") & sales_date <= date("25may2025", "DMY")
* Intervention: 26.05 to 22.06  
replace phase = "intervention" if sales_date >= date("26may2025", "DMY") & sales_date <= date("22jun2025", "DMY")
* Post-intervention: 23.06 to 06.07
replace phase = "post-intervention" if sales_date >= date("23jun2025", "DMY") & sales_date <= date("06jul2025", "DMY")

* Label the variable
label var phase "Intervention phase based on sales_date"

* Create a numeric version for easier analysis
gen phase_num = .
replace phase_num = 1 if phase == "pre-intervention"
replace phase_num = 2 if phase == "intervention" 
replace phase_num = 3 if phase == "post-intervention"

* Period labels. TODO (decisions.md 2026-11-02, naming convention): rename to Pre-contract / Contract / Post-contract
* and make this the only definition, but ONLY after the R scripts that filter on this label text
* (e.g. phase_num == "Contract period" in fig_main_results_v2.R) switch to the numeric phase_num.
label define phase_lbl 1 "Baseline" 2 "Contract period" 3 "Follow-up"
label values phase_num phase_lbl
label var phase_num "Intervention phase (numeric)"

* Check the distribution
tab phase, missing
tab phase_num, missing

* Cross-check with existing week numbers
tab week_number phase, missing

* Summary by phase
bysort phase: summarize sales_date, format



***

*--- Estimation-sample flag (added 2026-10-16, decisions.md) ---
* 1 for maquis with at least one baseline (phase_num==1) day: the 53-maquis
* estimation sample. Maquis without baseline days (279) get 0. The regressions
* drop them already through the missing pre-period mean; descriptive scripts
* use this flag so raw means and model estimates describe the same sample.
* 2026-12-07 (IS, decisions.md): the main model is the pre-registered one, without
* the baseline-mean covariate, so every restaurant that started (handed in records)
* is in the estimation sample (54). has_baseline keeps the old flag (53) for the
* analyses defined against a restaurant's own pre-contract period (own-change
* imputation and bounds, menu "pre-existing dish", persistence decomposition,
* price and profit change vs baseline, recorded-days cost-effectiveness) and for
* the baseline-mean robustness model.
bys maquis_id: egen byte has_baseline = max(phase_num == 1)
label var has_baseline "Maquis has pre-contract accounting days"
gen byte est_sample = 1
label var est_sample "Estimation sample (all restaurants that started)"
preserve
    bys maquis_id: keep if _n == 1
    count
    di "est_sample: restaurants in the estimation sample = " r(N)
    assert r(N) == 54
    count if has_baseline == 1
    di "has_baseline: restaurants with pre-contract days = " r(N)
    assert r(N) == 53
    count if treat == 1
    assert r(N) == 32
restore

save "$working_ANALYSIS\processed\fieldexperiment_daily.dta", replace





**EOF