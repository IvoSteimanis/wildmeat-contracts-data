*-----------------------------
* (1) IMPORT DATA FROM KOBO
*------------------------------
* PATH PATTERN (May 2026 reorg):
*   READS  → $DATA_RAW/civ/field_study_yopougon_2023_baseline/   (raw KoBo exports, single source of truth)
*   WRITES → $working_ANALYSIS/processed/baseline_yopougon/      (paper-specific intermediates)
*   FINAL  → $working_ANALYSIS/processed/                        (analysis-ready file)
* See ../README.md for the full path-translation table.

clear all
cap mkdir "$working_ANALYSIS/processed"
cap mkdir "$working_ANALYSIS/processed/baseline_yopougon"

** Import dataset and automatically label dataset from survey xls form using kobo2stata
kobo2stata using "$DATA_RAW/civ/field_study_yopougon_2023_baseline/baseline_maquis.xlsx", xlsform("$DATA_RAW/civ/field_study_yopougon_2023_baseline/youpogon_survey_form.xlsx") surveylabel("label::English") choiceslabel("label::English(en)") dropnotes
*creates seperate .dta files in long-format for each repeat group question that need to be combined ("merged") with the main dataset


*-----------------------------------------------------------------
*Reshape "repeat group" questions from LONG into WIDE format
*-----------------------------------------------------------------
*this step needs to be repeated for each repeat group question (each sheet in the excel will be saved as an indiviual .dta file)
use "$DATA_RAW/civ/field_study_yopougon_2023_baseline/baseline_maquis-dishes_info.dta", clear

*encode converts string variable to numerical one and keeps strings as variable labels!
encode dish_selected, gen(dish_)
drop if dish_==.

egen dish_number = rowtotal(dish_days2 dish_days3 dish_days4 dish_days5 dish_days6 dish_days7 dish_days8)
replace dish_number=7 if dish_days1==1

drop _index dish_selected dish_days dish_total dish_days1 dish_days2 dish_days3 dish_days4 dish_days5 dish_days6 dish_days7 dish_days8 _parent_table_name _submission__id _submission__uuid _submission__submission_time _submission__validation_status _submission__notes _submission__status _submission__submitted_by _submission__tags
rename _parent_index _index

*
reshape wide dish_number, i(_index) j(dish_)
foreach x of varlist dish_number1-dish_number5 {
	lab var `x' "Numb-er of days dish was available in the last 7 days."
}
rename dish_number1 agouti_days
rename dish_number2 biche_days
rename dish_number3 beef_days
rename dish_number4 fish_days
rename dish_number5 chicken_days

save "$working_ANALYSIS/processed/baseline_yopougon/dishes_wide.dta", replace


*--------------------------------------------------
* Merge repeat group .dta files with main dataset
*---------------------------------------------------
*this step needs to be repeated for each
use "$DATA_RAW/civ/field_study_yopougon_2023_baseline/baseline_maquis-BehaviorChange.dta", clear
merge 1:1 _index using  "$working_ANALYSIS/processed/baseline_yopougon/dishes_wide.dta"
tab _merge // merging has worked
drop _merge
save "$working_ANALYSIS/processed/baseline_yopougon/baseline_merged.dta", replace




*--------------------------------------------------
* General cleaning
*--------------------------------------------------
use "$working_ANALYSIS/processed/baseline_yopougon/baseline_merged.dta", clear
*unique respondent id
rename _index id
lab var id "unique respondent id"
order id, b(start)

*bushmeat selling maquis?
egen bushmeat_types_sold = rowtotal(dishes3 dishes5 dish_other1 dish_other2 dish_other3 dish_other4 dish_other5)
gen bushmeat_maquis = 0
replace bushmeat_maquis = 1 if bushmeat_types_sold>0
lab var bushmeat_maquis "Maquis that sold bushmeat in the past 7 days."
lab def yes_no 0 "No" 1 "Yes", replace
lab val bushmeat_maquis yes_no


*drop all variables that have only missing values
missings dropvars, force


save "$working_ANALYSIS/processed/baseline_rdy.dta", replace
