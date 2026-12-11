*---------------------------------------
* (1) COMBINE BASELINE AND ENDLINE DATA
*---------------------------------------

* Append with endline data
use  "$working_ANALYSIS\processed\2025_baseline_rdy.dta", clear

append using "$working_ANALYSIS\processed\2025_endline_rdy.dta", force

encode wave, gen(wave2)


*recode don't knows and will not say answers
ds, has(type numeric)

foreach v in `r(varlist)' {
	replace `v' = . if `v' == -88 
	replace `v' = . if `v' == -99
}


*drop unnecessary variables
missings dropvars, force

drop deviceid id today end_001 gps_coord   written_consent reason_complete appointment  _id _uuid _submission_time _status _submitted_by __version__  no_accounting_training    written_consent_URL _index 

order participate_ft FT_id notes contract_offered contract_type contract_accepted started_project finished_project, last



*consent variable missing for maquis that onyl participated in the financial accounting workshops but not in the surveys
replace consent = 1 if consent ==. // n=11, correct


*do not need the detailed bushmeat information 
drop dish_days_other dish_plates_other dish_price_other dish_profit_other dish_days_beef dish_plates_beef dish_price_beef dish_profit_beef dish_days_bat dish_plates_bat dish_price_bat dish_profit_bat dish_days_chimpanzee dish_plates_chimpanzee dish_price_chimpanzee dish_profit_chimpanzee dish_days_goat dish_plates_goat dish_price_goat dish_profit_goat dish_days_antilope dish_plates_antilope dish_price_antilope dish_profit_antilope dish_days_sheep dish_plates_sheep dish_price_sheep dish_profit_sheep dish_days_bird dish_plates_bird dish_price_bird dish_profit_bird dish_days_pangolin dish_plates_pangolin dish_price_pangolin dish_profit_pangolin dish_days_fish dish_plates_fish dish_price_fish dish_profit_fish dish_days_porc dish_plates_porc dish_price_porc dish_profit_porc dish_days_chicken dish_plates_chicken dish_price_chicken dish_profit_chicken dish_days_reptiles dish_plates_reptiles dish_price_reptiles dish_profit_reptiles dish_days_agouti dish_plates_agouti dish_price_agouti dish_profit_agouti dish_days_monkey dish_plates_monkey dish_price_monkey dish_profit_monkey

*create additional variables (cap drop guards for idempotent re-runs)
cap drop bio_risk_bushmeat
alpha opinion_biodiversity opinion_biodiversity2, gen(bio_risk_bushmeat)
cap drop zoonosis_risk
alpha opinion_zoonoses opinion_zoonoses2, gen(zoonosis_risk)
cap drop maquis_age*
tab business_age, gen(maquis_age)
cap drop daily_profit1 daily_profit2 daily_profit3 daily_profit4 daily_profit5
tab daily_profit, gen(daily_profit)
cap drop workers
gen workers = workers_paid + workers_unpaid

replace empirical_expectations = empirical_expectations*10
*label variables
lab var female "Female Owner (%)"
lab var maquis_age1 "<1"
lab var maquis_age2 "1 - 3"
lab var maquis_age3 "3 - 10"
lab var maquis_age4 "> 10"
lab var opening_days "Days open per week"
lab var workers "Number of workers"
lab var avg_daily_customers "Daily customers"
lab var daily_profit1 "< 10,000"
lab var daily_profit2 "10,000 - 20,000"
lab var daily_profit3 "20,001 - 35,000"
lab var daily_profit4 "35,001 - 50,000"
lab var daily_profit5 "> 50,000"
lab var avg_daily_busmeat_sales "Daily bushmeat sales (dishes)"
lab var importance_bushmeat "Importance of bushmeat (0 to 10)"
lab var empirical_expectations "Belief: % of Others Selling Bushmeat"
lab var zoonosis_risk "Bushmeat creates zoonotic risk (0 to 10)"
lab var bio_risk_bushmeat "Bushmeat threatens wildlife (0 to 10)"
	

sort maquis_id wave
lab def pa_lbl 0 "Non-participants" 1 "Control" 2 "Treatment", replace
lab val participation pa_lbl
lab def vendor_lbl 0 "Non-Bushmeat Maquis" 1 "Bushmeat Maquis", replace
lab val bushmeat_maquis vendor_lbl


sort maquis_id wave2
xtset maquis_id wave2
xtdescribe

foreach v in intervention treatment participation {
    bys maquis_id (wave2): replace `v' = `v'[1] if wave2 == 2
}


*save non-anonymized
save "$working_ANALYSIS\processed\2025_field_study_surveys.dta", replace




*save anonymized
label values enumerator
drop maquis_name surname name phone_number contact_name phone_number_mm same_phone phone_number_updated surname_you name_you  mobile_money latitude longitude




save "$working_ANALYSIS\processed\2025_field_study_surveys_anon.dta", replace


