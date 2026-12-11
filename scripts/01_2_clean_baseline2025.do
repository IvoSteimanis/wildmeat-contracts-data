*------------------------------------------
* Step 1: Import 2025 baseline survey data
*------------------------------------------
clear all
** Import dataset and automatically label dataset from survey xls form using kobo2stata
kobo2stata using "$DATA_RAW/civ/field_study_yopougon_2025_baseline/baseline.xlsx", xlsform("$DATA_RAW/civ/field_study_yopougon_2025_baseline/2025_baseline_youpogon.xlsx") surveylabel("label::English") choiceslabel("label::English(en)") dropnotes
*creates seperate .dta files in long-format for each repeat group question that need to be combined ("merged") with the main dataset


*-----------------------------------------------------------------
*Reshape "repeat group" questions from LONG into WIDE format
*-----------------------------------------------------------------
*this step needs to be repeated for each repeat group question (each sheet in the excel will be saved as an indiviual .dta file)
use "$DATA_RAW/civ/field_study_yopougon_2025_baseline/baseline-dishes_info.dta", clear

*drop all variables that have only missing values
missings dropvars, force

*recode don't knows and will not say answers
ds, has(type numeric)

foreach v in `r(varlist)' {
	replace `v' = . if `v' == -88 
	replace `v' = . if `v' == -99
}

*how many observations are missing?
missings report 


*encode converts string variable to numerical one and keeps strings as variable labels!
encode dish_selected, gen(dish) lab(dish_selected)
bys dish: sum dish_frequency dish_frequency2 dish_price dish_profit
tab dish
numlabel, add
tab dish


drop if dish==.

drop  _index dish_selected _parent_table_name _submission__id _submission__uuid _submission__submission_time  _submission__status _submission__submitted_by _submission___version__
rename _parent_index _index


*Reshape all information into wide format (i.e. store information for each meat selected into seperate variables)
rename dish_frequency dish_days
rename dish_frequency2 dish_plates
reshape wide dish_days dish_plates dish_price dish_profit, i(_index) j(dish)


rename *1 *_other
rename *2 *_beef
rename *3 *_bat
rename *4 *_chimpanzee
rename *5 *_goat
rename *6 *_antilope
rename *7 *_sheep
rename *8 *_bird
rename *9 *_pangolin
rename *10 *_fish
rename *1_other *_porc
rename *1_beef *_chicken
rename *1_bat *_reptiles
rename *1_chimpanzee *_agouti
rename *1_goat *_monkey

save "$working_ANALYSIS\processed\2025_dishes_wide.dta", replace



*--------------------------------------------------
* Merge repeat group .dta files with main dataset
*---------------------------------------------------
*this step needs to be repeated for each
use "$DATA_RAW/civ/field_study_yopougon_2025_baseline/baseline-Survey_Maquis Owners.dta", clear
merge 1:1 _index using  "$working_ANALYSIS\processed\2025_dishes_wide.dta"
tab _merge // merging has worked (all matched _merge==3)
drop _merge

save "$working_ANALYSIS\processed\2025_base_step1.dta", replace



*--------------------------------------------------
* General cleaning
*--------------------------------------------------
use "$working_ANALYSIS\processed\2025_base_step1.dta", clear
*unique maquis id
rename _index id
sort id
lab var id "unique respondent id" 
order id, b(start)

gen maquis_id_new = maquis_id
sort maquis_previous id
gen id_new= _n
replace maquis_id = 249+id_new if maquis_previous==0
drop maquis_id_new id_new
sort maquis_id 
order id maquis_id, b(start)

save "$working_ANALYSIS\processed\2025_base_step2.dta", replace


*--------------------------------------------------
* Step 2: Merge 2023 gps data with 2025 revisited maquis
*---------------------------------------------------
* Revisited maquis carry no 2025 GPS reading; their coordinates come from the
* 2023 census. The crosswalk is NOT manual: maquis_id IS the 2023 record id for
* revisited restaurants, which is exactly why new 2025 maquis are offset by 249
* in Step 1 above (the first 249 ids are reserved for the 2023 census). The
* lookup is therefore rebuilt here from the 2023 processed output, and the
* hand-built baseline_gps_only.dta is no longer required.
*
* Verified 2026-07-28: of the 427 consented maquis, 51 have maquis_id <= 249,
* all 51 lack a 2025 reading, and all 51 match a 2023 coordinate. Coverage goes
* from 361 to 412 of 427 overall, and from 50 to 56 of 56 among contract
* signers. The 15 that remain uncovered are survey-only maquis with
* maquis_id > 249 for which no reading was ever recorded.
*
* Requires 01_1_clean_baseline2023.do to have run first (it does, in run.do).
* Below, `latitude'/`longitude' hold the 2023 coordinate; lines further down
* backfill them with the 2025 reading (_gps_coord_*) wherever they are missing.

capture confirm file "$working_ANALYSIS/processed/baseline_rdy.dta"
if _rc {
	di as error "ERROR: processed/baseline_rdy.dta not found."
	di as error "Run 01_1_clean_baseline2023.do before this script (see run.do)."
	exit 601
}

use "$working_ANALYSIS/processed/baseline_rdy.dta", clear
rename id maquis_id
capture confirm variable latitude
if _rc {
	rename _gps_coord_latitude  latitude
	rename _gps_coord_longitude longitude
}
keep maquis_id latitude longitude
drop if latitude==. | longitude==.
duplicates drop maquis_id, force
tempfile gps23
save `gps23', replace

use "$working_ANALYSIS\processed\2025_base_step2.dta", clear
merge m:1 maquis_id using `gps23', keep(master match)
di as result "2023 GPS backfill: `=r(N)' rows; matched = number of revisited maquis"
tab _merge
drop _merge



*recode don't knows (-88) and will not say (-99)answers
ds, has(type numeric)
foreach x in `r(varlist)' {
	replace `x' = . if `x' == -88 | `x'==-99
	
}


*bushmeat selling maquis?
egen bushmeat_frequency_14 = rowmean(dish_days_bat dish_days_chimpanzee dish_days_antilope dish_days_bird dish_days_pangolin dish_days_reptiles dish_days_agouti dish_days_monkey)

sort meats_offered_other

replace bushmeat_frequency_14 = 0 if bushmeat_frequency_14==.
gen bushmeat_maquis = 0
replace bushmeat_maquis = 1 if bushmeat_frequency_14>0
lab var bushmeat_maquis "Maquis that sold bushmeat in the past 14 days."
lab def yes_no 0 "No Bushmeat" 1 "Bushmeat", replace
replace bushmeat_maquis = 1 if meats_offered_other== "Agouti"
replace bushmeat_maquis = 1 if meats_offered_other== "Biche"
replace bushmeat_maquis = 1 if meats_offered_other== "Biches"
replace bushmeat_maquis = 1 if meats_offered_other== "Herison"
replace bushmeat_maquis = 1 if meats_offered_other== "Herison, rat"
replace bushmeat_maquis = 1 if meats_offered_other== "Herisson et rat"
replace bushmeat_maquis = 1 if meats_offered_other== "Magouste ecureil"
replace bushmeat_maquis = 1 if meats_offered_other== "Rapamise, hèrison, rat"
replace bushmeat_maquis = 1 if meats_offered_other== "Rat"
replace bushmeat_maquis = 1 if meats_offered_other== "Ecureil  mangouste et chat de brousse et silvestre"
replace bushmeat_maquis = 1 if meats_offered_other== "Tout ce qu'elle trouve au marché comme viande de brousse d'un coût abordable"
replace bushmeat_maquis = 1 if meats_offered_other== "Elle ne cuisine que sous les commandes, c'est-à-dire en fonction de leur besoins. Viande de brousse, et autres déjà cités"
replace bushmeat_maquis = 1 if meats_offered_other== "erisson"
replace bushmeat_maquis = 1 if meats_offered_other== "Tout ce qui concerne la viande de brousse sauf les reptiles"
replace bushmeat_maquis = 1 if meats_offered_other == "Herisson et biche"
replace bushmeat_maquis = 1 if meats_offered_other == "Agouti herisson et rat"
replace bushmeat_maquis = 1 if meats_offered_other == "Biche et rat"
replace bushmeat_maquis = 1 if meats_offered_other == "Erisson"
replace bushmeat_maquis = 1 if meats_offered_other == "Herisson et biche"
replace bushmeat_maquis = 1 if meats_offered_other == "Herisson perdrix et biche"
replace bushmeat_maquis = 1 if meats_offered_other == "Hèrison, rat"
replace bushmeat_maquis = 1 if meats_offered_other == "Parfois la viande de brousse selon la disponibilité sur le marché"
replace bushmeat_maquis = 1 if meats_offered_other == "Perdrix"
replace bushmeat_maquis = 1 if meats_offered_other == "Quelque rare fois de la viande de brousses"
replace bushmeat_maquis = 1 if meats_offered_other == "Quelque fois la viande brousse"
replace bushmeat_maquis = 1 if meats_offered_other == "Rat et biche"
replace bushmeat_maquis = 1 if meats_offered_other == "Rat et herisson"
replace bushmeat_maquis = 1 if meats_offered_other == "Syvestre, escargot"
replace bushmeat_maquis = 1 if meats_offered_other == "Toute sorte de viandes de brousse dont elle a accès"
replace bushmeat_maquis = 1 if meats_offered_other == "Viande de brousse sur commande donc pas régulier mais elle le fait quand même"
replace bushmeat_maquis = 1 if meats_offered_other == "erisson"

lab val bushmeat_maquis yes_no
tab bushmeat_maquis

*construct continous variable out of share bushmeat and daily sales (customers)
* 2026-10-16: moved to just before the final save (after the poster-run survey
* is appended at step 5), so it covers all attendees. Built here it was missing
* for respondents of the second survey form (non-missing for 18 of 57 attendees).

*WTA synchronization: randomized at respondent, each respondent only received one contract length
egen wta_stop_bushmeat = rowmax(wta_contract2 wta_contract4 wta_contract8)
egen wta_certainty = rowmax(wta_certainty2 wta_certainty4 wta_certainty8)

drop wta_contract2 wta_contract4 wta_contract8 wta_certainty2 wta_certainty4 wta_certainty8



*drop all variables that have only missing values
missings dropvars, force

drop _id _uuid _submission_time _status _submitted_by __version__

*bushmeat and interest in project
gen bushmeat_interest = bushmeat_maquis*willingness_participate

gen bushmeat_willing = 0 if bushmeat_maquis==0
replace bushmeat_willing = 1 if bushmeat_maquis==1 & willingness_participate==0
replace bushmeat_willing = 2 if bushmeat_maquis==1 & willingness_participate==1
lab def willie 0 "None bushmeat maquis" 1 "Bushmeat maquis, no interest" 2"Interested bushmeat maquis", replace
lab val bushmeat_willing willie

*enumerator labels
lab def enumie 1 "22: Fernandes Koula" 2 "23:Sandrine Kouao" 3 "24: Aya Judicaelle Koffi" 4 "26: Danielle Konan" 5 "29:Martin Krano" 6 "30: Youl Koukou" 9 "35: Essey Aristide" 10 "38: Paul Akoi" 11 "39: Philippe Kouame" 12 "40: Christian Nene", replace
lab val enumerator enumie

*bushmeat profit share
tab share_bushmeat2, gen(bushmeat_profit_share)
lab var bushmeat_profit_share1 "None (0%)"
lab var bushmeat_profit_share2 "Very little (1-20%)"
lab var bushmeat_profit_share3 "Some (21-40%)"
lab var bushmeat_profit_share4 "About half (41-50%)"
lab var bushmeat_profit_share5 "Most (61-80%)"
lab var bushmeat_profit_share6 "Almost all (81-100%)"

*Consequences STOP bushmeat for limited time
lab var consequences_stop_bushmeat1 "Customer loss"
lab var consequences_stop_bushmeat2 "Difficult to substitute"
lab var consequences_stop_bushmeat3 "Lower profits"
lab var consequences_stop_bushmeat4 "Issues with suppliers"
lab var consequences_stop_bushmeat5 "Reputation concern"
lab var consequences_stop_bushmeat6 "Customer disapproval"
lab var consequences_stop_bushmeat66 "Other"

*WTA
lab def contract 1 "2-weeks" 2 "4-weeks" 3 "8-weeks", replace
lab val contract_length contract
replace wta_stop_bushmeat=. if wta_stop_bushmeat==0
lab def wta_amount  1 "<15,000 CFA" 2 "15,000 CFA-25,000 CFA" 3 "25,000 CFA-35,000 CFA" 4 "35,000 CFA-45,000 CFA" 5 "45,000 CFA-55,000 CFA" 6 "55,000 CFA-65,000 CFA" 7 ">65,000 CFA" 8 "not at any price", replace
lab val wta_stop_bushmeat wta_amount
tab wta_stop_bushmeat if bushmeat_maquis==1

replace wta_certainty=. if wta_certainty==1


*Beliefs biodiversity
alpha opinion_biodiversity opinion_biodiversity2 opinion_zoonoses opinion_zoonoses2, gen(bio_zoonoses_index)
lab var opinion_biodiversity "Bushmeat threatens wildlife"
lab var opinion_biodiversity2 "Species extinction risk"
lab var opinion_zoonoses "Disease transmission risk"
lab var opinion_zoonoses2 "Bushmeat increases outbreaks"


drop surname name phonenumber
gen surname = surname_you + surname_you_001
gen name = name_you + name_you_001
gen phone_number = phone_number_you + phone_number_you_001
drop phone_number_you phone_number_you_001 surname_you name_you surname_you_001 name_you_001
gen contact_name = surname + " " + name

tostring phone_number , replace


sort maquis_id

save "$working_ANALYSIS\processed\2025_base_step3.dta", replace



*-----------------------------------------------------------
* Step 3: Add baseline surveys conducted after financial trainings
*-----------------------------------------------------------
*some additional maquis owners were mobilized via focus groups or word of mouths  by commited ownners. These did the baseline survey only after the financial training when they received the informational poster for the intervention.
clear all
** Import dataset and automatically label dataset from survey xls form using kobo2stata
kobo2stata using "$DATA_RAW/civ/field_study_yopougon_2025_poster_runs/kobo_download_15_05.xlsx", xlsform("$DATA_RAW/civ/field_study_yopougon_2025_poster_runs/2025_baseline_youpogon_short.xlsx") surveylabel("label::English") choiceslabel("label::English(en)") dropnotes
*creates seperate .dta files in long-format for each repeat group question that need to be combined ("merged") with the main dataset

use "$DATA_RAW/civ/field_study_yopougon_2025_poster_runs/kobo_download_15_05-Survey_Maquis Owners.dta", clear

gen consent=1  // all signed the contract already, thus we did not ask for the consent again
gen bushmeat_maquis=1 if share_bushmeat1> 0 // do they sell at least some bushmeat regularly?
replace bushmeat_maquis=. if share_bushmeat1==.


*unique maquis id
rename _index id
sort id
lab var id "unique respondent id" 
order id, b(start)

gen maquis_id_new = maquis_id
sort maquis_previous id


*** Correct mistakes by assistants

*wrong name
* removed: a hand correction of one restaurant name (no result uses names; public code holds no names)

*wrong poster_id
replace poster_id=28 if id==405

*drop 4 maquis where no baseline was conducted despite the fact we did not do it yet, these were revisited again
drop if maquis_id==612 | maquis_id==595 |  maquis_id==599 | maquis_id==636 | maquis_id==593 |  maquis_id==632 | maquis_id==634

*generate identifier for 3 maquis that Christian (enumerator 40) interviewed even though they did not participate in the accounting training
replace poster_id=. if id==406
replace poster_id=. if id==428
replace poster_id=. if id==437
gen no_accounting_training = 0
replace no_accounting_training = 1 if id==406
replace no_accounting_training = 1 if id==428
replace no_accounting_training = 1 if id==437

*give them a unique maquis_id anyway (above 700)
replace maquis_id=700 if id==406
replace maquis_id=701 if id==428
replace maquis_id=702 if id==437
sort poster_id

*contact name
gen contact_name = surname + " " + name 


save "$working_ANALYSIS\processed\2025_base_step4.dta", replace


*-------------------------------------------------------------------------
* Step 4: Merge created maquis_id's from repascan excel file 
*-------------------------------------------------------------------------
import excel "$DATA_RAW/civ/field_study_yopougon_2025_accounting/maquis_repascan_upload.xlsx", sheet("Survey_Maquis Owners") firstrow clear


destring poster_id, replace
drop if poster_id==.

merge 1:m poster_id using "$working_ANALYSIS\processed\2025_base_step4.dta"
tab _merge
*looks good, onyl those 3 who did not participate in the accounting training are not matched
drop _merge

tostring reason_complete phone_number_updated phone_number_mm, replace

*get rid of aux maquis_id
drop maquis_id_new
save "$working_ANALYSIS\processed\2025_base_step5.dta", replace


*----------------------------------------------------------------------------------------
* Step 5: Append newly interviewed maquis in poster-runs to baseline data set (n=42)
*----------------------------------------------------------------------------------------
use "$working_ANALYSIS\processed\2025_base_step5.dta" , clear
drop if maquis_previous==1
append using  "$working_ANALYSIS\processed\2025_base_step3.dta", 

*looks good
tostring phone_number_updated phone_number_mm, replace

sort poster_id maquis_id


sort poster_id  
order maquis_id poster_id enumerator maquis_name contact_name mobile_money latitude longitude

save "$working_ANALYSIS\processed\2025_base_step6.dta", replace

*----------------------------------------------------------------------------------------
* Step 6: Merge post-id's for those already interviewed to baseline data set (n=17)
*----------------------------------------------------------------------------------------
use "$working_ANALYSIS\processed\2025_base_step5.dta" , clear

drop if maquis_previous==0
keep maquis_id poster_id latitude longitude

save "$working_ANALYSIS\processed\2025_base_step7.dta", replace

use  "$working_ANALYSIS\processed\2025_base_step6.dta", clear

merge 1:1 maquis_id using  "$working_ANALYSIS\processed\2025_base_step7.dta", 
tab _merge
*looks good
drop _merge
sort poster_id maquis_id


order maquis_id poster_id enumerator maquis_name contact_name mobile_money latitude longitude

save "$working_ANALYSIS\processed\2025_base_step8.dta", replace


*----------------------------------------------------------------------------------------
* Step 7: Merge information from financial traininings on treatment offered and takeup
*----------------------------------------------------------------------------------------
import excel "$DATA_RAW/civ/field_study_yopougon_2025_accounting/contract_takeup.xlsx", sheet("Sheet1") firstrow clear
keep maquis_id participate_ft FT_id contract_offered contract_type contract_accepted started_project finished_project notes
drop if maquis_id==.
keep if contract_offered==1

* Deviation (IS 2026-11-25; decisions.md): the coordinators' note for 628 says she was offered the
* poster + compensation contract, refused it, and was then given the poster contract; she withdrew
* before data collection. Offer-level analyses (take-up, ITT, bounds, sample flow) count her in
* the arm she was randomized to. contract_type_recorded keeps the sheet's value.
gen byte contract_type_recorded = contract_type
replace contract_type = 1 if maquis_id == 628
assert contract_type_recorded == 0 if maquis_id == 628
count if contract_type == 1
assert r(N) == 37

* Definition change (IS 2026-12-07; decisions.md, reverses the 2026-11-25 rule): a contract counts
* as started only if the owner handed in accounting records. 593 (poster + compensation, closed in
* week 1) and 617 (poster, "did not provide any data") are recorded as started in the coordinators'
* sheet but handed in no records; they now count with the 12 owners who withdrew before data
* collection. started_project_recorded keeps the sheet's value. The record set is checked against
* the accounting panel in 01_6_clean_accounting_data2.do (54 restaurants with records).
gen byte started_project_recorded = started_project
replace started_project = 0 if inlist(maquis_id, 593, 617)
assert started_project_recorded == 1 if inlist(maquis_id, 593, 617)
count if started_project == 1 & contract_type == 1
assert r(N) == 32
count if started_project == 1 & contract_type == 0
assert r(N) == 22

save "$working_ANALYSIS\processed\ft_aux.dta", replace

use "$working_ANALYSIS\processed\2025_base_step8.dta", clear


merge 1:1 maquis_id using  "$working_ANALYSIS\processed\ft_aux.dta"
tab _merge
* 376 that did not come to the financial trainings (either not invited as they did not sell bushmeat or they did not come)
* 57 did the survey and financial training
* 11 that participated in the financial trianing but then did not do the baseline survey and dropped out of the project ...

sort maquis_id 
drop _merge


*GENERATE ADDITIONAL VARIABLES
gen treatment = "."
replace treatment = "Pas de viande de brousse" if contract_offered == 1 & contract_accepted == 1 & contract_type==1
replace treatment = "Affiche" if contract_offered == 1 & contract_accepted == 1 &  contract_type==0
order maquis_id poster_id enumerator maquis_name treatment contact_name  mobile_money latitude longitude 

sort maquis_id

replace latitude = _gps_coord_latitude if latitude == .
replace longitude = _gps_coord_longitude if longitude == .

drop _gps_coord_latitude _gps_coord_longitude _gps_coord_altitude _gps_coord_precision

gen intervention = .
replace intervention = 0 if treatment=="Affiche"
replace intervention = 1 if treatment=="Pas de viande de brousse"
lab def intie 0 "Poster" 1 "Stop bushmeat", replace
lab val intervention intie

replace bushmeat_maquis= 1 if intervention==0 | intervention==1


gen participation = 0 if intervention == .
replace participation = 1 if intervention == 0
replace participation = 2 if intervention == 1

lab def party 0 "Only survey" 1 "Poster" 2 "Stop Bushmeat", replace
lab val participation party

*construct continous variable out of share bushmeat and daily sales (customers)
* (moved here 2026-10-16, after all survey forms are appended and merged)
cap drop avg_daily_customers avg_daily_busmeat_sales
egen avg_daily_customers = rowmean(customers_weekday customers_weekend)
gen avg_daily_busmeat_sales = avg_daily_customers*(share_bushmeat1/10)
count if !missing(avg_daily_busmeat_sales)
di "avg_daily_busmeat_sales non-missing: " r(N)
count if !missing(avg_daily_busmeat_sales) & !missing(intervention)
di "avg_daily_busmeat_sales non-missing among attendees: " r(N)

gen wave = "baseline"

missings report
*drop variables with all missing values
missings dropvars, force
save "$working_ANALYSIS\processed\2025_baseline_rdy.dta", replace




**EOF