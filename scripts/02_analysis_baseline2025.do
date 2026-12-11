clear all
use "$working_ANALYSIS\processed\2025_baseline_rdy.dta"


**export list of potential maquis to participate (field-team contact list: names, phones, GPS).
* Skipped in the public replication run (2026-12-10): the public data contain none of these fields,
* and the list is an operational file, not a result.
if "$PUBLIC" != "1" {
drop if bushmeat_maquis!=1
keep maquis_id maquis_name contact_name phone_number latitude longitude
gen participate_ft=.
gen contract_offered = .
gen contract_accepted = .

order maquis_id maquis_name contact_name phone_number participate_ft contract_offered contract_accepted latitude longitude
sort maquis_id

export excel "$working_ANALYSIS\processed\maquis_list.xlsx", firstrow(variables) replace
}


***
clear all
use "$working_ANALYSIS\processed\2025_baseline_rdy.dta"

***
tab consent
*96% gave consent, only 17 refused to take part in the survey
*Main reasons: 4x Lack of time, 6x distrust, 1x fear of negative impact, 3 privacy/anonymity concerns, 13x other (absent, restaurant does not sell food within the scope of the project, complete refusal, ..)

drop if consent==0


*how many maquis sold bushmeat in the last 14 days?
tab bushmeat_maquis
*119 out of 374 maquis sold bushmeat (32%)

*assistants statistics
catplot enumerator  , asyvars vertical title("Assistants: Surveys conducted") bargap(20) blabel(bar, format(%9.0f)  pos(center))  l1title("")  b1title("frequency") legend(rows(2) pos(6) ring(1))  ytitle("")
gr save  "$working_ANALYSIS\results\_legacy_stata\assistant_numbers.gph", replace
gr export "$working_ANALYSIS\results\_legacy_stata\assistant_numbers.png", replace


*descriptives by maquis type
global characteristics opening_days serving1 serving2 serving3 serving4 workers_paid workers_unpaid  tables chairs customers_weekday customers_weekend total_customers regulars 


iebaltab $characteristics, grpvar(bushmeat_maquis)  rowvarlabels format(%9.2f) savexlsx("$working_ANALYSIS\results\tables\maquis_characteristics") replace 


*Bushmeat dependence
global bushmeat bushmeat_frequency_14 share_bushmeat1 bushmeat_profit_share1 bushmeat_profit_share2 bushmeat_profit_share3 bushmeat_profit_share4 importance_bushmeat empirical_expectations


**# Bookmark #1
sum $bushmeat
estpost tabstat $bushmeat , by(bushmeat_maquis) statistics(count mean sd) columns(statistics)
esttab . using "$working_ANALYSIS/results/tables/bushmeat_dependence.rtf", cells("count(fmt(%9.0fc)) mean(fmt(%9.2fc)) sd(fmt(%9.2fc))") compress not nostar unstack  nonumber nonote replace

** Daily profit
catplot daily_profit, over(bushmeat_maquis) percent(bushmeat_maquis) stack asyvar  title("Average daily profit") bargap(20) blabel(bar, format(%9.0f)  pos(center))  l1title("")  b1title("frequency") legend(rows(2) pos(6) ring(1))  ytitle("")
gr save  "$working_ANALYSIS\results\_legacy_stata\daily_profit.gph", replace
gr export "$working_ANALYSIS\results\_legacy_stata\daily_profit.png", replace

*daily profit, bushmeat share
catplot share_bushmeat2, over(bushmeat_maquis) percent(bushmeat_maquis) stack asyvar  title("How much from bushmeat?") bargap(20) blabel(bar, format(%9.0f)  pos(center))  l1title("")  b1title("frequency") legend(rows(2) pos(6) ring(1))  ytitle("")
gr save  "$working_ANALYSIS\results\_legacy_stata\share_bushmeat_profit.gph", replace
gr export "$working_ANALYSIS\results\_legacy_stata\share_bushmeat_profit.png", replace

*share bushmeat
cibar share_bushmeat1, over1(bushmeat_maquis) bargap(10) gap(30) barlabel(on) blpos(11) blgap(0.01) blfmt(%9.2f) blsize(6pt) graphopts(title(Out of 10 dishes sold how many bushmeat?) xsize(4) ysize(3) yla(0(2)10,  nogrid) xla(,nogrid) legend(ring(1) pos(6) rows(1) size(6pt))  ytitle(Mean Bushmeat, size(6pt)) xtitle(, size(6pt))) ciopts(lpattern(dash) lcolor(black))
gr save "$working_ANALYSIS/results/_legacy_stata/share_bushmeat10.gph", replace
gr export "$working_ANALYSIS/results/_legacy_stata/share_bushmeat10.png", replace width(4000)


*perceived importance of bushmeat for business
cibar importance_bushmeat, over1(bushmeat_maquis) bargap(10) gap(30) barlabel(on) blpos(11) blgap(0.01) blfmt(%9.2f) blsize(6pt) graphopts(title(Perceived bushmeat importance) xsize(4) ysize(3) yla(0(2)10,  nogrid) xla(,nogrid) legend(ring(1) pos(6) rows(1) size(6pt))  ytitle(Mean Importance, size(6pt)) xtitle(, size(6pt))) ciopts(lpattern(dash) lcolor(black))
gr save "$working_ANALYSIS/results/_legacy_stata/bushmeat_importance.gph", replace
gr export "$working_ANALYSIS/results/_legacy_stata/bushmeat_importance.png", replace width(4000)

*Empirical expectations bushmeat selling by maquis
cibar empirical_expectations, over1(bushmeat_maquis) bargap(10) gap(30) barlabel(on) blpos(11) blgap(0.01) blfmt(%9.2f) blsize(6pt) graphopts(title(Out of 10 maquis in this area how many sell bushmeat?) xsize(4) ysize(3) yla(0(2)10,  nogrid) xla(,nogrid) legend(ring(1) pos(6) rows(1) size(6pt))  ytitle(Mean Maquis, size(6pt)) xtitle(, size(6pt))) ciopts(lpattern(dash) lcolor(black))
gr save "$working_ANALYSIS/results/_legacy_stata/ee_bushmeat_maquis.gph", replace
gr export "$working_ANALYSIS/results/_legacy_stata/ee_bushmeat_maquis.png", replace width(4000)



spider consequences_stop_bushmeat1 consequences_stop_bushmeat2 consequences_stop_bushmeat3 consequences_stop_bushmeat4 consequences_stop_bushmeat5 consequences_stop_bushmeat6 consequences_stop_bushmeat66,  over(contract_length) title("Consequences stop bushmeat") alpha(10) msym(none)  ra(0(0.2)1) glabsize(3)  slabsize(3) glabcolor(gs8) rot(30) format(%6.1f) smooth(0.5) gc(eltblue) gw(0.05) sc(eltblue) sw(0.3) displacelab(20) displacespike(10) legsize(3) leg(region(fcolor(none))) 
gr save  "$working_ANALYSIS\results\_legacy_stata\consequences_stop_bushmeat.gph", replace
gr export "$working_ANALYSIS/results/_legacy_stata/consequences_stop_bushmeat.png", replace width(4000)

*Belief keep customer base
cibar consequences_customers, over1(bushmeat_maquis) bargap(10) gap(30) barlabel(on) blpos(11) blgap(0.01) blfmt(%9.2f) blsize(6pt) graphopts(title(Belief: Maintain your current customer base without bushmeat?) xsize(4) ysize(3) yla(1(1)5,  nogrid) xla(,nogrid) legend(ring(1) pos(6) rows(1) size(6pt))  ytitle(Mean, size(6pt)) xtitle(, size(6pt))) ciopts(lpattern(dash) lcolor(black))
gr save "$working_ANALYSIS/results/_legacy_stata/belief_customers_stop.gph", replace
gr export "$working_ANALYSIS/results/_legacy_stata/belief_customers_stop.png", replace width(4000)


*Main consequence poster
catplot poster_concern, over(bushmeat_maquis) percent(bushmeat_maquis) stack asyvar  title("Main concerns Poster") bargap(20) blabel(bar, format(%9.0f)  pos(center))  l1title("")  b1title("frequency") legend(rows(2) pos(6) ring(1))  ytitle("")
gr save  "$working_ANALYSIS\results\_legacy_stata\concern_poster.gph", replace
gr export "$working_ANALYSIS\results\_legacy_stata\concern_poster.png", replace


*WTA: STOP SELLING DIFFERENT CONTRACT LENGTH
catplot wta_stop_bushmeat if bushmeat_maquis==1, over(contract_length) percent(contract_length) stack asyvar    title("Weekly WTA: Stop selling bushmeat") bargap(20) blabel(bar, format(%9.0f)  pos(center))  l1title("")  b1title("frequency") legend(rows(2) pos(6) ring(1))  ytitle("")
gr save  "$working_ANALYSIS\results\_legacy_stata\wta_stop.gph", replace
gr export "$working_ANALYSIS\results\_legacy_stata\wta_stop.png", replace

*Certainty: STOP
cibar wta_certainty if bushmeat_maquis==1, over1(contract_length) bargap(10) gap(30) barlabel(on) blpos(11) blgap(0.01) blfmt(%9.2f) blsize(6pt) graphopts(title(WTA Stop: Certainty) xsize(4) ysize(3) yla(1(1)5,  nogrid) xla(,nogrid) legend(ring(1) pos(6) rows(1) size(6pt))  ytitle(Mean Certainty, size(6pt)) xtitle(, size(6pt))) ciopts(lpattern(dash) lcolor(black))
gr save "$working_ANALYSIS/results/_legacy_stata/certainty_wta_stop.gph", replace
gr export "$working_ANALYSIS/results/_legacy_stata/certainty_wta_stop.png", replace width(4000)

*WTA: POSTER
catplot wta_poster if bushmeat_maquis==1, over(contract_length) stack asyvar percent(contract_length)   title("One-time WTA: Poster") bargap(20) blabel(bar, format(%9.0f)  pos(center))  l1title("")  b1title("frequency") legend(rows(2) pos(6) ring(1))  ytitle("")
gr save  "$working_ANALYSIS\results\_legacy_stata\wta_poster.gph", replace
gr export "$working_ANALYSIS\results\_legacy_stata\wta_poster.png", replace

*CERTAINTY: POSTER
cibar wta_poster_certainty if bushmeat_maquis==1, over1(contract_length)  bargap(10) gap(30) barlabel(on) blpos(11) blgap(0.01) blfmt(%9.2f) blsize(6pt) graphopts(title(WTA Poster: Certainty) xsize(4) ysize(3) yla(1(1)5,  nogrid) xla(,nogrid) legend(ring(1) pos(6) rows(1) size(6pt))  ytitle(Mean Certainty, size(6pt)) xtitle(, size(6pt))) ciopts(lpattern(dash) lcolor(black))
gr save "$working_ANALYSIS/results/_legacy_stata/certainty_wta_poster.gph", replace
gr export "$working_ANALYSIS/results/_legacy_stata/certainty_wta_poster.png", replace width(4000)

*Opinion biodiversity / zonooses
spider opinion_biodiversity opinion_biodiversity2 opinion_zoonoses opinion_zoonoses2,  over(bushmeat_maquis) title("Opinion: Biodiversity & Zoonoses") alpha(10) msym(none)  ra(1(1)5) glabsize(3)  slabsize(3) glabcolor(gs8) rot(30) format(%6.0f) smooth(0.5) gc(eltblue) gw(0.05) sc(eltblue) sw(0.3) displacelab(20) displacespike(10) legsize(3) leg(region(fcolor(none))) 
gr save  "$working_ANALYSIS\results\_legacy_stata\opinion_bio_zoonoses.gph", replace
gr export "$working_ANALYSIS/results/_legacy_stata/opinion_bio_zoonoses.png", replace width(4000)


*Interest in our project
cibar willingness_participate, over1(bushmeat_maquis) bargap(10) gap(30) barlabel(on) blpos(11) blgap(0.01) blfmt(%9.2f) blsize(6pt) graphopts(title(Interest participating in our project) xsize(4) ysize(3) yla(0(0.2)1,  nogrid) xla(,nogrid) legend(ring(1) pos(6) rows(1) size(6pt))  ytitle(Mean, size(6pt)) xtitle(, size(6pt))) ciopts(lpattern(dash) lcolor(black))
gr save "$working_ANALYSIS/results/_legacy_stata/project_interest.gph", replace
gr export "$working_ANALYSIS/results/_legacy_stata/project_interest.png", replace width(4000)


** enumerator effectiveness
cap drop bushmeat_interest
gen bushmeat_interest = bushmeat_maquis*willingness_participate

cibar bushmeat_interest if maquis_previous==0 & bushmeat_maquis==1 &  inrange(today, mdy(2,17,2025), mdy(2,20,2025)), over1(enumerator) bargap(10) gap(30) barlabel(on) blpos(12) blgap(0.01) blfmt(%9.2f) blsize(6pt) graphopts(title(Bushmeat & Interest over Assistants) xsize(4) ysize(3) yla(0(0.2)1,  nogrid) xla(,nogrid) legend(ring(1) pos(6) rows(4) size(6pt))  ytitle(Mean, size(6pt)) xtitle(, size(6pt))) ciopts(lpattern(dash) lcolor(none))
gr save "$working_ANALYSIS/results/_legacy_stata/enumerator_efficiency_interest.gph", replace
gr export "$working_ANALYSIS/results/_legacy_stata/enumerator_efficiency_interest.png", replace width(4000)

cibar bushmeat_maquis if maquis_previous==0 &  inrange(today, mdy(2,17,2025), mdy(2,20,2025)), over1(enumerator) bargap(10) gap(30) barlabel(on) blpos(12) blgap(0.01) blfmt(%9.2f) blsize(6pt) graphopts(title(New maquis: share bushmeat) xsize(4) ysize(3) yla(0(0.2)1,  nogrid) xla(,nogrid) legend(ring(1) pos(6) rows(4) size(6pt))  ytitle(Mean, size(6pt)) xtitle(, size(6pt))) ciopts(lpattern(dash) lcolor(none))
gr save "$working_ANALYSIS/results/_legacy_stata/enumerator_efficiency_bushmeat.gph", replace
gr export "$working_ANALYSIS/results/_legacy_stata/enumerator_efficiency_bushmeat.png", replace width(4000)

*Maquis selling bushmeat and willing to participate in project
cap drop bushmeat_willing
gen bushmeat_willing = 0 if bushmeat_maquis==0
replace bushmeat_willing = 1 if bushmeat_maquis==1 & willingness_participate==0
replace bushmeat_willing = 2 if bushmeat_maquis==1 & willingness_participate==1
lab def willie 0 "None bushmeat maquis" 1 "Bushmeat maquis, no interest" 2"Interested bushmeat maquis", replace
lab val bushmeat_willing willie
catplot bushmeat_willing, asyvar title("Sample size: 21.02.2025 (n=374)") bargap(20) blabel(bar, format(%9.0f)  pos(center))  l1title("")  b1title("frequency") legend(rows(2) pos(6) ring(1))  ytitle("")
gr save "$working_ANALYSIS/results/_legacy_stata/projected_sample_size.gph", replace
gr export "$working_ANALYSIS/results/_legacy_stata/projeted_sample_size.png", replace width(4000)




**EOF
