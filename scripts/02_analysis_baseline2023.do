clear all
use "$working_ANALYSIS\processed\baseline_rdy.dta"

tab consent
*43 out of 246 maquis owners refused to participate (17.5%)
* main reasons were combinations of distrust, privacy/anonymity conserns and fear of negative impact

drop if consent==0

*how many maquis sold bushmeat in the last 7 days?
tab bushmeat_maquis
*108 out of 203 maquis sold bushmeat (53.2%)

*descriptives by maquis type
tab accounting, gen(acc_)

global characteristics opening_days serving1 serving2 serving3 serving4 workers_paid workers_unpaid  tables chairs customers_weekday customers_weekend total_customers regulars organization acc_1 acc_2 acc_3 acc_4 acc_5 budge accounting_interest


iebaltab $characteristics, grpvar(bushmeat_maquis) onerow rowvarlabels format(%9.2f) savexlsx("$working_ANALYSIS\results\tables\descriptives_by_type") replace 

global dishes dishes1 dishes2 dishes3 dishes4 dishes5 dish_other1 dish_other2 dish_other3 
replace dish_other1 = 0 if dish_other1==.
replace dish_other2 = 0 if dish_other2==.
replace dish_other3 = 0 if dish_other3==.

sum agouti_days biche_days beef_days fish_days chicken_days 
preserve
rename agouti_days meat1
rename biche_days meat2
rename beef_days meat3
rename fish_days meat4
rename chicken_days meat5

reshape long meat, i(id) j(meat_type)
lab def meatie 1 "Agouti n=104" 2 "Biche n=93" 3 "Beef n=177" 4 "Fish n=195" 5 "Chicken n=138", replace
lab val meat_type meatie
bys meat_type: sum meat
cibar meat,  over1(meat_type) bargap(10) barlabel(on) blsize(8pt) blfmt(%9.2f) blpos(11) graphopts(legend(ring (1) pos(6) rows(1))  yla(2(1)7) xla() title("Availaility of dishes") ytitle("Days")) ciopts(lcolor(gs3) lpattern(dash))   
gr save  "$working_ANALYSIS\results\_legacy_stata\figure1.gph", replace
gr export "$working_ANALYSIS\results\_legacy_stata\figure1.png", width(2100) replace   // was .tif (2026-11-25): .tif export blocked batch runs
restore
catplot farmed_agouti,  asyvar  vertical percent  yla(10 "10%" 20 "20%" 30 "30%" 40 "40%" 50 "50%" 60 "60%" 70 "70%" 80 "80%")  title("What do you know about farmed agouti?") bargap(20) blabel(bar, format(%9.0f)  pos(top))  l1title("")  b1title("") legend(rows(1) pos(6) ring(1))  ytitle("")
gr save  "$working_ANALYSIS\results\_legacy_stata\figure2.gph", replace
gr export "$working_ANALYSIS\results\_legacy_stata\figure2.png", width(2100) replace

sum supply1 supply2 supply3 supply4 supply5
iebaltab $dishes, grpvar(bushmeat_maquis) onerow rowvarlabels format(%9.2f) savexlsx("$working_ANALYSIS\results\tables\dishes_by_tpye") replace
 

alpha openness1 openness2 openness3 openness4 openness5, gen(openness_to_change)
global attitudes openness_to_change general_risk importance_bushmeat willingness_participate

sum motivation_bushmeat1 motivation_bushmeat2 motivation_bushmeat3 motivation_bushmeat4 motivation_bushmeat5

preserve
drop motivation_bushmeat
reshape long motivation_bushmeat, i(id) j(motive)
lab def moti 1 "High profit margin" 2 " Diversifaction of menu" 3 "Cultural service" 4 "High in demand" 5 "Other", replace
lab val motive moti
cibar motivation_bushmeat,  over1(motive) bargap(10) barlabel(on) blsize(8pt) blfmt(%9.2f) blpos(11) graphopts(legend(ring (1) pos(6) rows(1))  yla(0(0.2)1) xla() title("") ytitle("mean")) ciopts(lcolor(gs3) lpattern(dash))   
gr save  "$working_ANALYSIS\results\_legacy_stata\figure3.gph", replace
gr export "$working_ANALYSIS\results\_legacy_stata\figure3.png", width(2100) replace
restore

sum importance_bushmeat if bushmeat_maquis==1, detail
replace importance_bushmeat = 7 if importance_bushmeat==.
iebaltab $attitudes, grpvar(bushmeat_maquis) onerow rowvarlabels format(%9.2f) savexlsx("$working_ANALYSIS\results\tables\attitudes_by_tpye") replace 

global unique uniqueness1 uniqueness2 uniqueness3 uniqueness4 uniqueness5 uniqueness6 uniqueness7 uniqueness8

iebaltab $unique, grpvar(bushmeat_maquis) onerow rowvarlabels format(%9.2f) savexlsx("$working_ANALYSIS\results\tables\uniqueness_by_type") replace 
