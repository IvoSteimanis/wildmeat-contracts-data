use "$working_ANALYSIS\processed\2025_field_study_surveys_anon.dta", clear



*------------------------------------
* (1) Contract Take-up
*------------------------------------	  
*Determinants of participation, i.e. selection into (1) study, i.e. participating in accounting workshops (2) treatment and control

bys wave2: tab consent
*17 out of 427 maquis owners refused to participate (3.8%) at baseline
*25 out of 77 maquis owners refused to participate (24.5%) at endline

*reasons for not participating?
sum reason_no_consent1 reason_no_consent2 reason_no_consent3 reason_no_consent4 reason_no_consent5 if consent==0
* (2026-12-10) removed: tab reason_no_consent_other printed free-text answers into the log; no result used it
* main reasons were combinations of lack of time (not available, restuarant does not exist anymore), distrust, privacy/anonymity conserns and fear of negative impact
drop if consent == 0


**move information from baseline to endline
sort maquis_id wave2
xtset maquis_id wave2
duplicates report maquis_id wave2
duplicates list maquis_id wave2




*Contract takeup
tab participation if wave2==1				   


ttest started_project, by(participation)
prtest started_project if participation > 0, by(participation)

probit started_project participation, robust
margins, dydx(*)
*contract takeup significnatly lower by 17pp in Control compared to Treatment (t65=-1.95, p=0.06) 



*------------------------------------
* (2) Selective participation?
*------------------------------------	  
global characteristics female maquis_age1 maquis_age2 maquis_age3 maquis_age4 opening_days workers avg_daily_customers daily_profit1 daily_profit2 daily_profit3 daily_profit4 daily_profit5 avg_daily_busmeat_sales importance_bushmeat empirical_expectations zoonosis_risk bio_risk_bushmeat

* Presentation labels for exported tables (manuscript terminology: wild meat)
label define bm_grp_lbl 0 "Non wild meat vendor" 1 "Wild meat vendor", replace
label values bushmeat_maquis bm_grp_lbl
lab var avg_daily_busmeat_sales "Daily wild meat sales (dishes)"
lab var importance_bushmeat "Importance of wild meat (0 to 10)"
lab var empirical_expectations "Belief: % of others selling wild meat"
lab var zoonosis_risk "Wild meat creates zoonotic risk (1 to 5)"
lab var bio_risk_bushmeat "Wild meat threatens wildlife (1 to 5)"

cap drop participants
gen participants = 0 if participation == 0 & bushmeat_maquis==1
replace participants = 1 if participation > 0 & bushmeat_maquis==1
tab participation participants

*(0) Difference between non-bushmeat and bushmeat selling maquis at baseline
iebaltab  $characteristics if wave2==1, groupvar(bushmeat_maquis) format(%9.2f) rowvarlabels savexlsx("$working_ANALYSIS/results/tables/difference_bushmeat_non_bushmeat_maquis.xlsx") replace

*TEX twin for manuscript inclusion (Table S1)
iebaltab  $characteristics if wave2==1, groupvar(bushmeat_maquis) format(%9.2f) rowvarlabels nonote starlevels(0.05 0.01 0.001) savetex("$working_ANALYSIS/results/tables/difference_bushmeat_non_bushmeat_maquis.tex") replace

tabstat $characteristics, by(bushmeat_maquis)  statistics(count mean sd min max) columns(statistics)
*(1) selection at baseline into participation and between Control and Treatment
iebaltab  $characteristics if bushmeat_maquis==1 & wave2==1, groupvar(participation)  format(%9.2f) rowvarlabels savexlsx("$working_ANALYSIS/results/tables/participation_selection1.xlsx") replace

*TEX twin for manuscript inclusion (Table S2)
if "$LAB_T" == "" do "$working_ANALYSIS/scripts/00_labels.do"
local _pvl : value label participation
label define pa_lbl_disp 0 "$LAB_NP" 1 "$LAB_C" 2 "$LAB_T", replace
label values participation pa_lbl_disp
iebaltab  $characteristics if bushmeat_maquis==1 & wave2==1, groupvar(participation)  format(%9.2f) rowvarlabels nonote starlevels(0.05 0.01 0.001) savetex("$working_ANALYSIS/results/tables/participation_selection1.tex") replace
label values participation `_pvl'

*(2) selection at baseline into participation and between Control and Treatment (bushmeat maquis only)
iebaltab  $characteristics if wave2==1, groupvar(participants)  format(%9.2f) rowvarlabels savexlsx("$working_ANALYSIS/results/tables/participation_selection2.xlsx") replace

*-----------------------------------------------------------------
* Export selection contrasts for the R lead figure (fig_selection.R)
* Participants (accepted a contract) vs non-participants among the
* wild meat vendors at baseline. Per README contract:
* outcome, group, estimate, conf_low, conf_high, n
*-----------------------------------------------------------------
cap mkdir "$working_ANALYSIS/results/estimates"
tempname selc
postfile `selc' str48 outcome str20 group double(estimate conf_low conf_high n pvalue) ///
    using "$working_ANALYSIS/results/estimates/selection_contrasts.dta", replace

foreach spec in "avg_daily_busmeat_sales Wild meat dishes/day" "importance_bushmeat Importance of wild meat (0-10)" "avg_daily_customers Daily customers" "workers Number of workers" "opening_days Days open per week" "empirical_expectations Belief: % others selling" {
    local v : word 1 of `spec'
    local lab = subinstr("`spec'", "`v' ", "", 1)
    quietly reg `v' i.participants if bushmeat_maquis==1 & wave2==1, vce(hc3)
    * group means with 95% CI via margins
    quietly margins participants
    matrix M = r(table)
    post `selc' ("`lab'") ("Non-participants") (M[1,1]) (M[5,1]) (M[6,1]) (e(N)) (.)
    post `selc' ("`lab'") ("Participants") (M[1,2]) (M[5,2]) (M[6,2]) (e(N)) (.)
    * difference with robust CI and p
    local b = _b[1.participants]
    local se = _se[1.participants]
    local p = 2*ttail(e(df_r), abs(`b'/`se'))
    post `selc' ("`lab'") ("Difference") (`b') (`b'-invttail(e(df_r),0.025)*`se') (`b'+invttail(e(df_r),0.025)*`se') (e(N)) (`p')
    * standardized mean difference (outcome z-scored within the vendor sample)
    cap drop _zsel
    quietly egen _zsel = std(`v') if bushmeat_maquis==1 & wave2==1
    quietly reg _zsel i.participants if bushmeat_maquis==1 & wave2==1, vce(hc3)
    local bz = _b[1.participants]
    local sz = _se[1.participants]
    local pz = 2*ttail(e(df_r), abs(`bz'/`sz'))
    post `selc' ("`lab'") ("SMD") (`bz') (`bz'-invttail(e(df_r),0.025)*`sz') (`bz'+invttail(e(df_r),0.025)*`sz') (e(N)) (`pz')
    cap drop _zsel
}
postclose `selc'
preserve
use "$working_ANALYSIS/results/estimates/selection_contrasts.dta", clear
export delimited using "$working_ANALYSIS/results/estimates/selection_contrasts.csv", replace
restore

*Baseline: Concerns with intervention
tab poster_concern, gen(poster_concern)
* table labels (2026-10-28): -tab, gen()- numbers the dummies by sorted code, and "Other" carries the lowest code, so
* the position of a dummy says nothing about its category. Each dummy is matched to its category by the label text
* ("poster_concern==<label>") and renamed; all six categories must be found. The earlier list omitted
* "Concerned about authorities" and listed "Other" twice.
local cats "none upset negative space authorities other"
local txt_none        "None"
local txt_upset       "Might upset customers"
local txt_negative    "negative messages"
local txt_space       "Space constraints"
local txt_authorities "authorities"
local txt_other       "Other"
foreach v of varlist poster_concern? {
    local vl : variable label `v'
    foreach c of local cats {
        if strpos(`"`vl'"', "`txt_`c''") > 0 rename `v' pc_`c'
    }
}
foreach c of local cats {
    confirm variable pc_`c'
}
* 1-5 agreement scale in the 2025 baseline XLSForm (list 1_5: 1 strongly disagree ... 5 strongly agree)
* (Stata variable labels hold at most 80 characters)
lab var consequences_customers "Could keep current customers without wild meat (1-5, 5 = strongly agree)"
lab var pc_none        "No concern"
lab var pc_upset       "Might upset customers"
lab var pc_negative    "No negative messages wanted in own restaurant"
lab var pc_space       "Space constraints"
lab var pc_authorities "Concerned about authorities"
lab var pc_other       "Other"

global concerns consequences_customers consequences_stop_bushmeat1 consequences_stop_bushmeat2 consequences_stop_bushmeat3  consequences_stop_bushmeat4 consequences_stop_bushmeat5 consequences_stop_bushmeat6 consequences_stop_bushmeat66  pc_none pc_upset pc_negative pc_space pc_authorities pc_other

sum $concerns if bushmeat_maquis == 1
estpost tabstat $concerns if bushmeat_maquis == 1, statistics(count mean sd min max) columns(statistics)
esttab . using "$working_ANALYSIS/results/tables/concerns_intervention.rtf", cells("count(fmt(%9.0fc)) mean(fmt(%9.2fc)) sd(fmt(%9.2fc)) min(fmt(%9.0fc)) max(fmt(%9.0fc))") compress not nostar unstack  nonumber nonote replace label

*TEX twin for manuscript inclusion (Table S4)
esttab . using "$working_ANALYSIS/results/tables/concerns_intervention.tex", cells("count(fmt(%9.0fc)) mean(fmt(%9.2fc)) sd(fmt(%9.2fc)) min(fmt(%9.0fc)) max(fmt(%9.0fc))") compress not nostar unstack  nonumber nonote booktabs replace label ///
    refcat(consequences_stop_bushmeat1 "\textit{Concerns about stopping wild meat sales}" pc_none "\textit{Concerns about displaying the poster}", nolabel)


*WTA MEASURES
*from accounting data we know average daily profits in the 8 weeks have been: mean=19915 (SD=27539), median = 13750
*WTA: STOP SELLING DIFFERENT CONTRACT LENGTH
tab wta_stop_bushmeat if bushmeat_maquis==1

*WTA: POSTER
tab wta_poster if bushmeat_maquis==1
// [figure removed] WTA distribution bars are now produced by scripts/r/fig_wta_bins.R (SI Fig S1); the tab commands above retain the underlying distributions.

*actual one-time poster payment = 35,000 CFA
*Weekly payment stop selling bushmeat = 50,000 CFA
sum wta_certainty wta_poster_certainty if bushmeat_maquis==1, d
* median certainty regarding the WTA they stated (hypothetical) is 4 out of 5 for both, mean stop selling = 3.28 (SD=1.44) mean poster = 3.55 (SD=1.06)




*------------------------------------
* (3) Sustained effect: Endline survey
*------------------------------------	
drop if bushmeat_maquis==0
* share of bushmeat dishes

xtset maquis_id wave2

reg share_bushmeat1 i.participation##i.wave2 , cluster(maquis_id) 
testparm 1.participation#2.wave2 2.participation#2.wave2, equal

*within maquis effect of bushmeat stop
ttest importance_bushmeat if participation==2, by(wave2)
*significnatly reduced importance

* Importance of bushmeat (0 to 10)
cibar importance_bushmeat, over1(participation) over2(wave2) bargap(0) gap(20) barlabel(on) blpos(12) blgap(1.2) blfmt(%9.2f) graphopts(title("{bf: A} Importance of bushmeat")  yla(0(2)10,  nogrid) xla(,nogrid) legend(ring(1) pos(6) rows(1) size(6pt))  ytitle("Avg. Score") xtitle() xsize(3.165) ysize(2)) ciopts(lpattern(dash) lcolor(black))
gr save  "$working_ANALYSIS\results\_legacy_stata\survey_a.gph", replace

*Peer influx: Only endline
cibar peer_influence , over1(participation) bargap(50) gap(10) barlabel(on) blpos(12) blgap(0.34) blfmt(%9.2f) graphopts(title("{bf:} Peer influence")  yla(1(1)5,  nogrid) xla(,nogrid) legend(ring(1) pos(6) rows(1))  ytitle("Avg. Score") xtitle() scale(1.3) xsize(3.165) ysize(2.6)) ciopts(lpattern(dash) lcolor(black)) 
gr save  "$working_ANALYSIS\results\_legacy_stata\peer_influence.gph", replace
gr export "$working_ANALYSIS/results/_legacy_stata/peer_influence.png", replace width(4000)


reg peer_influence i.participation, vce(hc3)
testparm 1.participation 2.participation, equal


**Peer buishmeat changes: Only endline
cibar peer_bushmeat_changes , over1(participation) bargap(50) gap(10) barlabel(on) blpos(12) blgap(0.34) blfmt(%9.2f) graphopts(title("{bf:} Peer changes")  yla(1(1)5,  nogrid) xla(,nogrid) legend(ring(1) pos(6) rows(1))  ytitle("Avg. Score") xtitle() scale(1.3) xsize(3.165) ysize(2.6)) ciopts(lpattern(dash) lcolor(black)) 
gr save  "$working_ANALYSIS\results\_legacy_stata\peer_changes.gph", replace
gr export "$working_ANALYSIS/results/_legacy_stata/peer_changes.png", replace width(4000)


reg peer_bushmeat_changes i.participation, vce(hc3)
testparm 1.participation 2.participation, equal


**Customer pressure bushmeat: Only endline
cibar customer_pressure_bushmeat , over1(participation) bargap(50) gap(10) barlabel(on) blpos(12) blgap(0.34) blfmt(%9.2f) graphopts(title("{bf:} Peer changes")  yla(1(1)5,  nogrid) xla(,nogrid) legend(ring(1) pos(6) rows(1) size(6pt))  ytitle("Avg. Score") xtitle() scale(1.3) xsize(3.165) ysize(2.6)) ciopts(lpattern(dash) lcolor(black)) 
gr save  "$working_ANALYSIS\results\_legacy_stata\customer_pressure_bushmeat.gph", replace
gr export "$working_ANALYSIS/results/_legacy_stata/customer_pressure_bushmeat.png", replace width(4000)


reg customer_pressure_bushmeat i.participation, vce(hc3)
testparm 1.participation 2.participation, equal


replace bushmeat_current_check= bushmeat_current_check*100

cibar bushmeat_current_check , over1(participation) bargap(50) gap(10) barlabel(on) blpos(11) blgap(2) blfmt(%9.0f) graphopts(title("{bf:A} Any wild meat last 2 weeks?")  yla(0(20)100,  nogrid) xla(,nogrid) legend(ring(1) pos(6) rows(1))  ytitle("Share in %") xtitle() scale(1.3) xsize(3.165) ysize(2.6)) ciopts(lpattern(dash) lcolor(black)) 
gr save  "$working_ANALYSIS\results\_legacy_stata\no_bm_survey.gph", replace

replace bushmeat_current_check= bushmeat_current_check/100
probit bushmeat_current_check i.participation, r
testparm 1.participation 2.participation, equal
margins,dydx(*)

**Openness: Only endline
* openness2 is worded negatively ([R] in the codebook): reverse it on the 1-5 scale as 6 - x. 'asis' stops
* alpha from flipping signs itself, which reversed it as -x and shifted the index by -6/7 (audit 2026-12-08, B1).
capture drop openness2_r
assert inrange(openness2, 1, 5) | missing(openness2)
gen openness2_r = 6 - openness2
alpha openness1 openness2_r openness3 openness4 openness5 openness6 openness7, asis gen(openness_index)

cibar openness_index , over1(participation) bargap(50) gap(10) barlabel(on) blpos(12) blgap(0.34) blfmt(%9.2f) graphopts(title("{bf:B} Openness Index")  yla(1(1)5,  nogrid) xla(,nogrid) legend(ring(1) pos(6) rows(1))  ytitle("Avg. Score") xtitle() scale(1.3) xsize(3.165) ysize(2.6)) ciopts(lpattern(dash) lcolor(black)) 
gr save  "$working_ANALYSIS\results\_legacy_stata\openness_index.gph", replace


reg openness_index i.participation, vce(hc3)
testparm 1.participation 2.participation, equal


*intentions to reduce bushmeat: Only endline
alpha intention1 intention2 intention3, asis gen(intention_index)

cibar intention_index , over1(participation) bargap(50) gap(10) barlabel(on) blpos(12) blgap(0.45) blfmt(%9.2f) graphopts(title("{bf:A} Intention Index")  yla(1(1)5,  nogrid) xla(,nogrid) legend(ring(1) pos(6) rows(1))  ytitle("Avg. Score") xtitle() scale(1.3) xsize(3.165) ysize(2.6)) ciopts(lpattern(dash) lcolor(black))
gr save  "$working_ANALYSIS\results\_legacy_stata\intentions_index.gph", replace

reg intention_index i.participation, vce(hc3)
testparm 1.participation 2.participation, equal

*survey evidence endline
grc1leg2 "$working_ANALYSIS/results/_legacy_stata/no_bm_survey.gph" "$working_ANALYSIS/results/_legacy_stata/openness_index.gph" "$working_ANALYSIS/results/_legacy_stata/intentions_index.gph", rows(1) xsize(4) ysize(2) scale(1.2) legendfrom("$working_ANALYSIS/results/_legacy_stata/no_bm_survey.gph" )
gr save "$working_ANALYSIS/results/_legacy_stata/survey_endline_impact.gph", replace
gr export "$working_ANALYSIS/results/_legacy_stata/survey_endline_impact.png", replace width(4000)

*-----------------------------------------------------------------
* Exports for the R endline figure (fig_endline_survey.R)
* (1) respondent-level values, NO identifiers: group + outcomes
* (2) group means/CIs + pairwise contrasts per outcome
*-----------------------------------------------------------------
cap mkdir "$working_ANALYSIS/results/estimates"
preserve
keep if wave2==2
keep participation bushmeat_current_check openness_index intention_index
export delimited using "$working_ANALYSIS/results/estimates/endline_survey.csv", replace
restore

tempname elt
postfile `elt' str32 outcome str24 group double(estimate conf_low conf_high pvalue n) ///
    using "$working_ANALYSIS/results/estimates/endline_survey_tests.dta", replace

foreach spec in "bushmeat_current_check Share selling wild meat" "openness_index Openness index" "intention_index Intention index" {
    local v : word 1 of `spec'
    local lab = subinstr("`spec'", "`v' ", "", 1)
    quietly reg `v' i.participation if wave2==2, vce(hc3)
    quietly margins participation
    matrix M = r(table)
    post `elt' ("`lab'") ("Non-participants") (M[1,1]) (M[5,1]) (M[6,1]) (.) (e(N))
    post `elt' ("`lab'") ("Control") (M[1,2]) (M[5,2]) (M[6,2]) (.) (e(N))
    post `elt' ("`lab'") ("Treatment") (M[1,3]) (M[5,3]) (M[6,3]) (.) (e(N))
    * Contrasts carry their own 95% CI (added 2026-08-12, IS read-through: the
    * manuscript states the T vs C difference and needs an interval to support
    * "significantly"). All three come from lincom so estimate, CI and p share
    * one source; the p-values are unchanged from the previous manual
    * 2*ttail(df, |b/se|) form, which is what lincom computes.
    quietly lincom 1.participation
    post `elt' ("`lab'") ("C vs NP") (r(estimate)) (r(lb)) (r(ub)) (r(p)) (e(N))
    quietly lincom 2.participation
    post `elt' ("`lab'") ("T vs NP") (r(estimate)) (r(lb)) (r(ub)) (r(p)) (e(N))
    quietly lincom 2.participation - 1.participation
    post `elt' ("`lab'") ("T vs C") (r(estimate)) (r(lb)) (r(ub)) (r(p)) (e(N))
}
postclose `elt'
preserve
use "$working_ANALYSIS/results/estimates/endline_survey_tests.dta", clear
export delimited using "$working_ANALYSIS/results/estimates/endline_survey_tests.csv", replace
restore



cibar bio_risk_bushmeat , over1(participation) over2(wave2) bargap(1) gap(20) barlabel(on) blpos(12) blgap(0.45) blfmt(%9.2f) graphopts(title("{bf: } Biodiversity Threat")  yla(1(1)5,  nogrid) xla(,nogrid) legend(ring(1) pos(6) rows(1))  ytitle("Avg. Score") xtitle() scale(1.3) xsize(3.165) ysize(2)) ciopts(lpattern(dash) lcolor(black))
gr save  "$working_ANALYSIS\results\_legacy_stata\biodiversity_threat.gph", replace
gr export "$working_ANALYSIS/results/_legacy_stata/biodiversity_threat.png", replace width(4000)

reg bio_risk_bushmeat i.participation##i.wave2 , vce(hc3)
testparm 1.participation 2.participation, equal


cibar zoonosis_risk , over1(participation) over2(wave2) bargap(1) gap(20) barlabel(on) blpos(12) blgap(0.45) blfmt(%9.2f) graphopts(title("{bf: } Zoonotic Threat")  yla(1(1)5,  nogrid) xla(,nogrid) legend(ring(1) pos(6) rows(1))  ytitle("Avg. Score") xtitle() scale(1.3) xsize(3.165) ysize(2)) ciopts(lpattern(dash) lcolor(black))
gr save  "$working_ANALYSIS\results\_legacy_stata\zoonotic_threat.gph", replace
gr export "$working_ANALYSIS/results/_legacy_stata/zoonotic_threat.png", replace width(4000)

reg zoonosis_risk i.participation##i.wave2 , vce(hc3)
testparm 1.participation 2.participation, equal






cibar intention1 , over1(participation) bargap(20) gap(10) barlabel(on) blpos(12) blgap(0.45) blfmt(%9.2f) graphopts(title("{bf: A} Plan to End Bushmeat Sales")  yla(1(1)5,  nogrid) xla(,nogrid) legend(ring(1) pos(6) size(6pt) rows(1))  ytitle("Avg. agreement (1=Strongly Disagree, 5=Strongly Agree)") xtitle()  xsize(3.165) ysize(2)) ciopts(lpattern(dash) lcolor(black))
gr save  "$working_ANALYSIS\results\_legacy_stata\intention_a.gph", replace


cibar intention2 , over1(participation) bargap(20) gap(10) barlabel(on) blpos(12) blgap(0.45) blfmt(%9.2f) graphopts(title("{bf: B} Focus on Non-Bushmeat Menu")  yla(1(1)5,  nogrid) xla(,nogrid) legend(ring(1) pos(6) rows(1))  ytitle("Avg. agreement (1=Strongly Disagree, 5=Strongly Agree)") xtitle()  xsize(3.165) ysize(2)) ciopts(lpattern(dash) lcolor(black))
gr save  "$working_ANALYSIS\results\_legacy_stata\intention_b.gph", replace

cibar intention3, over1(participation) bargap(20) gap(10) barlabel(on) blpos(12) blgap(0.45) blfmt(%9.2f) graphopts(title("{bf: C} Discuss Alternatives with Customers")  yla(1(1)5,  nogrid) xla(,nogrid) legend(ring(1) pos(6) rows(1))  ytitle("Avg. agreement (1=Strongly Disagree, 5=Strongly Agree)") xtitle()  xsize(3.165) ysize(2)) ciopts(lpattern(dash) lcolor(black))
gr save  "$working_ANALYSIS\results\_legacy_stata\intention_c.gph", replace


grc1leg2 "$working_ANALYSIS/results/_legacy_stata/intention_a.gph" "$working_ANALYSIS/results/_legacy_stata/intention_b.gph" "$working_ANALYSIS/results/_legacy_stata/intention_c.gph",  rows(1) xsize(4) ysize(2) scale(1.2)
gr save "$working_ANALYSIS/results/_legacy_stata/survey_endline_intentions.gph", replace
gr export "$working_ANALYSIS/results/_legacy_stata/survey_endline_intentions.png", replace width(4000)



reg intention1 i.participation, vce(hc3)
testparm 1.participation 2.participation, equal
reg intention2 i.participation, vce(hc3)
testparm 1.participation 2.participation, equal
reg intention3 i.participation, vce(hc3)
testparm 1.participation 2.participation, equal



*Overall satisfaction with project
cibar overall_satisfaction , over1(participation) bargap(20) gap(10) barlabel(on) blpos(12) blgap(0.53) blfmt(%9.2f) graphopts(title("{bf: } Satisfaction")  yla(1(1)5,  nogrid) xla(,nogrid) legend(ring(1) pos(6) rows(1))  ytitle("Avg. Score") xtitle() scale(1.3) xsize(3.165) ysize(3)) ciopts(lpattern(dash) lcolor(black))
gr save  "$working_ANALYSIS\results\_legacy_stata\satisfaction.gph", replace
gr export "$working_ANALYSIS/results/_legacy_stata/satisfaction.png", replace width(4000)

reg overall_satisfaction i.participation, vce(hc3)
testparm 1.participation 2.participation, equal



*===============================================================================
* A3. EXTENDED DETERMINANTS OF CONTRACT TAKE-UP (PAP-committed)
*===============================================================================
* PAP specifies probit of started_project on full set of baseline covariates:
*   bushmeat dependence, customers, business age, biodiversity/zoonoses concerns,
*   beliefs about customer retention, openness

di _n "{hline 70}"
di "A3. EXTENDED DETERMINANTS OF TAKE-UP"
di "{hline 70}"

* Reload full data to include non-bushmeat maquis for comparison
use "$working_ANALYSIS\processed\2025_field_study_surveys.dta", clear
keep if wave2 == 1

* Create additional variables needed (cap drop for idempotent re-runs)
cap drop maquis_age*
tab business_age, gen(maquis_age)
cap drop workers
gen workers = workers_paid + workers_unpaid
cap drop bio_risk_bushmeat
alpha opinion_biodiversity opinion_biodiversity2, gen(bio_risk_bushmeat)
cap drop zoonosis_risk
alpha opinion_zoonoses opinion_zoonoses2, gen(zoonosis_risk)

* (1) Simple probit: just participation dummy (replicating existing)
probit started_project participation if bushmeat_maquis==1, robust
eststo takeup_simple: margins, dydx(*) post

* PAP H1 for the text (added 2026-10-21): probit of take-up on the arm offered, among
* owners offered a contract (non-participants have no outcome), average marginal effect
* as the DISCRETE change poster+compensation vs poster (i.participation), not the
* derivative that dydx(*) returns for a 0/1/2-coded regressor.
preserve
	keep if bushmeat_maquis==1 & inlist(participation, 1, 2)
	probit started_project i.participation, robust
	local n_obs = e(N)
	margins, dydx(participation)
	matrix M = r(table)
	* r(table) carries the base level (1b.participation, empty) first: select by name
	local c = colnumb(M, "2.participation")
	assert `c' < .
	quietly count if participation==1 & started_project==1
	local s1 = r(N)
	quietly count if participation==1
	local o1 = r(N)
	quietly count if participation==2 & started_project==1
	local s2 = r(N)
	quietly count if participation==2
	local o2 = r(N)
	clear
	set obs 1
	gen str60 quantity = "AME P+C vs poster offer, probit (PAP H1)"
	gen double ame = M[1,`c']
	gen double se = M[2,`c']
	gen double p = M[4,`c']
	gen double ci_low = M[5,`c']
	gen double ci_high = M[6,`c']
	gen n = `n_obs'
	gen started_poster = `s1'
	gen offered_poster = `o1'
	gen started_pc = `s2'
	gen offered_pc = `o2'
	export delimited using "$working_ANALYSIS/results/estimates/takeup_probit.csv", replace
restore

* --- Covariate set -------------------------------------------------------
* Sourced, not retyped. See scripts/_sel_covariates.do for why these four.
* Realigned 2026-08-13 (IS): this script previously used its own set including
* empirical_expectations and avg_daily_customers, both of which R and
* 02_robustness_selection.do excluded on coverage grounds (for avg_daily_customers
* the low coverage was an artefact fixed on 2026-10-16; see _sel_covariates.do). Listwise deletion took
* the extended and full models to N = 10 with nine regressors, after the probit
* failed outright. Estimator note below now reports what actually ran.
do "$working_ANALYSIS/scripts/_sel_covariates.do"

* (2) Extended probit with baseline covariates (PAP-committed)
* NOTE: probit may fail with r(2000) due to perfect prediction in small sample.
* Using capture so the pipeline continues; LPM fallback below.
local est_extended "probit average marginal effects"
capture noisily {
probit started_project $sel_covariates ///
	if bushmeat_maquis==1 & participation>0, robust
eststo takeup_extended: margins, dydx(*) post
}
* r(430) added 2026-10-12: Stata 19 flags this model as separated (r(2000));
* Stata 16 does not and fails to converge instead (r(430)). Both now take the
* same LPM fallback, so the table no longer depends on the Stata release.
* Open: choose the estimator explicitly instead (decisions.md 2026-10-12).
if inlist(_rc, 2000, 430) {
	di as text "Probit separation: falling back to LPM"
	local est_extended "linear probability model (probit separated)"
	reg started_project $sel_covariates ///
		if bushmeat_maquis==1 & participation>0, robust
	eststo takeup_extended
}

* (3) With WTA and willingness measures
* willingness_participate is kept here, and ONLY here: it is what distinguishes
* the full model from the extended one. It is a stated-intention item measured
* alongside the outcome, so it is not part of the baseline covariate set in
* _sel_covariates.do and must not be added there.
local est_full "probit average marginal effects"
capture noisily {
probit started_project $sel_covariates ///
	willingness_participate ///
	if bushmeat_maquis==1 & participation>0, robust
eststo takeup_full: margins, dydx(*) post
}
if inlist(_rc, 2000, 430) {
	di as text "Probit separation: falling back to LPM"
	local est_full "linear probability model (probit separated)"
	reg started_project $sel_covariates willingness_participate ///
		if bushmeat_maquis==1 & participation>0, robust
	eststo takeup_full
}

* Export table of marginal effects
esttab takeup_simple takeup_extended takeup_full using ///
	"$working_ANALYSIS\results\tables\takeup_determinants_extended.rtf", ///
	label se(%4.3f) b(%4.3f) ///
	mtitles("Simple" "Extended" "Full") ///
	star(* 0.05 ** 0.01 *** 0.001) ///
	stats(N, labels("Observations") fmt(%4.0f)) ///
	nonotes addnotes("Notes: Col 1 probit average marginal effects." ///
	"Col 2: `est_extended'. Col 3: `est_full'." ///
	"Dependent variable: started_project (=1 if contract accepted and started)." ///
	"Sample: wild meat-selling maquis offered a contract." ///
	"Covariates as defined in scripts/_sel_covariates.do; daily customers are not" ///
	"included, and beliefs about other vendors are excluded for coverage." ///
	"Robust standard errors. * p<0.05, ** p<0.01, *** p<0.001.") ///
	replace


** EOF