*===============================================================================
* ADDITIONAL PAP-COMMITTED ANALYSES: ACCOUNTING DATA
*===============================================================================
* This script implements analyses identified in the PAP compliance audit:
*   A1. Spillover test (H4): control group before-after
*   A2. Heterogeneous treatment effects (pre-specified moderators)
*   A4. Restaurant fixed effects robustness
*   B2. Spatial proximity analysis (control ~ distance to treated)
*   B4. Randomization inference (permutation-based p-values)
*
* Prerequisite: Run 02_analysis_intervention_accounting.do first (creates
*   pre_averages.dta and fieldexperiment_daily.dta)
*===============================================================================


*===============================================================================
* SETUP: Load data and merge baseline moderators
*===============================================================================
use "$working_ANALYSIS\processed\fieldexperiment_daily.dta", clear

* Rescale variables consistent with main analysis script
gen sold_bushmeat_today100 = sold_bushmeat_today * 100
if "$CFA_PER_EUR" == "" global CFA_PER_EUR = 655.957   // EUR reporting unit; see run.do
gen daily_profit_eur = daily_profit_w / $CFA_PER_EUR
gen daily_bush_revenue_eur = total_bushmeat_revenue_w / $CFA_PER_EUR

label var daily_profit_eur "Daily profit (EUR)"
label var daily_bush_revenue_eur "Daily wild meat revenue (EUR)"

foreach x of varlist summed_revenues_w summed_dish_revenues_w summed_expenses_w daily_profit_w total_bushmeat_revenue_w {
	replace `x' = `x'/$CFA_PER_EUR
}

lab def phase_lbl 1 "Baseline " 2 "Contract Period" 3 "Follow-up", replace
lab val phase_num phase_lbl

* Identifier for maquis that did not sell any bushmeat in the pre-period
bysort maquis_id: egen sold_in_pre = max(cond(phase_num==1, sold_bushmeat_today, .))

* Merge pre-period averages (created in main analysis script)
merge m:1 maquis_id using "$working_ANALYSIS\processed\pre_averages.dta"
drop _merge

*-----------------------------------------------------------------------
* Merge baseline survey moderators for heterogeneity analysis
*-----------------------------------------------------------------------
* Use non-anonymized survey data (needed for GPS in spatial analysis)
* Step 1: Prepare raw baseline variables (no median splits yet)
* Public replication run (2026-12-10): coordinates are not released, so they are not kept here; the distances
* computed from them in section B2 are released instead (processed/control_distances.dta).
local gps "latitude longitude"
if "$PUBLIC" == "1" local gps ""
preserve
	use "$working_ANALYSIS\processed\2025_field_study_surveys.dta", clear
	keep if wave2 == 1
	keep maquis_id importance_bushmeat share_bushmeat1 consequences_customers ///
		 avg_daily_customers bushmeat_frequency_14 bushmeat_maquis ///
		 `gps' female

	* Keep only maquis-level data
	duplicates drop maquis_id, force

	save "$working_ANALYSIS\processed\baseline_moderators.dta", replace
restore

merge m:1 maquis_id using "$working_ANALYSIS\processed\baseline_moderators.dta", keep(master match)
tab _merge
drop _merge

* Step 2: Compute median splits among intervention maquis only
* Using keep(master match) above ensures no baseline-only maquis are added

* Get maquis-level values for median computation (one row per maquis)
* Use accounting-based pre-period bushmeat share (continuous, from pre_averages)
* instead of coarse survey item share_bushmeat1 (0-10 integer, no variation
* among intervention maquis since all were selected as bushmeat sellers)
preserve
	duplicates drop maquis_id, force

	* Survey-based moderators: condition on bushmeat_maquis==1
	* (baseline survey: sold bushmeat in last 14 days -- the selection criterion)
	di _n "=== Distribution of survey moderators (bushmeat maquis only) ==="

	sum importance_bushmeat if bushmeat_maquis == 1, d
	local med_importance = r(p50)
	di "Median importance_bushmeat: `med_importance' (N=" r(N) ")"
	tab importance_bushmeat if bushmeat_maquis == 1

	sum consequences_customers if bushmeat_maquis == 1, d
	local med_customer = r(p50)
	di "Median consequences_customers: `med_customer' (N=" r(N) ")"
	tab consequences_customers if bushmeat_maquis == 1

	* Accounting-based moderator: pre-period BM sales share
	* (treatment + control maquis with accounting data)
	di _n "=== Distribution of accounting moderator (all intervention maquis) ==="

	sum pre_bushmeat_sales_share_w, d
	local med_bm_share = r(p50)
	di "Median pre_bushmeat_sales_share_w: `med_bm_share' (N=" r(N) ")"
restore

* Apply splits using intervention-sample medians (strict > to avoid
* degenerate groups when many maquis sit at the median value)

* (1) Bushmeat importance (survey, 0-10)
gen high_importance = (importance_bushmeat > `med_importance') if !missing(importance_bushmeat)
label var high_importance "Above-median bushmeat importance"
label def hi_lbl 0 "Low importance" 1 "High importance", replace
label val high_importance hi_lbl

* (2) Pre-period bushmeat sales share (accounting data, continuous %)
gen high_bushmeat_share = (pre_bushmeat_sales_share_w > `med_bm_share') if !missing(pre_bushmeat_sales_share_w)
label var high_bushmeat_share "Above-median pre-period BM sales share"
label def hbs_lbl 0 "Low BM share" 1 "High BM share", replace
label val high_bushmeat_share hbs_lbl

* (3) Customer retention belief (survey, 1-5)
gen high_customer_belief = (consequences_customers > `med_customer') if !missing(consequences_customers)
label var high_customer_belief "Above-median belief: can retain customers"
label def hcb_lbl 0 "Low belief" 1 "High belief", replace
label val high_customer_belief hcb_lbl

* Verify splits have variation in BOTH treatment arms
tab high_importance treat, missing
tab high_bushmeat_share treat, missing
tab high_customer_belief treat, missing



*===============================================================================
* A1. SPILLOVER TEST (H4)
*===============================================================================
* PAP Hypothesis 4: Control restaurants increase bushmeat during intervention
* Test: within-control before-after comparison across all three phases

di _n "{hline 70}"
di "A1. SPILLOVER TEST (H4): Control group before-after"
di "{hline 70}"

* Full three-phase test for control group only
foreach outcome in sold_bushmeat_today100 total_bushmeat_sold_w bushmeat_sales_share_w bushmeat_revenue_share_w daily_profit_w {
	di _n "--- `outcome' (control only, all phases) ---"
	mixed `outcome' i.phase_num || maquis_id: if treat==0, vce(cluster maquis_id)
}

* Store estimates for table
rename pre_sold_bushmeat_today_w pre_outcome
eststo spill0: mixed sold_bushmeat_today100 i.phase_num `=cond("$PRE_COV"=="1","pre_outcome","")' || maquis_id: if treat==0, vce(cluster maquis_id)
rename pre_outcome pre_sold_bushmeat_today_w

rename pre_total_bushmeat_sold_w pre_outcome
eststo spill1: mixed total_bushmeat_sold_w i.phase_num `=cond("$PRE_COV"=="1","pre_outcome","")' || maquis_id: if treat==0, vce(cluster maquis_id)
rename pre_outcome pre_total_bushmeat_sold_w

rename pre_bushmeat_sales_share_w pre_outcome
eststo spill2: mixed bushmeat_sales_share_w i.phase_num `=cond("$PRE_COV"=="1","pre_outcome","")' || maquis_id: if treat==0, vce(cluster maquis_id)
rename pre_outcome pre_bushmeat_sales_share_w

rename pre_total_bushmeat_revenue_w pre_outcome
eststo spill3: mixed daily_bush_revenue_eur i.phase_num `=cond("$PRE_COV"=="1","pre_outcome","")' || maquis_id: if treat==0, vce(cluster maquis_id)
rename pre_outcome pre_total_bushmeat_revenue_w

rename pre_bushmeat_revenue_share_w pre_outcome
eststo spill4: mixed bushmeat_revenue_share_w i.phase_num `=cond("$PRE_COV"=="1","pre_outcome","")' || maquis_id: if treat==0, vce(cluster maquis_id)
rename pre_outcome pre_bushmeat_revenue_share_w

rename pre_daily_profit_w pre_outcome
eststo spill5: mixed daily_profit_eur i.phase_num `=cond("$PRE_COV"=="1","pre_outcome","")' || maquis_id: if treat==0, vce(cluster maquis_id)
rename pre_outcome pre_daily_profit_w

esttab spill0 spill1 spill2 spill3 spill4 spill5 using ///
	"$working_ANALYSIS\results\tables\spillover_control_only.rtf", ///
	keep(2.phase_num 3.phase_num pre_outcome _cons, relax) ///
	label se(%4.2f) b(%4.2f) ///
	mtitles("Any BM (%)" "BM Dishes" "BM Sales Share" "WM revenue (EUR)" "BM Rev Share" "Profit (EUR)") ///
	star(* 0.05 ** 0.01 *** 0.001) ///
	stats(N N_clust, labels("Days" "Restaurants") fmt(%4.0f %4.0f)) ///
	nonotes addnotes("Notes: Control restaurants only. Phase coefficients relative to baseline." ///
	"Standard errors in parentheses, clustered at maquis level." ///
	"* p < 0.05, ** p < 0.01, *** p < 0.001.") ///
	replace



*===============================================================================
* A2. HETEROGENEOUS TREATMENT EFFECTS
*===============================================================================
di _n "{hline 70}"
di "A2. HETEROGENEOUS TREATMENT EFFECTS (pre-specified moderators)"
di "{hline 70}"

* Focus on 3 key outcomes (any BM, BM dishes, BM revenue share) x 3 moderators
* Use triple interaction: treat##phase_num##moderator

*-----------------------------------------------------------------------
* A2a. Heterogeneity by baseline bushmeat importance
*-----------------------------------------------------------------------
di _n "=== Moderator: Bushmeat Importance (median split) ==="

rename pre_sold_bushmeat_today_w pre_outcome
eststo het_imp0: mixed sold_bushmeat_today100 i.treat##i.phase_num##i.high_importance `=cond("$PRE_COV"=="1","pre_outcome","")' || maquis_id:, vce(cluster maquis_id)
rename pre_outcome pre_sold_bushmeat_today_w

rename pre_total_bushmeat_sold_w pre_outcome
eststo het_imp1: mixed total_bushmeat_sold_w i.treat##i.phase_num##i.high_importance `=cond("$PRE_COV"=="1","pre_outcome","")' || maquis_id:, vce(cluster maquis_id)
rename pre_outcome pre_total_bushmeat_sold_w

rename pre_bushmeat_revenue_share_w pre_outcome
eststo het_imp4: mixed bushmeat_revenue_share_w i.treat##i.phase_num##i.high_importance `=cond("$PRE_COV"=="1","pre_outcome","")' || maquis_id:, vce(cluster maquis_id)
rename pre_outcome pre_bushmeat_revenue_share_w


*-----------------------------------------------------------------------
* A2b. Heterogeneity by baseline bushmeat sales share
*-----------------------------------------------------------------------
di _n "=== Moderator: Bushmeat Sales Share (median split) ==="

rename pre_sold_bushmeat_today_w pre_outcome
eststo het_share0: mixed sold_bushmeat_today100 i.treat##i.phase_num##i.high_bushmeat_share `=cond("$PRE_COV"=="1","pre_outcome","")' || maquis_id:, vce(cluster maquis_id)
rename pre_outcome pre_sold_bushmeat_today_w

rename pre_total_bushmeat_sold_w pre_outcome
eststo het_share1: mixed total_bushmeat_sold_w i.treat##i.phase_num##i.high_bushmeat_share `=cond("$PRE_COV"=="1","pre_outcome","")' || maquis_id:, vce(cluster maquis_id)
rename pre_outcome pre_total_bushmeat_sold_w

rename pre_bushmeat_revenue_share_w pre_outcome
eststo het_share4: mixed bushmeat_revenue_share_w i.treat##i.phase_num##i.high_bushmeat_share `=cond("$PRE_COV"=="1","pre_outcome","")' || maquis_id:, vce(cluster maquis_id)
rename pre_outcome pre_bushmeat_revenue_share_w


*-----------------------------------------------------------------------
* A2c. Heterogeneity by beliefs about customer retention
*-----------------------------------------------------------------------
di _n "=== Moderator: Customer Retention Beliefs (median split) ==="

rename pre_sold_bushmeat_today_w pre_outcome
eststo het_cust0: mixed sold_bushmeat_today100 i.treat##i.phase_num##i.high_customer_belief `=cond("$PRE_COV"=="1","pre_outcome","")' || maquis_id:, vce(cluster maquis_id)
rename pre_outcome pre_sold_bushmeat_today_w

rename pre_total_bushmeat_sold_w pre_outcome
eststo het_cust1: mixed total_bushmeat_sold_w i.treat##i.phase_num##i.high_customer_belief `=cond("$PRE_COV"=="1","pre_outcome","")' || maquis_id:, vce(cluster maquis_id)
rename pre_outcome pre_total_bushmeat_sold_w

rename pre_bushmeat_revenue_share_w pre_outcome
eststo het_cust4: mixed bushmeat_revenue_share_w i.treat##i.phase_num##i.high_customer_belief `=cond("$PRE_COV"=="1","pre_outcome","")' || maquis_id:, vce(cluster maquis_id)
rename pre_outcome pre_bushmeat_revenue_share_w


*-----------------------------------------------------------------------
* Export heterogeneity tables
*-----------------------------------------------------------------------
* Table: BM importance heterogeneity
esttab het_imp0 het_imp1 het_imp4 using ///
	"$working_ANALYSIS\results\tables\heterogeneity_importance.rtf", ///
	keep(1.treat#2.phase_num 1.treat#3.phase_num ///
		 1.treat#2.phase_num#1.high_importance 1.treat#3.phase_num#1.high_importance) ///
	label se(%4.2f) b(%4.2f) ///
	mtitles("Any BM (%)" "BM Dishes" "BM Rev Share") ///
	star(* 0.05 ** 0.01 *** 0.001) ///
	stats(N N_clust, labels("Days" "Restaurants") fmt(%4.0f %4.0f)) ///
	nonotes addnotes("Notes: Triple interaction of Treatment x Phase x Bushmeat Importance (median split)." ///
	"Standard errors clustered at maquis level. * p<0.05, ** p<0.01, *** p<0.001.") ///
	replace

* Table: BM share heterogeneity
esttab het_share0 het_share1 het_share4 using ///
	"$working_ANALYSIS\results\tables\heterogeneity_bm_share.rtf", ///
	keep(1.treat#2.phase_num 1.treat#3.phase_num ///
		 1.treat#2.phase_num#1.high_bushmeat_share 1.treat#3.phase_num#1.high_bushmeat_share) ///
	label se(%4.2f) b(%4.2f) ///
	mtitles("Any BM (%)" "BM Dishes" "BM Rev Share") ///
	star(* 0.05 ** 0.01 *** 0.001) ///
	stats(N N_clust, labels("Days" "Restaurants") fmt(%4.0f %4.0f)) ///
	nonotes addnotes("Notes: Triple interaction of Treatment x Phase x Bushmeat Sales Share (median split)." ///
	"Standard errors clustered at maquis level. * p<0.05, ** p<0.01, *** p<0.001.") ///
	replace

* Table: Customer belief heterogeneity
esttab het_cust0 het_cust1 het_cust4 using ///
	"$working_ANALYSIS\results\tables\heterogeneity_customer_belief.rtf", ///
	keep(1.treat#2.phase_num 1.treat#3.phase_num ///
		 1.treat#2.phase_num#1.high_customer_belief 1.treat#3.phase_num#1.high_customer_belief) ///
	label se(%4.2f) b(%4.2f) ///
	mtitles("Any BM (%)" "BM Dishes" "BM Rev Share") ///
	star(* 0.05 ** 0.01 *** 0.001) ///
	stats(N N_clust, labels("Days" "Restaurants") fmt(%4.0f %4.0f)) ///
	nonotes addnotes("Notes: Triple interaction of Treatment x Phase x Customer Retention Belief (median split)." ///
	"Standard errors clustered at maquis level. * p<0.05, ** p<0.01, *** p<0.001.") ///
	replace


*-----------------------------------------------------------------------
* Coefplot: heterogeneity summary (contract period DiD across moderators)
*-----------------------------------------------------------------------
* Split-sample approach for cleaner visualization
* Low vs High importance -- contract period only
rename pre_total_bushmeat_sold_w pre_outcome
eststo het_lo_imp: mixed total_bushmeat_sold_w i.treat##i.phase_num `=cond("$PRE_COV"=="1","pre_outcome","")' || maquis_id: if high_importance==0, vce(cluster maquis_id)
eststo het_hi_imp: mixed total_bushmeat_sold_w i.treat##i.phase_num `=cond("$PRE_COV"=="1","pre_outcome","")' || maquis_id: if high_importance==1, vce(cluster maquis_id)
rename pre_outcome pre_total_bushmeat_sold_w

rename pre_total_bushmeat_sold_w pre_outcome
eststo het_lo_share: mixed total_bushmeat_sold_w i.treat##i.phase_num `=cond("$PRE_COV"=="1","pre_outcome","")' || maquis_id: if high_bushmeat_share==0, vce(cluster maquis_id)
eststo het_hi_share: mixed total_bushmeat_sold_w i.treat##i.phase_num `=cond("$PRE_COV"=="1","pre_outcome","")' || maquis_id: if high_bushmeat_share==1, vce(cluster maquis_id)
rename pre_outcome pre_total_bushmeat_sold_w

rename pre_total_bushmeat_sold_w pre_outcome
eststo het_lo_cust: mixed total_bushmeat_sold_w i.treat##i.phase_num `=cond("$PRE_COV"=="1","pre_outcome","")' || maquis_id: if high_customer_belief==0, vce(cluster maquis_id)
eststo het_hi_cust: mixed total_bushmeat_sold_w i.treat##i.phase_num `=cond("$PRE_COV"=="1","pre_outcome","")' || maquis_id: if high_customer_belief==1, vce(cluster maquis_id)
rename pre_outcome pre_total_bushmeat_sold_w

coefplot ///
	(het_lo_imp, label("Low importance")) ///
	(het_hi_imp, label("High importance")) ///
	(het_lo_share, label("Low BM share")) ///
	(het_hi_share, label("High BM share")) ///
	(het_lo_cust, label("Low cust. belief")) ///
	(het_hi_cust, label("High cust. belief")), ///
	keep(1.treat#2.phase_num) ///
	coeflabels(1.treat#2.phase_num = "Treatment x Contract Period") ///
	title("Heterogeneous Treatment Effects: Wild Meat Dishes Sold") ///
	subtitle("Split-sample by pre-specified moderators (contract period)") ///
	xline(0, lpattern(dash) lcolor(gs3)) ///
	xtitle("DiD estimate (# dishes)") ///
	legend(rows(3) size(small) ring(1) pos(6)) ///
	levels(95) ///
	ciopts(lwidth(0.8 2) recast(rcap)) ///
	mlabel(string(@b, "%4.1f")) mlabposition(12) mlabsize(small) ///
	groups( ///
		het_lo_imp het_hi_imp = "{bf:BM Importance}" ///
		het_lo_share het_hi_share = "{bf:BM Sales Share}" ///
		het_lo_cust het_hi_cust = "{bf:Customer Belief}") ///
	xsize(4) ysize(3) grid(none)
gr export "$working_ANALYSIS\results\_legacy_stata\heterogeneity_contract_dishes.png", replace width(4000)

* Same for follow-up period
coefplot ///
	(het_lo_imp, label("Low importance")) ///
	(het_hi_imp, label("High importance")) ///
	(het_lo_share, label("Low BM share")) ///
	(het_hi_share, label("High BM share")) ///
	(het_lo_cust, label("Low cust. belief")) ///
	(het_hi_cust, label("High cust. belief")), ///
	keep(1.treat#3.phase_num) ///
	coeflabels(1.treat#3.phase_num = "Treatment x Follow-Up") ///
	title("Heterogeneous Treatment Effects: Wild Meat Dishes Sold") ///
	subtitle("Split-sample by pre-specified moderators (follow-up)") ///
	xline(0, lpattern(dash) lcolor(gs3)) ///
	xtitle("DiD estimate (# dishes)") ///
	legend(rows(3) size(small) ring(1) pos(6)) ///
	levels(95) ///
	ciopts(lwidth(0.8 2) recast(rcap)) ///
	mlabel(string(@b, "%4.1f")) mlabposition(12) mlabsize(small) ///
	groups( ///
		het_lo_imp het_hi_imp = "{bf:BM Importance}" ///
		het_lo_share het_hi_share = "{bf:BM Sales Share}" ///
		het_lo_cust het_hi_cust = "{bf:Customer Belief}") ///
	xsize(4) ysize(3) grid(none)
gr export "$working_ANALYSIS\results\_legacy_stata\heterogeneity_followup_dishes.png", replace width(4000)



*===============================================================================
* A4. RESTAURANT FIXED EFFECTS SPECIFICATION
*===============================================================================
di _n "{hline 70}"
di "A4. FIXED EFFECTS ROBUSTNESS (xtreg, fe)"
di "{hline 70}"

* Re-estimate mixed model for BM dishes (needed for comparison coefplot;
* stored estimates from main script may not persist across do-files)
rename pre_total_bushmeat_sold_w pre_outcome
eststo mixed_dishes: mixed total_bushmeat_sold_w i.treat##i.phase_num `=cond("$PRE_COV"=="1","pre_outcome","")' || maquis_id:, vce(cluster maquis_id)
rename pre_outcome pre_total_bushmeat_sold_w

* Set panel structure
xtset maquis_id sales_date, daily

* FE models (pre_outcome drops out since it is time-invariant)
eststo fe0: xtreg sold_bushmeat_today100 i.treat##i.phase_num, fe vce(cluster maquis_id)
eststo fe1: xtreg total_bushmeat_sold_w i.treat##i.phase_num, fe vce(cluster maquis_id)
eststo fe2: xtreg bushmeat_sales_share_w i.treat##i.phase_num, fe vce(cluster maquis_id)
eststo fe3: xtreg daily_bush_revenue_eur i.treat##i.phase_num, fe vce(cluster maquis_id)
eststo fe4: xtreg bushmeat_revenue_share_w i.treat##i.phase_num, fe vce(cluster maquis_id)
eststo fe5: xtreg daily_profit_eur i.treat##i.phase_num, fe vce(cluster maquis_id)

esttab fe0 fe1 fe2 fe3 fe4 fe5 using ///
	"$working_ANALYSIS\results\tables\DiD_fixed_effects.rtf", ///
	keep(1.treat#2.phase_num 1.treat#3.phase_num 2.phase_num 3.phase_num) ///
	label se(%4.2f) b(%4.2f) ///
	mtitles("Any BM (%)" "BM Dishes" "BM Sales Share" "WM revenue (EUR)" "BM Rev Share" "Profit (EUR)") ///
	star(* 0.05 ** 0.01 *** 0.001) ///
	stats(N N_g r2_w, labels("Days" "Restaurants" "R-sq (within)") fmt(%4.0f %4.0f %4.3f)) ///
	nonotes addnotes("Notes: Restaurant fixed effects with clustered SE at maquis level." ///
	"Treatment main effect absorbed by FE. * p<0.05, ** p<0.01, *** p<0.001.") ///
	replace

* Coefplot comparing mixed vs FE (for key outcomes)
coefplot ///
	(mixed_dishes, label("Mixed model") msymbol(D) mcolor("100 143 255")) ///
	(fe1, label("Fixed effects") msymbol(T) mcolor("220 38 127")), ///
	keep(1.treat#2.phase_num 1.treat#3.phase_num) ///
	coeflabels(1.treat#2.phase_num = "Treatment x Contract Period" ///
			   1.treat#3.phase_num = "Treatment x Follow-Up") ///
	title("Wild Meat Dishes: Mixed Model vs Fixed Effects") ///
	xline(0, lpattern(dash) lcolor(gs3)) ///
	xtitle("DiD estimate (# dishes)") ///
	legend(rows(1) size(small) ring(1) pos(6)) ///
	levels(95) ///
	ciopts(lwidth(0.8 2) recast(rcap)) ///
	xsize(4) ysize(2) grid(none)
gr export "$working_ANALYSIS\results\_legacy_stata\mixed_vs_fe_comparison.png", replace width(4000)

xtset, clear


*===============================================================================
* B2. SPATIAL PROXIMITY ANALYSIS
*===============================================================================
di _n "{hline 70}"
di "B2. SPATIAL PROXIMITY: Control BM sales ~ distance to nearest treated"
di "{hline 70}"

* Calculate minimum distance from each control maquis to nearest treated maquis
* using Haversine formula (GPS coordinates in decimal degrees)
* Public replication run (2026-12-10): steps 1-2 need the coordinates and are skipped; step 3 then reads the
* released processed/control_distances.dta, which steps 1-2 wrote in the full run.
if "$PUBLIC" != "1" {

* Step 1: Get treated maquis GPS coordinates
preserve
	keep maquis_id treat latitude longitude
	duplicates drop maquis_id, force
	keep if treat == 1 & !missing(latitude) & !missing(longitude)
	rename maquis_id treated_id
	rename latitude treated_lat
	rename longitude treated_lon
	save "$working_ANALYSIS\processed\treated_gps.dta", replace
restore

* Step 2: Get control maquis GPS coordinates
preserve
	keep maquis_id treat latitude longitude
	duplicates drop maquis_id, force
	keep if treat == 0 & !missing(latitude) & !missing(longitude)

	* Cross-join with treated maquis to compute all pairwise distances
	cross using "$working_ANALYSIS\processed\treated_gps.dta"

	* Haversine distance in km
	gen double lat1_rad = latitude * _pi / 180
	gen double lat2_rad = treated_lat * _pi / 180
	gen double dlat = (treated_lat - latitude) * _pi / 180
	gen double dlon = (treated_lon - longitude) * _pi / 180
	gen double a = sin(dlat/2)^2 + cos(lat1_rad) * cos(lat2_rad) * sin(dlon/2)^2
	gen double c = 2 * atan2(sqrt(a), sqrt(1-a))
	gen double distance_km = 6371 * c

	* Minimum distance to any treated maquis
	bysort maquis_id: egen min_dist_treated = min(distance_km)

	* Average distance to all treated
	bysort maquis_id: egen avg_dist_treated = mean(distance_km)

	* Number of treated within 1km
	gen within_1km = (distance_km <= 1)
	bysort maquis_id: egen n_treated_1km = total(within_1km)

	* Keep maquis-level summary
	duplicates drop maquis_id, force
	keep maquis_id min_dist_treated avg_dist_treated n_treated_1km

	label var min_dist_treated "Min distance to treated maquis (km)"
	label var avg_dist_treated "Avg distance to treated maquis (km)"
	label var n_treated_1km "Number of treated maquis within 1km"

	save "$working_ANALYSIS\processed\control_distances.dta", replace
restore
}   // end of the GPS steps skipped in the public run

* Step 3: Merge distances back to daily panel (control only)
merge m:1 maquis_id using "$working_ANALYSIS\processed\control_distances.dta"
drop _merge

* Step 4: Test spatial spillover
* Does proximity to treated maquis predict larger bushmeat sales changes for controls?
di _n "--- Spatial spillover: continuous distance ---"
rename pre_total_bushmeat_sold_w pre_outcome
eststo spatial1: mixed total_bushmeat_sold_w c.min_dist_treated##i.phase_num `=cond("$PRE_COV"=="1","pre_outcome","")' || maquis_id: if treat==0, vce(cluster maquis_id)
rename pre_outcome pre_total_bushmeat_sold_w

rename pre_bushmeat_revenue_share_w pre_outcome
eststo spatial2: mixed bushmeat_revenue_share_w c.min_dist_treated##i.phase_num `=cond("$PRE_COV"=="1","pre_outcome","")' || maquis_id: if treat==0, vce(cluster maquis_id)
rename pre_outcome pre_bushmeat_revenue_share_w

di _n "--- Spatial spillover: number of treated within 1km ---"
rename pre_total_bushmeat_sold_w pre_outcome
eststo spatial3: mixed total_bushmeat_sold_w c.n_treated_1km##i.phase_num `=cond("$PRE_COV"=="1","pre_outcome","")' || maquis_id: if treat==0, vce(cluster maquis_id)
rename pre_outcome pre_total_bushmeat_sold_w

esttab spatial1 spatial2 spatial3 using ///
	"$working_ANALYSIS\results\tables\spatial_spillover.rtf", ///
	drop(_cons lns1_1_1:_cons lnsig_e:_cons) ///
	label se(%4.2f) b(%4.2f) ///
	mtitles("BM Dishes (dist)" "BM Rev Share (dist)" "BM Dishes (# treated 1km)") ///
	star(* 0.05 ** 0.01 *** 0.001) ///
	stats(N N_clust, labels("Days" "Restaurants") fmt(%4.0f %4.0f)) ///
	nonotes addnotes("Notes: Control restaurants only. Distance in km from nearest treated maquis." ///
	"Standard errors clustered at maquis level. * p<0.05, ** p<0.01, *** p<0.001.") ///
	replace



*===============================================================================
* B4. RANDOMIZATION INFERENCE
*===============================================================================
di _n "{hline 70}"
di "B4. RANDOMIZATION INFERENCE: Permutation p-values for main DiD"
di "{hline 70}"

* Strategy: Collapse to maquis-level DiD contrasts (contract-baseline,
* follow-up-baseline), then permute treatment across maquis in a flat dataset.
* This correctly respects the cluster-level randomization.

preserve

* Step 1: Collapse to phase means per maquis
collapse (mean) sold_bushmeat_today100 total_bushmeat_sold_w ///
	bushmeat_revenue_share_w, ///
	by(phase_num treat maquis_id)

* Step 2: Reshape to wide (one row per maquis, columns = phase means)
reshape wide sold_bushmeat_today100 total_bushmeat_sold_w ///
	bushmeat_revenue_share_w, i(maquis_id treat) j(phase_num)

* Step 3: Compute maquis-level DiD contrasts
* Contract period effect = (contract mean) - (baseline mean)
gen did_anybm_contract = sold_bushmeat_today1002 - sold_bushmeat_today1001
gen did_dishes_contract = total_bushmeat_sold_w2 - total_bushmeat_sold_w1
gen did_revshare_contract = bushmeat_revenue_share_w2 - bushmeat_revenue_share_w1

* Follow-up effect = (follow-up mean) - (baseline mean)
gen did_anybm_followup = sold_bushmeat_today1003 - sold_bushmeat_today1001
gen did_dishes_followup = total_bushmeat_sold_w3 - total_bushmeat_sold_w1
gen did_revshare_followup = bushmeat_revenue_share_w3 - bushmeat_revenue_share_w1

* Step 4: Permutation tests using ttest (maquis-level, flat dataset)
* Now permute correctly shuffles treatment across maquis (one row each)

di _n "=== CONTRACT PERIOD ==="
di "Permutation test: Any BM sold (contract period)"
set seed 12345
permute treat diffmean=(r(mu_2)-r(mu_1)), reps(1000) nodots: ///
	ttest did_anybm_contract, by(treat)

di "Permutation test: BM dishes sold (contract period)"
set seed 12345
permute treat diffmean=(r(mu_2)-r(mu_1)), reps(1000) nodots: ///
	ttest did_dishes_contract, by(treat)

di "Permutation test: BM revenue share (contract period)"
set seed 12345
permute treat diffmean=(r(mu_2)-r(mu_1)), reps(1000) nodots: ///
	ttest did_revshare_contract, by(treat)

di _n "=== FOLLOW-UP PERIOD ==="
di "Permutation test: Any BM sold (follow-up)"
set seed 12345
permute treat diffmean=(r(mu_2)-r(mu_1)), reps(1000) nodots: ///
	ttest did_anybm_followup, by(treat)

di "Permutation test: BM dishes sold (follow-up)"
set seed 12345
permute treat diffmean=(r(mu_2)-r(mu_1)), reps(1000) nodots: ///
	ttest did_dishes_followup, by(treat)

di "Permutation test: BM revenue share (follow-up)"
set seed 12345
permute treat diffmean=(r(mu_2)-r(mu_1)), reps(1000) nodots: ///
	ttest did_revshare_followup, by(treat)

restore


di _n "{hline 70}"
di "All additional PAP analyses completed."
di "{hline 70}"


** EOF
