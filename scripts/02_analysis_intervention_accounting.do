*FIRST ANALYSES OF ACCOUNTING DATA
use "$working_ANALYSIS\processed\fieldexperiment_daily.dta", clear

*keep two maquis who quit during the intervention after two weeks for now


*identifier for maquis that did not sell any bushmeat in the pre-period
bysort maquis_id: egen sold_in_pre = max(cond(phase_num==1, sold_bushmeat_today, .))


gen sold_bushmeat_today100 = sold_bushmeat_today*100
if "$CFA_PER_EUR" == "" global CFA_PER_EUR = 655.957   // EUR reporting unit; see run.do
gen daily_profit_eur = daily_profit_w / $CFA_PER_EUR
label var daily_profit_eur "Daily profit (EUR)"
gen daily_bush_revenue_eur = total_bushmeat_revenue_w / $CFA_PER_EUR
label var daily_bush_revenue_eur "Daily wild meat revenue (EUR)"

sum daily_profit_w, d

lab def phase_lbl 1 "Baseline " 2 "Contract Period" 3 "Follow-up", replace
lab val phase_num phase_lbl
*labels
foreach x of varlist summed_revenues_w summed_dish_revenues_w summed_expenses_w daily_profit_w total_bushmeat_revenue_w {
	replace `x' = `x'/$CFA_PER_EUR
}
lab var summed_dishes_w "Daily total dishes sold"
lab var summed_revenues_w "Daily total revenue (EUR)"
lab var summed_expenses_w "Daily total expenses (EUR)"
lab var daily_profit_w "Daily profit (EUR)"
lab var total_bushmeat_revenue_w "Daily wild meat revenue (EUR)"
lab var total_bushmeat_sold_w "Wild meat dishes per day"
lab var sold_bushmeat_today_w "Share of days with a wild meat sale"
lab var bushmeat_revenue_share_w "Wild meat share of revenue (%)"
lab var bushmeat_sales_share_w "Wild meat share of dishes (%)"

global accounting_data summed_dishes_w sold_bushmeat_today_w total_bushmeat_sold_w  bushmeat_sales_share_w summed_revenues_w total_bushmeat_revenue_w bushmeat_revenue_share_w summed_expenses_w daily_profit_w  

ttest total_bushmeat_sold_w if phase_num==2 ,by(treat)
ttest total_bushmeat_sold_w if phase_num==3 ,by(treat)
* Balance table for pre-period accounting data baseline (two weeks before contracts)
preserve
keep if phase_num==1

*daily data
if "$LAB_T" == "" do "$working_ANALYSIS/scripts/00_labels.do"
balancetable treat $accounting_data   using  "$working_ANALYSIS/results/tables/pre_intervention_balance.xlsx", vce(cluster maquis_id) varlabels ctitles("$LAB_C" "$LAB_T" "Difference") format(%12.2fc) replace

*TEX twin for manuscript inclusion (Table S3)
* Escape % in labels for LaTeX (2026-09-25): an unescaped % comments out the rest of
* the row, which dropped three rows' values from the rendered SI. Restored afterwards
* so the xlsx outputs below keep plain labels.
foreach v of global accounting_data {
	local lab_`v' : variable label `v'
	local lab : subinstr local lab_`v' "%" "\%", all
	label var `v' `"`lab'"'
}
balancetable treat $accounting_data   using  "$working_ANALYSIS/results/tables/pre_intervention_balance.tex", vce(cluster maquis_id) varlabels ctitles("$LAB_C" "$LAB_T" "Difference") format(%12.2fc) booktabs replace
foreach v of global accounting_data {
	label var `v' `"`lab_`v''"'
}

*maquis level
collapse (mean) treat $accounting_data , by(maquis_id)

balancetable treat $accounting_data  using  "$working_ANALYSIS/results/tables/pre_intervention_balance_maquis_level.xlsx", varlabels ctitles("$LAB_C" "$LAB_T" "Difference") format(%12.2fc) replace

* Rename the variables to have a "pre_" prefix
foreach x of varlist $accounting_data   {
	rename `x' pre_`x'
}  


save "$working_ANALYSIS\processed\pre_averages.dta", replace
restore

reg treat $accounting_data if phase_num==1, vce(cluster maquis_id)
*no significant pre-treatment differences


*merge pre-average to daily sales data
merge m:1 maquis_id using "$working_ANALYSIS\processed\pre_averages.dta"
tab _merge
*id=279, treat==1 --> only data during the 4-week intervention period
drop _merge


*---------------------------
**(1) Plotting raw data
*---------------------------
// Violinplots
* Absolute bushmeat dish sales: Collapse to daily means by treatment
violinplot daily_profit_w, over(phase_num) split(treat)  title("Profits") vertical  fcolor(%40) absolute rag(unique spread(10) mcolor(%60) msize(*1) yla(-50(50)200, nogrid)   msymbol(o) mlcolor(white)) xsize(3.465) ysize(2)
gr save "$working_ANALYSIS/results/_legacy_stata/dist_profits.gph", replace

violinplot total_bushmeat_sold_w if sold_bushmeat_today==1, over(phase_num) split(treat) fcolor(%40) title("Bushmeat dishes (if sold bushmeat)") vertical yla(0(20)100, nogrid)  ytitle("Number of dishes")  absolute rag(unique spread(4) mcolor(%60) msize(*1) msymbol(o) mlcolor(white)) xsize(3.465) ysize(2) 
gr save "$working_ANALYSIS/results/_legacy_stata/dist_bushmeat_sales.gph", replace

violinplot bushmeat_sales_share_w if sold_bushmeat_today==1, over(phase_num) split(treat) fcolor(%40) title("Bushmeat sales share (if sold bushmeat)") vertical yla(0(20)100, nogrid) ytitle("Share in % of total sales")  absolute rag(unique spread(4) mcolor(%60) msize(*1) msymbol(o) mlcolor(white))  xsize(3.465) ysize(2)
gr save "$working_ANALYSIS/results/_legacy_stata/dist_share_bushmeat_sales.gph", replace

grc1leg2 "$working_ANALYSIS/results/_legacy_stata/dist_profits.gph" "$working_ANALYSIS/results/_legacy_stata/dist_bushmeat_sales.gph" "$working_ANALYSIS/results/_legacy_stata/dist_share_bushmeat_sales.gph", col(3) xsize(5) ysize(2) scale(1.5)
gr save "$working_ANALYSIS/results/_legacy_stata/distribution_outcome.gph", replace
gr export "$working_ANALYSIS/results/_legacy_stata/distribution_outcome.png", replace width(4000)



// [figure removed] 6-panel daily time series is now produced by scripts/r/fig_bushmeat_time.R (SI Fig S3), Okabe-Ito house style.

bys phase_num treat: sum sold_bushmeat_today100 total_bushmeat_sold_w bushmeat_sales_share_w total_bushmeat_revenue_w total_bushmeat_revenue_w daily_profit_w


// [figure removed] per-maquis wild-meat sales small-multiples are now produced by scripts/r/fig_sales_by_maquis.R (SI Figs S5a/S5b).


*FIRST REGRESSION
bys treat phase_num: sum sold_bushmeat_today100 total_bushmeat_sold_w daily_bush_revenue_eur
* Mixed effects regression: DiD specificiation with periods
rename pre_sold_bushmeat_today_w pre_outcome
eststo bushmeat0: mixed sold_bushmeat_today100 i.treat##i.phase_num `=cond("$PRE_COV"=="1","pre_outcome","")' || maquis_id: ,vce(cluster maquis_id)
rename pre_outcome pre_sold_bushmeat_today_w 

rename pre_total_bushmeat_sold_w pre_outcome
eststo bushmeat1: mixed total_bushmeat_sold_w i.treat##i.phase_num `=cond("$PRE_COV"=="1","pre_outcome","")' || maquis_id: , vce(cluster maquis_id)
rename pre_outcome pre_total_bushmeat_sold_w 

rename pre_bushmeat_sales_share_w pre_outcome
eststo bushmeat2: mixed bushmeat_sales_share_w i.treat##i.phase_num `=cond("$PRE_COV"=="1","pre_outcome","")' || maquis_id: , vce(cluster maquis_id)
rename pre_outcome pre_bushmeat_sales_share_w 

rename pre_total_bushmeat_revenue_w pre_outcome
eststo bushmeat3: mixed daily_bush_revenue_eur i.treat##i.phase_num `=cond("$PRE_COV"=="1","pre_outcome","")' || maquis_id: ,  vce(cluster maquis_id)
rename pre_outcome pre_total_bushmeat_revenue_w 

rename pre_bushmeat_revenue_share_w pre_outcome
eststo bushmeat4: mixed bushmeat_revenue_share_w i.treat##i.phase_num `=cond("$PRE_COV"=="1","pre_outcome","")' || maquis_id: ,  vce(cluster maquis_id)
rename pre_outcome pre_bushmeat_revenue_share_w 

cibar daily_profit_w, over1(treat) over2(phase_num)
bys phase_num treat: sum daily_profit_w
rename pre_daily_profit_w pre_outcome
eststo bushmeat5: mixed daily_profit_eur i.treat##i.phase_num `=cond("$PRE_COV"=="1","pre_outcome","")' || maquis_id: ,  vce(cluster maquis_id)
rename pre_outcome pre_daily_profit_w 

coefplot(bushmeat0), bylabel(Any WM sale) || (bushmeat1), bylabel(# WM dishes) || (bushmeat2),  bylabel(WM Sales Share (%)) || (bushmeat3), bylabel(WM revenue (EUR)) || (bushmeat4), bylabel(WM revenue share (%)) || (bushmeat5), bylabel(Total profit (EUR)) ||, xla(, labsize(6pt) nogrid) byopts(compact  imargin(*1.2) rows(2) legend(off))  keep(1.treat 2.phase_num 3.phase_num 1.treat#2.phase_num  1.treat#3.phase_num ) coeflabels(1.treat = "Treatment" 1.treat#2.phase_num = "Treatment*Contract period" 1.treat#3.phase_num = "Treatment*Follow-Up", labsize(6pt)) groups(1.treat#2.phase_num  1.treat#3.phase_num = "{bf:DiD estimates}", labsize(6pt) angle(vertical))  xline(0, lpattern(dash) lcolor(gs3)) xtitle("Regression estimated impact", size(6pt)) grid(none) levels(99 95)mlabel(cond(@pval<.001, "***", cond(@pval<.01, "**", cond(@pval<.05, "*", "")))) msize(3pt) msymbol(D) mlabsize(10pt) mlabposition(12) mlabgap(-1.2)  subtitle(, size(9pt) lstyle(none) margin(medium) nobox justification(center) alignment(top) bmargin(top))  xsize(4) ysize(3) ciopts(lwidth(0.8 2) lcolor("140 140 140%80" "140 140 140*0.6")  recast(rcap)) mcolor("140 140 140") norecycle  graphregion(margin(0 0 0 0)) aspectratio(0.95)
gr save  "$working_ANALYSIS/results/_legacy_stata/main_ATE_phases.gph", replace
gr export "$working_ANALYSIS\results\_legacy_stata\main_ATE_phases.png", replace width(3800)


esttab bushmeat0 bushmeat1 bushmeat2 bushmeat3 bushmeat4 bushmeat5 using "$working_ANALYSIS\results\tables\mixed_treatment_effects.rtf", keep( 1.treat 2.phase_num 3.phase_num 1.treat#2.phase_num  1.treat#3.phase_num pre_outcome  _cons, relax) label se(%4.2f) transform(ln*: exp(@) exp(@)) mtitles("Any bushmeat?" "Bushmeat Sales" "Bushmeat Sales Share" "Bushmeat Revenue (EUR)" "Bushmeat Revenue Share" "Total Profit (EUR)") b(%4.2f)  star(* 0.05 ** 0.01 *** 0.001) varlabels(,elist(weight:_cons "{break}{hline @width}")) stats(N N_clust, labels("Days" "Maquis") fmt(%4.0f %4.0f)) nonotes addnotes("Notes:  Standard errors in parentheses: * p < 0.05, ** p < 0.01, *** p < 0.001.")  replace

*TEX twin for manuscript inclusion (Table S5)
esttab bushmeat0 bushmeat1 bushmeat2 bushmeat3 bushmeat4 bushmeat5 using "$working_ANALYSIS\results\tables\main_did_accounting.tex", keep( 1.treat 2.phase_num 3.phase_num 1.treat#2.phase_num  1.treat#3.phase_num pre_outcome  _cons, relax) drop(lns*: atr*: lnsig_e:, relax) eqlabels(none) label se(%4.2f) coeflabels(1.treat "$LAB_T" 2.phase_num "$LAB_CON" 3.phase_num "$LAB_POST" 1.treat#2.phase_num "$LAB_T $\times$ $LAB_CON" 1.treat#3.phase_num "$LAB_T $\times$ $LAB_POST" pre_outcome "$LAB_PREMEAN" _cons "Constant") mtitles("Any wild meat sale (pp)" "Wild meat dishes per day" "Wild meat share of dishes (pp)" "Wild meat revenue (EUR)" "Wild meat share of revenue (pp)" "Daily profit (EUR)") b(%4.2f)  star(* 0.05 ** 0.01 *** 0.001) stats(N N_clust, labels("Observations (restaurant-days)" "Clusters (restaurants)") fmt(%4.0f %4.0f)) nonotes booktabs replace


coefplot(bushmeat0), bylabel(Any wild meat) || (bushmeat1), bylabel(# Wild meat dishes) || (bushmeat4), bylabel(Wild meat revenue share (%)) || , xla(, labsize(6pt) nogrid) byopts(title("{bf: A} Average treatment effects", size(10pt)) compact  imargin(*1.2) rows(1) legend(off))  keep(1.treat 2.phase_num  1.treat#2.phase_num  ) coeflabels(1.treat = "Treatment" 1.treat#2.phase_num = "Treatment*Contract period", labsize(6pt))  xline(0, lpattern(dash) lcolor(gs3)) xtitle("Regression estimated impact", size(6pt)) grid(none) levels(99 95)mlabel(cond(@pval<.001, "***", cond(@pval<.01, "**", cond(@pval<.05, "*", "")))) msize(3pt) msymbol(D) mlabsize(10pt) mlabposition(12) mlabgap(-1.2)  subtitle(, size(9pt) lstyle(none) margin(medium) nobox justification(center) alignment(top) bmargin(top))  xsize(4) ysize(2) ciopts(lwidth(0.8 2) lcolor("140 140 140%80" "140 140 140*0.6")  recast(rcap)) mcolor("140 140 140") norecycle  graphregion(margin(0 0 0 0)) 
gr save  "$working_ANALYSIS/results/_legacy_stata/main_ATE_phases_contract.gph", replace


coefplot(bushmeat0), bylabel(Any wild meat) || (bushmeat1), bylabel(# Wild meat dishes)  || (bushmeat4), bylabel(Wild meat revenue share (%)) ||, xla(, labsize(6pt) nogrid) byopts(title("{bf: A} Average treatment effects", size(10pt))compact  imargin(*1.2) rows(1) legend(off))  keep(1.treat 3.phase_num  1.treat#3.phase_num  ) coeflabels(1.treat = "Treatment"  1.treat#3.phase_num = "Treatment*Follow-Up", labsize(6pt))  xline(0, lpattern(dash) lcolor(gs3)) xtitle("Regression estimated impact", size(6pt)) grid(none) levels(99 95)mlabel(cond(@pval<.001, "***", cond(@pval<.01, "**", cond(@pval<.05, "*", "")))) msize(3pt) msymbol(D) mlabsize(10pt) mlabposition(12) mlabgap(-1.2)  subtitle(, size(9pt) lstyle(none) margin(medium) nobox justification(center) alignment(top) bmargin(top))  xsize(4) ysize(2) ciopts(lwidth(0.8 2) lcolor("140 140 140%80" "140 140 140*0.6")  recast(rcap)) mcolor("140 140 140") norecycle  graphregion(margin(0 0 0 0)) 
gr save  "$working_ANALYSIS/results/_legacy_stata/main_ATE_phases_follow_up.gph", replace



coefplot(bushmeat5), xla(, labsize(6pt) nogrid) keep(1.treat 2.phase_num 3.phase_num 1.treat#2.phase_num 1.treat#3.phase_num ) title("{bf: A} Average treatment effects", size(10pt)) coeflabels(1.treat = "Treatment"  1.treat#2.phase_num = "Treatment*Contract Period" 1.treat#3.phase_num = "Treatment*Follow-Up", labsize(6pt))  xline(0, lpattern(dash) lcolor(gs3)) xtitle("Regression estimated impact (EUR)", size(6pt)) grid(none) levels(99 95)mlabel(cond(@pval<.001, "***", cond(@pval<.01, "**", cond(@pval<.05, "*", "")))) msize(3pt) msymbol(D) mlabsize(10pt) mlabposition(12) mlabgap(-1.2)  subtitle(, size(9pt) lstyle(none) margin(medium) nobox justification(center) alignment(top) bmargin(top))  xsize(4) ysize(2) ciopts(lwidth(0.8 2) lcolor("140 140 140%80" "140 140 140*0.6")  recast(rcap)) mcolor("140 140 140") norecycle  graphregion(margin(0 0 0 0)) 
gr save  "$working_ANALYSIS/results/_legacy_stata/main_ATE_profits.gph", replace


*within-maquis effect on control sales
mixed sold_bushmeat_today100 i.phase_num  || maquis_id: if treat==0 & phase_num<3,vce(cluster maquis_id)
mixed total_bushmeat_sold_w i.phase_num  || maquis_id: if treat==0 & phase_num<3,vce(cluster maquis_id)
mixed bushmeat_revenue_share_w i.phase_num  || maquis_id: if treat==0 & phase_num<3,vce(cluster maquis_id)

mixed sold_bushmeat_today100 i.phase_num  || maquis_id: if treat==1,vce(cluster maquis_id)

* Interacting treatment with sales_date to understand how long the treatment effects lasts using marginsplots
* Slow (date-by-date margins on mixed models). Outputs bushmeat_margins_*.png/.gph are cited nowhere in
* the manuscript or SI (time paths there come from r/fig_bushmeat_time.R); runs only with SLOW = 1.
if "$SLOW" == "1" {

*Any wild meat sold that day?
mixed sold_bushmeat_today100 i.treat##i.week_number `=cond("$PRE_COV"=="1","pre_sold_bushmeat_today_w","")' || maquis_id: treat , vce(cluster maquis_id)
margins, dydx(treat) at(week_number =  (1(1)8)) 

mixed total_bushmeat_sold_w i.treat##i.sales_date `=cond("$PRE_COV"=="1","pre_total_bushmeat_sold_w","")' || maquis_id: treat , vce(cluster maquis_id)

*contract period
margins , dydx(treat) at(sales_date =  (23874(1)23914)) 

marginsplot, ///
    plot1opts(msymbol(O) mcolor("220 38 127") lcolor("220 38 127") msize(tiny)) ///
    title("Any wild meat") ///
    xtitle("") yline(0, lpattern(solid) lcolor(black) lwidth(medium)) ///
    xla(23874(14)23916, labsize(vsmall) nogrid ) ///
    yla(-100 "-100%" -80 "-80%" -60 "-60%" -40 "-40%" -20 "-20%" 0 "0%" 20 "20%" 40 "40%", nogrid) ///
    ytitle("Difference (in %)") ///
    recastci(rarea) ///
    ci1opts(lw(none) fintensity(%40) fcolor("220 38 127%40")) ///
    xsize(4) ysize(2) ///
	ttext(38 23880 "Baseline"  30 23900 "Contract Period" ) ///
    xline(23886  23914, lpattern(dash) lcolor(black) lwidth(medium))
gr save  "$working_ANALYSIS\results\_legacy_stata\bushmeat_margins_contract_a.gph", replace

*Follow-up
margins , dydx(treat) at(sales_date =  (23874(1)23928)) 

marginsplot, ///
    plot1opts(msymbol(O) mcolor("220 38 127") lcolor("220 38 127") msize(tiny)) ///
    title("Any wild meat") ///
    xtitle("") yline(0, lpattern(solid) lcolor(black) lwidth(medium)) ///
    xla(23874(14)23930, labsize(vsmall) nogrid ) ///
    yla(-100 "-100%" -80 "-80%" -60 "-60%" -40 "-40%" -20 "-20%" 0 "0%" 20 "20%" 40 "40%", nogrid) ///
    ytitle("Difference (in %)") ///
    recastci(rarea) ///
    ci1opts(lw(none) fintensity(%40) fcolor("220 38 127%40")) ///
    xsize(4) ysize(2) ///
	ttext(38 23880 "Baseline"  30 23900 "Contract Period" 30 23921 "Follow-up") ///
    xline(23886  23914, lpattern(dash) lcolor(black) lwidth(medium))
gr save  "$working_ANALYSIS\results\_legacy_stata\bushmeat_margins_follow_up_a.gph", replace


*Wild meat plates sold
mixed total_bushmeat_sold_w i.treat##i.week_number `=cond("$PRE_COV"=="1","pre_total_bushmeat_sold_w","")' || maquis_id: treat , vce(cluster maquis_id)
margins, dydx(treat) at(week_number =  (1(1)8)) 

mixed total_bushmeat_sold_w i.treat##i.sales_date `=cond("$PRE_COV"=="1","pre_total_bushmeat_sold_w","")' || maquis_id: treat, vce(cluster maquis_id)
test 1.treat#23914.sales_date = 1.treat#23928.sales_date  // Early vs late post-intervention

*Contract
margins, dydx(treat) at(sales_date =  (23874(1)23914)) 

marginsplot, ///
    plot1opts(msymbol(O) mcolor("220 38 127") lcolor("220 38 127") msize(tiny)) ///
    title("# Wild meat dishes") ///
    xtitle("") yline(0, lpattern(solid) lcolor(black) lwidth(medsmall)) ///
    xla(23874(14)23916, labsize(vsmall) nogrid ) ///
    yla(-30(10)20, nogrid) ///
    ytitle("Difference (# plates)") ///
    recastci(rarea) ///
    ci1opts(lw(none) fintensity(%40) fcolor("220 38 127%40")) ///
    xsize(4) ysize(2) ///
	ttext(15 23880 "Baseline"  15 23900 "Contract Period" ) ///
    xline(23886  23914, lpattern(dash) lcolor(black) lwidth(medium))
gr save  "$working_ANALYSIS\results\_legacy_stata\bushmeat_margins_contract_b.gph", replace


*follow-up
margins, dydx(treat) at(sales_date =  (23874(1)23928)) 

marginsplot, ///
    plot1opts(msymbol(O) mcolor("220 38 127") lcolor("220 38 127") msize(tiny)) ///
    title("# Wild meat dishes") ///
    xtitle("") yline(0, lpattern(solid) lcolor(black) lwidth(medsmall)) ///
    xla(23874(14)23930, labsize(vsmall) nogrid ) ///
    yla(-30(10)20, nogrid) ///
    ytitle("Difference (# plates)") ///
    recastci(rarea) ///
    ci1opts(lw(none) fintensity(%40) fcolor("220 38 127%40")) ///
    xsize(4) ysize(2) ///
	ttext(15 23880 "Baseline"  15 23900 "Contract Period" 15 23921 "Follow-up") ///
    xline(23886  23914, lpattern(dash) lcolor(black) lwidth(medium))
gr save  "$working_ANALYSIS\results\_legacy_stata\bushmeat_margins_follow_up_b.gph", replace


*Wild meat revenue share
mixed bushmeat_revenue_share_w i.treat##i.week_number `=cond("$PRE_COV"=="1","pre_bushmeat_revenue_share_w","")' || maquis_id: treat , vce(cluster maquis_id)
margins, dydx(treat) at(week_number =  (1(1)8)) 

mixed bushmeat_revenue_share_w i.treat##i.sales_date `=cond("$PRE_COV"=="1","pre_bushmeat_revenue_share_w","")' || maquis_id: treat, vce(cluster maquis_id)
*Contract
margins, dydx(treat) at(sales_date =  (23874(1)23914)) 

marginsplot, ///
	plot1opts(msymbol(O) mcolor("220 38 127") lcolor("220 38 127") msize(tiny)) ///
    title("Wild meat revenue share (%)") ///
	xtitle("") yline(0, lpattern(solid) lcolor(black) lwidth(medsmall)) ///
    xla(23874(14)23916, labsize(vsmall) nogrid ) ///
    yla(-40 "-40%" -30 "-30%" -20 "-20%" -10 "-10%" 0 "0%" 10 "10%" 20 "20%", nogrid) ///
    ytitle("Difference (in %)") ///
    recastci(rarea) ///
    ci1opts(lw(none) fintensity(%40) fcolor("220 38 127%40")) ///
    xsize(4) ysize(2)  ///
	ttext(20 23880 "Baseline"  20 23900 "Contract Period" ) ///
    xline(23886  23914, lpattern(dash) lcolor(black) lwidth(medium))
gr save  "$working_ANALYSIS\results\_legacy_stata\bushmeat_margins_contract_e.gph", replace


*follow-up
margins, dydx(treat) at(sales_date =  (23874(1)23928)) 

marginsplot, ///
	plot1opts(msymbol(O) mcolor("220 38 127") lcolor("220 38 127") msize(tiny)) ///
    title("Wild meat revenue share (%)") ///
	xtitle("") yline(0, lpattern(solid) lcolor(black) lwidth(medsmall)) ///
    xla(23874(14)23930, labsize(vsmall) nogrid ) ///
    yla(-40 "-40%" -30 "-30%" -20 "-20%" -10 "-10%" 0 "0%" 10 "10%" 20 "20%", nogrid) ///
    ytitle("Difference (in %)") ///
    recastci(rarea) ///
    ci1opts(lw(none) fintensity(%40) fcolor("220 38 127%40")) ///
    xsize(4) ysize(2)  ///
	ttext(20 23880 "Baseline"  20 23900 "Contract Period" 20 23921 "Follow-up") ///
    xline(23886  23914, lpattern(dash) lcolor(black) lwidth(medium))
gr save  "$working_ANALYSIS\results\_legacy_stata\bushmeat_margins_follow_up_e.gph", replace


*During contract average and daily treatment effects
gr combine "$working_ANALYSIS/results/_legacy_stata/bushmeat_margins_contract_a.gph" "$working_ANALYSIS/results/_legacy_stata/bushmeat_margins_contract_b.gph" "$working_ANALYSIS/results/_legacy_stata/bushmeat_margins_contract_e.gph" , rows(1) title("{bf: B} Daily treatment effects") xsize(4) ysize(2) graphregion(margin(0 0 0 0)) 
gr save "$working_ANALYSIS/results/_legacy_stata/daily_contract_ATE.gph", replace

*CONTRACT PERIOD: COMBINE
gr combine "$working_ANALYSIS/results/_legacy_stata/main_ATE_phases_contract.gph" "$working_ANALYSIS/results/_legacy_stata/daily_contract_ATE.gph" , rows(2)  xsize(4) ysize(3) scale(1.25) graphregion(margin(small)) 
gr_edit plotregion1.graph2.title.style.editstyle size(medlarge) editcopy
gr_edit plotregion1.graph2.plotregion1.graph1.yaxis1.title.style.editstyle size(small) editcopy
gr_edit plotregion1.graph2.plotregion1.graph1.yaxis1.title.style.editstyle size(medsmall) editcopy
gr_edit plotregion1.graph2.plotregion1.graph2.yaxis1.title.style.editstyle size(medsmall) editcopy
gr_edit plotregion1.graph2.plotregion1.graph3.yaxis1.title.style.editstyle size(medsmall) editcopy
gr_edit plotregion1.graph2.plotregion1.graph1.xaxis1.style.editstyle majorstyle(tickstyle(textstyle(size(small)))) editcopy
gr_edit plotregion1.graph2.plotregion1.graph1.xaxis1.style.editstyle majorstyle(tickstyle(textstyle(size(vsmall)))) editcopy
gr_edit plotregion1.graph1.b1title.style.editstyle size(small) editcopy
gr_edit plotregion1.graph1.plotregion1.subtitle[2].text = {}
gr_edit plotregion1.graph1.plotregion1.subtitle[2].text.Arrpush # Wild meat dishes
gr_edit plotregion1.graph2.plotregion1.graph2.title.text = {}
gr_edit plotregion1.graph2.plotregion1.graph2.title.text.Arrpush # Wild meat dishes
gr_edit plotregion1.graph1.plotregion1.subtitle[1].style.editstyle size(medium) editcopy
gr_edit plotregion1.graph2.plotregion1.graph1.title.style.editstyle size(medium) editcopy
gr_edit plotregion1.graph2.plotregion1.graph2.title.style.editstyle size(medium) editcopy
gr_edit plotregion1.graph2.plotregion1.graph3.title.style.editstyle size(medium) editcopy
gr save "$working_ANALYSIS/results/_legacy_stata/bushmeat_margins_contract_effects.gph", replace
gr export "$working_ANALYSIS/results/_legacy_stata/bushmeat_margins_contract_effects.png", replace width(4000)


*Follow-up average and daily treatment effects
gr combine "$working_ANALYSIS/results/_legacy_stata/bushmeat_margins_follow_up_a.gph" "$working_ANALYSIS/results/_legacy_stata/bushmeat_margins_follow_up_b.gph" "$working_ANALYSIS/results/_legacy_stata/bushmeat_margins_follow_up_e.gph" , rows(1) title("{bf: B} Daily treatment effects") xsize(4) ysize(2) graphregion(margin(0 0 0 0)) 
gr save "$working_ANALYSIS/results/_legacy_stata/daily_follow_up_ATE.gph", replace

*Follow-up PERIOD: COMBINE
gr combine "$working_ANALYSIS/results/_legacy_stata/main_ATE_phases_follow_up.gph" "$working_ANALYSIS/results/_legacy_stata/daily_follow_up_ATE.gph" ,  rows(2)  xsize(4) ysize(3) scale(1.25) graphregion(margin(small)) 
gr_edit plotregion1.graph2.title.style.editstyle size(medlarge) editcopy
gr_edit plotregion1.graph2.plotregion1.graph1.yaxis1.title.style.editstyle size(small) editcopy
gr_edit plotregion1.graph2.plotregion1.graph1.yaxis1.title.style.editstyle size(medsmall) editcopy
gr_edit plotregion1.graph2.plotregion1.graph2.yaxis1.title.style.editstyle size(medsmall) editcopy
gr_edit plotregion1.graph2.plotregion1.graph3.yaxis1.title.style.editstyle size(medsmall) editcopy
gr_edit plotregion1.graph2.plotregion1.graph1.xaxis1.style.editstyle majorstyle(tickstyle(textstyle(size(small)))) editcopy
gr_edit plotregion1.graph2.plotregion1.graph1.xaxis1.style.editstyle majorstyle(tickstyle(textstyle(size(vsmall)))) editcopy
gr_edit plotregion1.graph1.b1title.style.editstyle size(small) editcopy
gr_edit plotregion1.graph1.plotregion1.subtitle[2].text = {}
gr_edit plotregion1.graph1.plotregion1.subtitle[2].text.Arrpush # Wild meat dishes
gr_edit plotregion1.graph2.plotregion1.graph2.title.text = {}
gr_edit plotregion1.graph2.plotregion1.graph2.title.text.Arrpush # Wild meat dishes
gr_edit plotregion1.graph1.plotregion1.subtitle[1].style.editstyle size(medium) editcopy
gr_edit plotregion1.graph2.plotregion1.graph1.title.style.editstyle size(medium) editcopy
gr_edit plotregion1.graph2.plotregion1.graph2.title.style.editstyle size(medium) editcopy
gr_edit plotregion1.graph2.plotregion1.graph3.title.style.editstyle size(medium) editcopy
gr save "$working_ANALYSIS/results/_legacy_stata/bushmeat_margins_follow_up_effects.gph", replace
gr export "$working_ANALYSIS/results/_legacy_stata/bushmeat_margins_follow_up_effects.png", replace width(4000)

*PROFIT COMPARISON

mixed daily_profit_w i.treat##i.week_number `=cond("$PRE_COV"=="1","pre_daily_profit_w","")' || maquis_id: treat , vce(cluster maquis_id)
margins, dydx(treat) at(week_number =  (1(1)8)) 


mixed daily_profit_w i.treat##i.sales_date `=cond("$PRE_COV"=="1","pre_daily_profit_w","")' || maquis_id: , vce(cluster maquis_id)
margins, dydx(treat) at(sales_date =  (23874(1)23928)) 

marginsplot, ///
	plot1opts(msymbol(O) mcolor("220 38 127") lcolor("220 38 127") msize(tiny)) ///
	xtitle("") yline(0, lpattern(solid) lcolor(black) lwidth(medsmall)) ///
	title("{bf: B} Daily treatment effects") ///
    xla(23874(14)23930, labsize(vsmall) nogrid ) ///
    yla(-40(10)40, format(%12.0fc) nogrid) ///
    ytitle("Difference (EUR)") ///
    recastci(rarea) ///
    ci1opts(lw(none) fintensity(%40) fcolor("220 38 127%40")) ///
    xsize(4) ysize(2) ///
	ttext(37 23880 "Baseline"  35 23900 "Contract Period" 35 23921 "Follow-up") ///
    xline(23886  23914, lpattern(dash) lcolor(black) lwidth(medium))
gr save  "$working_ANALYSIS\results\_legacy_stata\bushmeat_margins_f.gph", replace


gr combine "$working_ANALYSIS/results/_legacy_stata/main_ATE_profits.gph" "$working_ANALYSIS/results/_legacy_stata/bushmeat_margins_f.gph" ,  rows(1)  xsize(4) ysize(2) scale(1.25) graphregion(margin(small)) 
gr_edit style.editstyle declared_xsize(5) editcopy
gr_edit gmetric_mult = 1.3
gr_edit plotregion1.graph2.yaxis1.title.style.editstyle size(medium) editcopy
gr_edit plotregion1.graph1.yaxis1.style.editstyle majorstyle(tickstyle(textstyle(size(medlarge)))) editcopy
gr_edit plotregion1.graph2.yaxis1.title.style.editstyle size(medlarge) editcopy
gr_edit plotregion1.graph1.title.style.editstyle size(large) editcopy
gr_edit plotregion1.graph2.title.style.editstyle size(large) editcopy
gr_edit plotregion1.graph2.plotregion1.textbox1.DragBy 1.828712084614431 -.2902251185030356
gr_edit plotregion1.graph2.plotregion1.textbox1.style.editstyle size(medium) editcopy
gr_edit plotregion1.graph2.plotregion1.textbox2.style.editstyle size(medium) editcopy
gr_edit plotregion1.graph2.plotregion1.textbox3.style.editstyle size(medium) editcopy
gr_edit plotregion1.graph2.xaxis1.style.editstyle majorstyle(tickstyle(textstyle(size(medsmall)))) editcopy
gr_edit plotregion1.graph1.xaxis1.style.editstyle majorstyle(tickstyle(textstyle(size(medsmall)))) editcopy
gr_edit plotregion1.graph2.style.editstyle margin(tiny) editcopy
gr_edit plotregion1.graph2.title.style.editstyle size(vlarge) editcopy
gr_edit plotregion1.graph1.title.style.editstyle size(vlarge) editcopy
gr save "$working_ANALYSIS/results/_legacy_stata/bushmeat_margins_profits.gph", replace
gr export "$working_ANALYSIS/results/_legacy_stata/bushmeat_margins_profits.png", replace width(4000)


** PANEL C: RELATIVE BUSHMEAT DISH SALES
mixed bushmeat_sales_share_w i.treat##i.week_number `=cond("$PRE_COV"=="1","pre_bushmeat_sales_share_w","")' || maquis_id: treat , vce(cluster maquis_id)
margins, dydx(treat) at(week_number =  (1(1)8)) 

mixed bushmeat_sales_share_w i.treat##i.sales_date `=cond("$PRE_COV"=="1","pre_bushmeat_sales_share_w","")' || maquis_id: treat, vce(cluster maquis_id)
margins, dydx(treat) at(sales_date =  (23874(1)23928)) 

marginsplot, ///
	plot1opts(msymbol(O) mcolor("220 38 127") lcolor("220 38 127") msize(tiny)) ///
    title("{bf: C} WM Sales Share") ///
	xtitle("") yline(0, lpattern(solid) lcolor(black) lwidth(medsmall)) ///
    xla(23874(14)23930, labsize(vsmall) nogrid ) ///
    yla(-30 "-30%" -20 "-20%" -10 "-10%" 0 "0%" 10 "10%" 20 "20%", nogrid) ///
    ytitle("Difference (in %)") ///
    recastci(rarea) ///
    ci1opts(lw(none) fintensity(%40) fcolor("220 38 127%40")) ///
    xsize(3) ysize(2) ///
	ttext(15 23880 "Baseline"  15 23900 "Contract Period" 15 23921 "Follow-up") ///
    xline(23886  23914, lpattern(dash) lcolor(black) lwidth(medium))
gr save  "$working_ANALYSIS\results\_legacy_stata\bushmeat_margins_c.gph", replace



**D: Wild meat revenue
mixed total_bushmeat_revenue_w i.treat##i.week_number `=cond("$PRE_COV"=="1","pre_total_bushmeat_revenue_w","")' || maquis_id: treat , vce(cluster maquis_id)
margins, dydx(treat) at(week_number =  (1(1)8)) 

mixed total_bushmeat_revenue_w i.treat##i.sales_date `=cond("$PRE_COV"=="1","pre_total_bushmeat_revenue_w","")' || maquis_id: treat, vce(cluster maquis_id)
*Contract
margins, dydx(treat) at(sales_date =  (23874(1)23914)) 

marginsplot, ///
	plot1opts(msymbol(O) mcolor("220 38 127") lcolor("220 38 127") msize(tiny)) ///
    title("WM Revenue") ///
	xtitle("") yline(0, lpattern(solid) lcolor(black) lwidth(medsmall)) ///
    xla(23874(14)23916, labsize(vsmall) nogrid ) ///
    legend(order(3 "Control" 4 "Treatment")) ///
    yla(-60(10)20, format(%12.0fc) nogrid) ///
    ytitle("Difference (EUR)") ///
    recastci(rarea) ///
    ci1opts(lw(none) fintensity(%40) fcolor("220 38 127%40")) ///
    xsize(3) ysize(2) ///
	ttext(20 23880 "Baseline"  20 23900 "Contract Period" ) ///
    xline(23886  23914, lpattern(dash) lcolor(black) lwidth(medium))
gr save  "$working_ANALYSIS\results\_legacy_stata\bushmeat_margins_contract_d.gph", replace

*Follow-up
margins, dydx(treat) at(sales_date =  (23874(1)23928)) 

marginsplot, ///
	plot1opts(msymbol(O) mcolor("220 38 127") lcolor("220 38 127") msize(tiny)) ///
    title("WM Revenue") ///
	xtitle("") yline(0, lpattern(solid) lcolor(black) lwidth(medsmall)) ///
    xla(23874(14)23930, labsize(vsmall) nogrid ) ///
    legend(order(3 "Control" 4 "Treatment")) ///
    yla(-60(10)20, format(%12.0fc) nogrid) ///
    ytitle("Difference (EUR)") ///
    recastci(rarea) ///
    ci1opts(lw(none) fintensity(%40) fcolor("220 38 127%40")) ///
    xsize(3) ysize(2) ///
	ttext(20 23880 "Baseline"  20 23900 "Contract Period" 20 23921 "Follow-up") ///
    xline(23886  23914, lpattern(dash) lcolor(black) lwidth(medium))
gr save  "$working_ANALYSIS\results\_legacy_stata\bushmeat_margins_follow_up_d.gph", replace
}
else di as text "SLOW != 1: daily margins plots skipped (bushmeat_margins_*.png not rebuilt)"


** 






*Robustness checks
*Tobit
rename pre_total_bushmeat_sold_w pre_outcome
eststo bushmeat_tobit1: tobit total_bushmeat_sold_w i.treat##i.phase_num `=cond("$PRE_COV"=="1","pre_outcome","")' ,  ll(0) vce(cluster maquis_id)
rename pre_outcome pre_total_bushmeat_sold_w 

rename pre_bushmeat_sales_share_w pre_outcome
eststo bushmeat_tobit2: tobit bushmeat_sales_share_w i.treat##i.phase_num `=cond("$PRE_COV"=="1","pre_outcome","")' ,  ll(0) vce(cluster maquis_id)
rename pre_outcome pre_bushmeat_sales_share_w 

rename pre_total_bushmeat_revenue_w pre_outcome
eststo bushmeat_tobit3: tobit total_bushmeat_revenue_w i.treat##i.phase_num `=cond("$PRE_COV"=="1","pre_outcome","")', ll(0) vce(cluster maquis_id)
rename pre_outcome pre_total_bushmeat_revenue_w 

rename pre_bushmeat_revenue_share_w pre_outcome
eststo bushmeat_tobit4: tobit bushmeat_revenue_share_w i.treat##i.phase_num `=cond("$PRE_COV"=="1","pre_outcome","")', ll(0) vce(cluster maquis_id)
rename pre_outcome pre_bushmeat_revenue_share_w 

rename pre_daily_profit_w pre_outcome
eststo bushmeat_tobit5: tobit daily_profit_w i.treat##i.phase_num `=cond("$PRE_COV"=="1","pre_outcome","")', ll(0) vce(cluster maquis_id)
rename pre_outcome pre_daily_profit_w 

esttab bushmeat_tobit1 bushmeat_tobit2 bushmeat_tobit3 bushmeat_tobit4 bushmeat_tobit5  using "$working_ANALYSIS\results\tables\DiD_tobit.rtf", keep( 1.treat 2.phase_num 3.phase_num 1.treat#2.phase_num  1.treat#3.phase_num  pre_outcome _cons, relax) label se(%4.2f) transform(ln*: exp(@) exp(@)) mtitles( "Bushmeat Sales" "Bushmeat Sales Share" "Bushmeat Revenue (EUR)" "Bushmeat Revenue Share" "Total Profit (EUR)") b(%4.2f)  star(* 0.05 ** 0.01 *** 0.001) varlabels(,elist(weight:_cons "{break}{hline @width}")) stats(N N_clust, labels("Days" "Maquis") fmt(%4.0f %4.0f)) nonotes addnotes("Notes:  Standard errors in parentheses: * p < 0.05, ** p < 0.01, *** p < 0.001.")  replace 



*robustness checks
*cluster (pairs) bootstrap SE, resampling maquis with replacement
* NOTE: this is a nonparametric pairs cluster bootstrap, NOT a wild cluster
* bootstrap. A true wild cluster bootstrap (boottest, Rademacher weights) is
* implemented separately in 02_robustness_wcb.do on the FE analogue.
* Note: idcluster(newid) creates unique IDs when bootstrap resamples the same
* maquis multiple times, avoiding "repeated time values within panel" error (r(451))
xtset, clear
* Slow (6 x 100 mixed-model replications, ~30 min). Output DiD_clusterbootstrap_SE.rtf is not
* cited in the manuscript or SI; runs only with global SLOW = 1 (run.do; decisions.md 2026-10-19).
if "$SLOW" == "1" {
rename pre_sold_bushmeat_today_w pre_outcome
cap drop newid
eststo bushmeat0_BS:bootstrap, reps(100) seed(12345) cluster(maquis_id) idcluster(newid): mixed sold_bushmeat_today100 i.treat##i.phase_num `=cond("$PRE_COV"=="1","pre_outcome","")' || newid: treat , vce(robust)  
rename pre_outcome pre_sold_bushmeat_today_w

rename pre_total_bushmeat_sold_w pre_outcome
cap drop newid
eststo bushmeat1_BS:bootstrap, reps(100) seed(12345) cluster(maquis_id) idcluster(newid): mixed total_bushmeat_sold_w i.treat##i.phase_num `=cond("$PRE_COV"=="1","pre_outcome","")' || newid: treat , vce(robust)
rename pre_outcome pre_total_bushmeat_sold_w

rename pre_bushmeat_sales_share_w pre_outcome
cap drop newid
eststo bushmeat2_BS:bootstrap, reps(100) seed(12345) cluster(maquis_id) idcluster(newid): mixed bushmeat_sales_share_w i.treat##i.phase_num `=cond("$PRE_COV"=="1","pre_outcome","")' || newid: treat,  vce(robust)
rename pre_outcome pre_bushmeat_sales_share_w

rename pre_total_bushmeat_revenue_w pre_outcome
cap drop newid
eststo bushmeat3_BS:bootstrap, reps(100) seed(12345) cluster(maquis_id) idcluster(newid): mixed daily_bush_revenue_eur i.treat##i.phase_num `=cond("$PRE_COV"=="1","pre_outcome","")' || newid: treat,  vce(robust)
rename pre_outcome pre_total_bushmeat_revenue_w

rename pre_bushmeat_revenue_share_w pre_outcome
cap drop newid
eststo bushmeat4_BS:bootstrap, reps(100) seed(12345) cluster(maquis_id) idcluster(newid): mixed bushmeat_revenue_share_w i.treat##i.phase_num `=cond("$PRE_COV"=="1","pre_outcome","")' || newid: treat,  vce(robust)
rename pre_outcome pre_bushmeat_revenue_share_w

rename pre_daily_profit_w pre_outcome
cap drop newid
eststo bushmeat5_BS:bootstrap, reps(100) seed(12345) cluster(maquis_id) idcluster(newid): mixed daily_profit_eur i.treat##i.phase_num `=cond("$PRE_COV"=="1","pre_outcome","")' || newid: treat,  vce(robust)
rename pre_outcome pre_daily_profit_w

esttab bushmeat0_BS bushmeat1_BS bushmeat2_BS bushmeat3_BS bushmeat4_BS bushmeat5_BS  using "$working_ANALYSIS\results\tables\DiD_clusterbootstrap_SE.rtf", keep( 1.treat 2.phase_num 3.phase_num 1.treat#2.phase_num  1.treat#3.phase_num  _cons) label se(%4.2f) transform(ln*: exp(@) exp(@))mtitles("Any bushmeat?" "Bushmeat Sales" "Bushmeat Sales Share" "Bushmeat Revenue (EUR)" "Bushmeat Revenue Share" "Total Profit (EUR)") b(%4.2f)  star(* 0.05 ** 0.01 *** 0.001) varlabels(,elist(weight:_cons "{break}{hline @width}")) stats(N N_clust, labels("Days" "Maquis") fmt(%4.0f %4.0f)) nonotes addnotes("Notes:  Standard errors in parentheses, from a nonparametric cluster (pairs) bootstrap resampling maquis with replacement (100 replications): * p < 0.05, ** p < 0.01, *** p < 0.001.")  replace
}
else di as text "SLOW != 1: cluster (pairs) bootstrap skipped (DiD_clusterbootstrap_SE.rtf not rebuilt)"


*Collapse to weekly data (~8 observations per maquis)
preserve 
collapse (mean) sold_bushmeat_today100 total_bushmeat_sold_w bushmeat_sales_share_w daily_bush_revenue_eur bushmeat_revenue_share_w daily_profit_eur pre_sold_bushmeat_today_w pre_total_bushmeat_sold_w pre_bushmeat_sales_share_w pre_total_bushmeat_revenue_w pre_bushmeat_revenue_share_w pre_daily_profit_w phase_num, by(week_number treat  maquis_id)

rename pre_sold_bushmeat_today_w pre_outcome
eststo bushmeat0_weekly: mixed sold_bushmeat_today100 i.treat##i.phase_num `=cond("$PRE_COV"=="1","pre_outcome","")' || maquis_id: treat , vce(cluster maquis_id)
rename pre_outcome pre_sold_bushmeat_today_w 

rename pre_total_bushmeat_sold_w pre_outcome
eststo bushmeat1_weekly: mixed total_bushmeat_sold_w i.treat##i.phase_num `=cond("$PRE_COV"=="1","pre_outcome","")' || maquis_id: treat , vce(cluster maquis_id)
rename pre_outcome pre_total_bushmeat_sold_w 

rename pre_bushmeat_sales_share_w pre_outcome
eststo bushmeat2_weekly: mixed bushmeat_sales_share_w i.treat##i.phase_num `=cond("$PRE_COV"=="1","pre_outcome","")' || maquis_id: treat,  vce(cluster maquis_id)
rename pre_outcome pre_bushmeat_sales_share_w 

rename pre_total_bushmeat_revenue_w pre_outcome
eststo bushmeat3_weekly: mixed daily_bush_revenue_eur i.treat##i.phase_num `=cond("$PRE_COV"=="1","pre_outcome","")' || maquis_id: treat,  vce(cluster maquis_id)
rename pre_outcome pre_total_bushmeat_revenue_w 

rename pre_bushmeat_revenue_share_w pre_outcome
eststo bushmeat4_weekly: mixed bushmeat_revenue_share_w i.treat##i.phase_num `=cond("$PRE_COV"=="1","pre_outcome","")' || maquis_id: treat,  vce(cluster maquis_id)
rename pre_outcome pre_bushmeat_revenue_share_w 

rename pre_daily_profit_w pre_outcome
eststo bushmeat5_weekly: mixed daily_profit_eur i.treat##i.phase_num `=cond("$PRE_COV"=="1","pre_outcome","")' || maquis_id: treat,  vce(cluster maquis_id)
rename pre_outcome pre_daily_profit_w 
restore

esttab bushmeat0_weekly bushmeat1_weekly bushmeat2_weekly bushmeat3_weekly bushmeat4_weekly bushmeat5_weekly  using "$working_ANALYSIS\results\tables\DiD_collapse_weeks.rtf", keep( 1.treat 2.phase_num 3.phase_num 1.treat#2.phase_num  1.treat#3.phase_num  _cons) label se(%4.2f) transform(ln*: exp(@) exp(@)) mtitles("Any bushmeat?" "Bushmeat Sales" "Bushmeat Sales Share" "Bushmeat Revenue (EUR)" "Bushmeat Revenue Share" "Total Profit (EUR)") b(%4.2f)  star(* 0.05 ** 0.01 *** 0.001) varlabels(,elist(weight:_cons "{break}{hline @width}")) stats(N N_clust, labels("Days" "Maquis") fmt(%4.0f %4.0f)) nonotes addnotes("Notes:  Standard errors in parentheses: * p < 0.05, ** p < 0.01, *** p < 0.001.")  replace

*TEX twin for manuscript inclusion (Table S6)
esttab bushmeat0_weekly bushmeat1_weekly bushmeat2_weekly bushmeat3_weekly bushmeat4_weekly bushmeat5_weekly  using "$working_ANALYSIS\results\tables\did_collapse_weeks.tex", keep( 1.treat 2.phase_num 3.phase_num 1.treat#2.phase_num  1.treat#3.phase_num pre_outcome _cons, relax) drop(lns*: atr*: lnsig_e:, relax) eqlabels(none) label se(%4.2f) coeflabels(1.treat "$LAB_T" 2.phase_num "$LAB_CON" 3.phase_num "$LAB_POST" 1.treat#2.phase_num "$LAB_T $\times$ $LAB_CON" 1.treat#3.phase_num "$LAB_T $\times$ $LAB_POST" pre_outcome "$LAB_PREMEAN" _cons "Constant") mtitles("Any wild meat sale (pp)" "Wild meat dishes per day" "Wild meat share of dishes (pp)" "Wild meat revenue (EUR)" "Wild meat share of revenue (pp)" "Daily profit (EUR)") b(%4.2f)  star(* 0.05 ** 0.01 *** 0.001) stats(N N_clust, labels("Observations (restaurant-weeks)" "Clusters (restaurants)") fmt(%4.0f %4.0f)) nonotes booktabs replace


*Collapse to phase data (3 observations per maquis)
preserve 
collapse (mean) sold_bushmeat_today100 total_bushmeat_sold_w bushmeat_sales_share_w daily_bush_revenue_eur bushmeat_revenue_share_w daily_profit_eur pre_sold_bushmeat_today_w pre_total_bushmeat_sold_w pre_bushmeat_sales_share_w pre_total_bushmeat_revenue_w pre_bushmeat_revenue_share_w pre_daily_profit_w , by(phase_num treat  maquis_id)

* Persist the collapsed phase data so 04_export_estimates_for_R.do can rebuild
* the phase-effect CSVs for the R figures from the exact same inputs.
save "$working_ANALYSIS/processed/phase_collapsed.dta", replace

rename pre_sold_bushmeat_today_w pre_outcome
eststo bushmeat0_phases: mixed sold_bushmeat_today100 i.treat##i.phase_num `=cond("$PRE_COV"=="1","pre_outcome","")' || maquis_id: treat , vce(cluster maquis_id)
rename pre_outcome pre_sold_bushmeat_today_w 

rename pre_total_bushmeat_sold_w pre_outcome
eststo bushmeat1_phases: mixed total_bushmeat_sold_w i.treat##i.phase_num `=cond("$PRE_COV"=="1","pre_outcome","")' || maquis_id: treat , vce(cluster maquis_id)
rename pre_outcome pre_total_bushmeat_sold_w 

rename pre_bushmeat_sales_share_w pre_outcome
eststo bushmeat2_phases: mixed bushmeat_sales_share_w i.treat##i.phase_num `=cond("$PRE_COV"=="1","pre_outcome","")' || maquis_id: treat,  vce(cluster maquis_id)
rename pre_outcome pre_bushmeat_sales_share_w 

rename pre_total_bushmeat_revenue_w pre_outcome
eststo bushmeat3_phases: mixed daily_bush_revenue_eur i.treat##i.phase_num `=cond("$PRE_COV"=="1","pre_outcome","")' || maquis_id: treat,  vce(cluster maquis_id)
rename pre_outcome pre_total_bushmeat_revenue_w 

rename pre_bushmeat_revenue_share_w pre_outcome
eststo bushmeat4_phases: mixed bushmeat_revenue_share_w i.treat##i.phase_num `=cond("$PRE_COV"=="1","pre_outcome","")' || maquis_id: treat,  vce(cluster maquis_id)
rename pre_outcome pre_bushmeat_revenue_share_w 

rename pre_daily_profit_w pre_outcome
eststo bushmeat5_phases: mixed daily_profit_eur i.treat##i.phase_num `=cond("$PRE_COV"=="1","pre_outcome","")' || maquis_id: treat,  vce(cluster maquis_id)
rename pre_outcome pre_daily_profit_w 

restore

esttab bushmeat0_phases bushmeat1_phases bushmeat2_phases bushmeat3_phases bushmeat4_phases bushmeat5_phases  using "$working_ANALYSIS\results\tables\DiD_collapse_phases.rtf", keep( 1.treat 2.phase_num 3.phase_num 1.treat#2.phase_num  1.treat#3.phase_num  _cons) label se(%4.2f) transform(ln*: exp(@) exp(@)) mtitles("Any bushmeat?" "Bushmeat Sales" "Bushmeat Sales Share" "Bushmeat Revenue (EUR)" "Bushmeat Revenue Share" "Total Profit (EUR)") b(%4.2f)  star(* 0.05 ** 0.01 *** 0.001) varlabels(,elist(weight:_cons "{break}{hline @width}")) stats(N N_clust, labels("Days" "Maquis") fmt(%4.0f %4.0f)) nonotes addnotes("Notes:  Standard errors in parentheses: * p < 0.05, ** p < 0.01, *** p < 0.001.")  replace

*TEX twin for manuscript inclusion (Table S7)
esttab bushmeat0_phases bushmeat1_phases bushmeat2_phases bushmeat3_phases bushmeat4_phases bushmeat5_phases  using "$working_ANALYSIS\results\tables\did_collapse_phases.tex", keep( 1.treat 2.phase_num 3.phase_num 1.treat#2.phase_num  1.treat#3.phase_num pre_outcome _cons, relax) drop(lns*: atr*: lnsig_e:, relax) eqlabels(none) label se(%4.2f) coeflabels(1.treat "$LAB_T" 2.phase_num "$LAB_CON" 3.phase_num "$LAB_POST" 1.treat#2.phase_num "$LAB_T $\times$ $LAB_CON" 1.treat#3.phase_num "$LAB_T $\times$ $LAB_POST" pre_outcome "$LAB_PREMEAN" _cons "Constant") mtitles("Any wild meat sale (pp)" "Wild meat dishes per day" "Wild meat share of dishes (pp)" "Wild meat revenue (EUR)" "Wild meat share of revenue (pp)" "Daily profit (EUR)") b(%4.2f)  star(* 0.05 ** 0.01 *** 0.001) stats(N N_clust, labels("Observations (restaurant-phases)" "Clusters (restaurants)") fmt(%4.0f %4.0f)) nonotes booktabs replace


**EOF


