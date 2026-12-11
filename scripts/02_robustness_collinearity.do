*-----------------------------------------------
* 02_robustness_collinearity.do
* Collinearity of the five wild meat outcomes at the maquis-phase level
* (Methods, "Choice of outcomes reported in the main text").
* Added 2026-10-16: the statistics were computed ad hoc on 2026-07-29 and no
* script was saved (working-notes/2026-10-16_pipeline_issues.md item 6).
*
* Cells: maquis x phase means, estimation sample (est_sample == 1).
* Outcomes: any sale (x100), dishes/day, dish share, revenue share, wild meat
* revenue (winsorized variants, as in the main specification).
* Statistics: R-squared from an OLS regression of each outcome on the other
* four; correlation of dish share with revenue share; correlation of any sale
* with dishes/day.
*
* INPUT:  processed/fieldexperiment_daily.dta
* OUTPUT: results/estimates/collinearity.csv
* AGGREGATE OUTPUT ONLY.
*-----------------------------------------------

*--- resolve working dir (standalone-safe) ---------------------------------
if "$working_ANALYSIS" == "" {
    local sd = c(pwd)
    global working_ANALYSIS "`sd'"
    capture confirm file "$working_ANALYSIS/processed/fieldexperiment_daily.dta"
    if _rc {
        quietly cd ..
        global working_ANALYSIS "`c(pwd)'"
    }
}
di as text "working_ANALYSIS = $working_ANALYSIS"

version 16
set more off

use "$working_ANALYSIS/processed/fieldexperiment_daily.dta", clear
keep if est_sample == 1
gen double sold100 = sold_bushmeat_today*100
collapse (mean) sold100 total_bushmeat_sold_w bushmeat_sales_share_w ///
    bushmeat_revenue_share_w total_bushmeat_revenue_w, by(maquis_id phase_num treat)
quietly count
local ncells = r(N)
di "maquis x phase cells = `ncells'"

tempname pf
postfile `pf' str40 statistic str40 outcome double value int n_cells ///
    using "$working_ANALYSIS/results/estimates/collinearity.dta", replace

local vs sold100 total_bushmeat_sold_w bushmeat_sales_share_w bushmeat_revenue_share_w total_bushmeat_revenue_w
local l_sold100 "Any sale"
local l_total_bushmeat_sold_w "Dishes/day"
local l_bushmeat_sales_share_w "Dish share"
local l_bushmeat_revenue_share_w "Revenue share"
local l_total_bushmeat_revenue_w "Wild meat revenue"
foreach y of local vs {
    local others : list vs - y
    quietly reg `y' `others'
    di "R2 `y' on the other four = " %6.4f e(r2) " (N = " e(N) ")"
    post `pf' ("R2 on the other four outcomes") ("`l_`y''") (e(r2)) (e(N))
}
quietly corr bushmeat_sales_share_w bushmeat_revenue_share_w
di "corr dish share - revenue share = " %6.4f r(rho)
post `pf' ("Correlation") ("Dish share vs revenue share") (r(rho)) (r(N))
quietly corr sold100 total_bushmeat_sold_w
di "corr any sale - dishes/day = " %6.4f r(rho)
post `pf' ("Correlation") ("Any sale vs dishes/day") (r(rho)) (r(N))
postclose `pf'

use "$working_ANALYSIS/results/estimates/collinearity.dta", clear
export delimited using "$working_ANALYSIS/results/estimates/collinearity.csv", replace
di "COLLINEARITY_DONE"
