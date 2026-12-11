*-----------------------------------------------
* 02_analysis_inspection_concordance.do
* Concordance of mystery-shopper inspections with the self-reported accounting
* records of poster + compensation restaurants (IS comment, 2026-11-20: report
* honestly that the two sources do not coincide on the violation days).
*
* INPUT:  ../field_operations/orga/assistants/05_monitoring/Inspection_maquis.xlsx
*           (only column A for the day headers "MERCREDI 18.06" etc., B = maquis_id
*            and I = "Respect for stopping" are read; names and phone numbers in
*            columns D, F, G are never imported. Column A also holds inspector
*            names on data rows; they are dropped right after the date is parsed.)
*         processed/fieldexperiment_daily.dta (main wild meat definition, BUSHMEAT_DEF)
* OUTPUT: results/estimates/inspection_concordance.csv (aggregates only)
*-----------------------------------------------

if "$working_ANALYSIS" == "" {
    local sd = c(pwd)
    global working_ANALYSIS "`sd'"
}

* --- inspections -----------------------------------------------------------------
* The inspection sheet also lists inspector, restaurant and contact names and phone numbers. The full run reduces
* it to three columns (restaurant, date, violation) and saves them as processed/inspections.dta; the public
* replication run (2026-12-10) reads that released file instead of the sheet.
if "$PUBLIC" != "1" {
import excel using "$working_ANALYSIS/../field_operations/orga/assistants/05_monitoring/Inspection_maquis.xlsx", ///
    cellrange(A2) allstring clear
keep A B I
gen int day = .
replace day = 18 if strpos(upper(A), "MERCREDI") > 0
replace day = 19 if strpos(upper(A), "JEUDI") > 0
replace day = 20 if strpos(upper(A), "VENDREDI") > 0
replace day = day[_n-1] if missing(day) & _n > 1
drop A
destring B, gen(maquis_id) force
drop if missing(maquis_id)
gen int sales_date = mdy(6, day, 2025)
format sales_date %td
gen byte violation = lower(strtrim(I)) == "non"
assert inlist(lower(strtrim(I)), "oui", "non")
keep maquis_id sales_date violation
save "$working_ANALYSIS/processed/inspections.dta", replace
}
use "$working_ANALYSIS/processed/inspections.dta", clear
assert _N == 99
assert !missing(sales_date)
tempfile insp
save `insp'

* --- accounting (poster + compensation, all recorded days) ----------------------
use maquis_id sales_date treat phase_num sold_bushmeat_today total_bushmeat_sold est_sample ///
    using "$working_ANALYSIS/processed/fieldexperiment_daily.dta", clear
keep if treat == 1
tempfile acc
save `acc'

* contract-period self-reports (phase_num 2 = contract)
keep if phase_num == 2
quietly count
local c_days = r(N)
quietly count if sold_bushmeat_today == 1
local c_sale_days = r(N)
quietly summarize total_bushmeat_sold
local c_dishes = r(sum)
quietly levelsof maquis_id if sold_bushmeat_today == 1
local c_sale_rest : word count `r(levels)'
quietly levelsof maquis_id
local c_rest : word count `r(levels)'

* --- restaurants still under contract on the inspection days (IS 2026-12-07) -------
* The sheet records three "compliant" visits on 18-20 June for every P+C restaurant,
* including 593 (closed in week 1, no records) and 480 / 585 (accounting and contract
* ended after two contract weeks). Those visits cannot be contract checks and are
* excluded; their number is exported. Rule: last accounting record in the final
* contract week (from 16 June), the same rule as 01_8_contract_payments.do.
use `acc', clear
collapse (max) last_day = sales_date, by(maquis_id)
gen byte under_contract = last_day >= td(16jun2025)
keep maquis_id under_contract
tempfile uc
save `uc'

* --- match on restaurant and date ------------------------------------------------
use `insp', clear
quietly count
local n_insp_all = r(N)
quietly levelsof maquis_id
local n_insp_rest_all : word count `r(levels)'
merge m:1 maquis_id using `uc', keep(master match) nogenerate
replace under_contract = 0 if missing(under_contract)
quietly levelsof maquis_id if !under_contract
assert r(r) == 3                                 // three restaurants inspected after their contract had ended
* field ids (593 closed in week 1; 480 and 585 ended about 8 June); the public data carry release ids instead
if "$PUBLIC" != "1" assert "`r(levels)'" == "480 585 593"
quietly count if !under_contract & violation
assert r(N) == 0
quietly count if !under_contract
local n_insp_excl = r(N)
keep if under_contract
drop under_contract
quietly summarize sales_date
local d_first = r(min)
local d_last  = r(max)
quietly levelsof maquis_id
local n_insp_rest : word count `r(levels)'
merge 1:1 maquis_id sales_date using `acc', keep(master match)
gen byte matched = _merge == 3
drop _merge
gen byte matched_contract = matched & phase_num == 2

quietly count
local n_insp = r(N)
quietly count if violation
local n_viol = r(N)
quietly count if matched
local n_match = r(N)
quietly count if matched_contract
local n_match_c = r(N)
quietly count if matched & violation & sold_bushmeat_today == 0
local viol_not_recorded = r(N)
quietly count if matched & violation & sold_bushmeat_today == 1
local viol_recorded = r(N)
quietly count if matched & !violation & sold_bushmeat_today == 1
local rec_not_seen = r(N)
quietly count if matched & (violation | sold_bushmeat_today == 1)
local any_src = r(N)
quietly count if matched & violation == (sold_bushmeat_today == 1)
local agree = r(N)

* --- export (aggregates only) -------------------------------------------------------
clear
input str48 metric double value
"inspections" .
"inspected_restaurants" .
"inspection_first_day" .
"inspection_last_day" .
"inspection_violations" .
"inspections_matched_accounting_day" .
"inspections_matched_contract_day" .
"violation_seen_not_recorded" .
"violation_seen_and_recorded" .
"recorded_sale_not_seen" .
"matched_days_agree" .
"matched_days_violation_either_source" .
"combined_compliance_matched_pct" .
"contract_days_pc" .
"contract_days_with_sale_pc" .
"contract_dishes_recorded_pc" .
"contract_restaurants_pc" .
"contract_restaurants_with_sale_pc" .
"accounting_compliance_pct" .
"inspections_recorded_all" .
"inspected_restaurants_all" .
"inspections_excluded_not_under_contract" .
end
replace value = `n_insp'              in 1
replace value = `n_insp_rest'         in 2
replace value = `d_first'             in 3
replace value = `d_last'              in 4
replace value = `n_viol'              in 5
replace value = `n_match'             in 6
replace value = `n_match_c'           in 7
replace value = `viol_not_recorded'   in 8
replace value = `viol_recorded'       in 9
replace value = `rec_not_seen'        in 10
replace value = `agree'               in 11
replace value = `any_src'             in 12
replace value = 100 * (1 - `any_src' / `n_match') in 13
replace value = `c_days'              in 14
replace value = `c_sale_days'         in 15
replace value = `c_dishes'            in 16
replace value = `c_rest'              in 17
replace value = `c_sale_rest'         in 18
replace value = 100 * (1 - `c_sale_days' / `c_days') in 19
replace value = `n_insp_all'          in 20
replace value = `n_insp_rest_all'     in 21
replace value = `n_insp_excl'         in 22
list, noobs separator(0)
export delimited using "$working_ANALYSIS/results/estimates/inspection_concordance.csv", replace
di "MARKER_DONE"
