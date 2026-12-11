*-----------------------------------------------
* 01_8_contract_payments.do
* As-paid contract compensation and contract exposure per poster + compensation
* restaurant, for the cost-effectiveness calculation (02_robustness_ce_sensitivity.do).
*
* INPUT:  ../field_operations/payment_receipts/maquis_list_for_payments (1).xlsx
*           (field payment sheet kept by the coordinator; only columns A = maquis_id,
*            L = Treatment and N-Q = contract payment dates are read. Names and phone
*            numbers in the other columns are never imported.)
*         processed/fieldexperiment_daily.dta (to identify early enders)
* OUTPUT: processed/contract_payments_aspaid.dta / .csv
*           maquis_id contract_cfa contract_weeks post_weeks completer
*
* RULE (decided by IS, 2026-11-20; decisions.md):
*   The sheet has four contract payment columns of 50,000 CFA each (project weeks
*   3, 4, 5, 6 = contract weeks 1-4). The week-6 column is empty for all 56 rows,
*   while the week-6 receipt folder holds 30 transfers, so that column was never
*   filled in. Therefore:
*   - completers (contract not ended early): 4 x 50,000 CFA, 4 contract weeks,
*     2 post-contract weeks;
*   - early enders (accounting stops before the last contract week): paid as the
*     protocol prescribes, 50,000 CFA per contract week WITH accounting records
*     (IS 2026-11-20: "if they didn't provide accounting data they are not paid").
*     Both ended after two weeks, so 100,000 each; contract weeks = 2, post = 0.
*     NOTE: this is the compensation DUE, not necessarily what was transferred.
*     The receipts (local OCR, IDs only) show 4 transfers of 50,500 to 480 and 2 to
*     585; the sheet records 3 for 480. 480's extra 100,000 is not counted.
*   - a restaurant with no contract payment recorded (closed in week 1): 0 / 0 / 0.
*   The 17,500 CFA week-1 and week-8 payments are the two halves of the 35,000 CFA
*   poster payment (both arms). They are not contract compensation. CORRECTION
*   2026-11-25 (IS): they were NOT in the implementation cost, contrary to what this
*   header said before; the 6,187,500 CFA implementation total never contained them
*   (it equals 33 x 187,500, the Feb 2026 per-restaurant implementation cost, which
*   was listed next to "235,000 CFA direct = 200,000 compensation + 35,000 poster").
*   The script now also writes poster_cfa (17,500 per half actually paid: columns
*   M and R) for the cost-effectiveness. 593 and 617 received only the first half.
*-----------------------------------------------

if "$working_ANALYSIS" == "" {
    local sd = c(pwd)
    global working_ANALYSIS "`sd'"
}

* --- early enders from the accounting panel -----------------------------------
* P+C restaurants whose last accounting record falls before the final contract
* week (contract period 26 May - 22 June 2025; final week starts 16 June).
use maquis_id sales_date treat phase_num using "$working_ANALYSIS/processed/fieldexperiment_daily.dta", clear
keep if treat == 1
* contract weeks with at least one accounting record (7-day blocks from 26 May)
gen int cweek = floor((sales_date - td(26may2025)) / 7) + 1 if phase_num == 2
bysort maquis_id cweek: gen byte _first = _n == 1 & !missing(cweek)
collapse (max) last_day = sales_date (sum) weeks_with_data = _first, by(maquis_id)
gen byte early_ender = last_day < td(16jun2025)
keep maquis_id early_ender weeks_with_data
tempfile ee
save `ee'

* --- payment sheet (ID, arm and contract payment columns only) ----------------
import excel using "$working_ANALYSIS/../field_operations/payment_receipts/maquis_list_for_payments (1).xlsx", ///
    sheet("Survey_Maquis Owners") cellrange(A2) allstring clear
keep A L M N O P Q R
rename (A L M N O P Q R) (maquis_id arm poster_w1 pay_w3 pay_w4 pay_w5 pay_w6 poster_w8)
destring maquis_id arm, replace
drop if missing(maquis_id)

* --- poster payment (both arms; 2026-11-25, IS: was missing from the CE) ------
* 35,000 CFA paid in two halves of 17,500: column M (week 1, a payment date) and
* column R (week 8, "Effectue" when paid; otherwise a note, e.g. "Only the first
* payment ..." for 593 and "Did not provide any data" for 617).
replace poster_w1 = strtrim(poster_w1)
replace poster_w8 = strtrim(poster_w8)
gen byte f_poster_w1 = !inlist(poster_w1, "", "x", "None")
gen byte f_poster_w8 = strpos(lower(poster_w8), "effectu") == 1
gen long poster_cfa  = 17500 * (f_poster_w1 + f_poster_w8)
assert f_poster_w1 == 1
assert poster_cfa == 17500 if inlist(maquis_id, 593, 617)
assert poster_cfa == 35000 if !inlist(maquis_id, 593, 617)
quietly summarize poster_cfa if arm == 0
di as result "Poster payments, poster arm: " %12.0fc r(sum) " CFA over " r(N) " restaurants"
quietly summarize poster_cfa if arm == 1
di as result "Poster payments, P+C arm: " %12.0fc r(sum) " CFA over " r(N) " restaurants"
drop poster_w1 poster_w8 f_poster_w1 f_poster_w8

keep if arm == 1
assert _N == 33

foreach v in pay_w3 pay_w4 pay_w5 pay_w6 {
    replace `v' = strtrim(`v')
    gen byte f_`v' = !inlist(`v', "", "x", "None")
}
* the week-6 column is empty for everyone (see RULE)
assert f_pay_w6 == 0
egen byte n_paid = rowtotal(f_pay_w3 f_pay_w4 f_pay_w5)

merge 1:1 maquis_id using `ee', keep(master match) nogenerate
replace early_ender = 0 if missing(early_ender) & n_paid > 0

gen byte completer = n_paid > 0 & early_ender == 0
replace weeks_with_data = 0 if missing(weeks_with_data)
gen long contract_cfa  = cond(completer, 4 * 50000, 50000 * weeks_with_data * (n_paid > 0))
gen byte contract_weeks = cond(completer, 4, cond(n_paid > 0, weeks_with_data, 0))
gen byte post_weeks     = cond(completer, 2, 0)

* guards: the three known non-completers (SI: two ended after two weeks; one
* closed in the first week and received only the week-1 accounting payment)
assert contract_cfa == 0      if maquis_id == 593
assert contract_cfa == 100000 & contract_weeks == 2 if maquis_id == 480
assert contract_cfa == 100000 & contract_weeks == 2 if maquis_id == 585
count if completer
assert r(N) == 30

keep maquis_id contract_cfa contract_weeks post_weeks completer poster_cfa
sort maquis_id
save "$working_ANALYSIS/processed/contract_payments_aspaid.dta", replace
export delimited using "$working_ANALYSIS/processed/contract_payments_aspaid.csv", replace

quietly summarize contract_cfa
di as result "As-paid contract compensation: " %12.0fc r(sum) " CFA over " r(N) " P+C restaurants"
quietly summarize contract_weeks
di as result "Contract restaurant-weeks: " r(sum)
quietly summarize post_weeks
di as result "Post-contract restaurant-weeks: " r(sum)
di "MARKER_DONE"
