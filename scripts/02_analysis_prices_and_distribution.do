*----------------------------------------------------------------------
* 02_analysis_prices_and_distribution.do
*
* Three analyses requested by NS (comments C117, C124, C125, C129):
*   1. Price stability: do wild meat / non-wild meat dish prices change?
*   2. Individual profit distribution + compensation coverage
*   3. Poster-only (within-group) changes from baseline
*
* Reads: fieldexperiment_daily.dta (maquis-day panel)
*        daily_raw_sales.dta (dish-level data with prices)
* Writes: results/estimates/prices_and_distribution.csv
*----------------------------------------------------------------------

* standalone runs only: inside run.do this closed the master log (audit 2026-12-08, B9)
if "$working_ANALYSIS" == "" capture log close _all

* Path guard for standalone execution (pwd is scripts/ in batch mode)
capture confirm file "$working_ANALYSIS/processed/fieldexperiment_daily.dta"
if _rc {
    global working_ANALYSIS: pwd
    capture confirm file "$working_ANALYSIS/processed/fieldexperiment_daily.dta"
    if _rc {
        cd ..
        global working_ANALYSIS: pwd
        capture confirm file "$working_ANALYSIS/processed/fieldexperiment_daily.dta"
        if _rc {
            display as error "Cannot resolve analysis root"
            exit 601
        }
    }
}

if "$CFA_PER_EUR" == "" global CFA_PER_EUR = 655.957

log using "$working_ANALYSIS/scripts/logs/02_prices_distribution_`=string(clock("`c(current_date)' `c(current_time)'", "DMYhms"), "%tcCCYYNNDD_HHMMss")'.log", replace name(prices)

* Output collector
tempname pf
tempfile pffile
postfile `pf' str60 analysis str60 metric double estimate double se double ci_lo double ci_hi double p int N str40 note using `pffile', replace


* ======================================================================
* PART 1: PRICE STABILITY
* ======================================================================
* Use dish-level data to check average dish prices by type and arm

* Estimation-sample flag by maquis (2026-10-16): maquis without baseline days
* (279) have no pre-period price and are excluded so the price figures and
* tests describe the 53-maquis estimation sample.
use maquis_id has_baseline using "$working_ANALYSIS/processed/fieldexperiment_daily.dta", clear
bys maquis_id: keep if _n == 1
tempfile estflag
save `estflag'

use "$working_ANALYSIS/processed/daily_raw_sales.dta", clear
merge m:1 maquis_id using `estflag', keep(master match) nogen
keep if has_baseline == 1

* treatment is a string in this file — encode before collapse
tab treatment
encode treatment, gen(treat_num)
tab treat_num, nol
* treat_num will survive collapse as a by-variable

* Merge phase info
merge m:1 day_id using "$working_ANALYSIS/processed/daily_raw_summary.dta", ///
    keepusing(sales_date) nogen

* Reconstruct phase from sales_date (matching 01_6_clean_accounting_data2.do)
gen phase = ""
replace phase = "pre" if sales_date >= date("12may2025", "DMY") & sales_date <= date("25may2025", "DMY")
replace phase = "contract" if sales_date >= date("26may2025", "DMY") & sales_date <= date("22jun2025", "DMY")
replace phase = "post" if sales_date >= date("23jun2025", "DMY") & sales_date <= date("06jul2025", "DMY")

* Only keep observations with valid prices
keep if !missing(price_per_dish) & price_per_dish > 0

* Average price per dish type per maquis per phase
collapse (mean) mean_price = price_per_dish ///
         (count) n_dishes = price_per_dish, ///
    by(maquis_id treat_num is_bushmeat phase)

* Reshape to get pre and contract prices side by side
keep if phase == "pre" | phase == "contract"
* no encode needed — reshape on the string phase directly

* --- Wild meat dish prices ---
preserve
keep if is_bushmeat == 1
reshape wide mean_price n_dishes, i(maquis_id treat_num) j(phase) string
gen price_change_bm = mean_pricecontract - mean_pricepre
gen pct_change_bm = 100 * price_change_bm / mean_pricepre

* DiD on wild meat prices
display "=== Wild meat dish prices: treatment vs poster ==="
ttest price_change_bm, by(treat_num)
local diff = r(mu_2) - r(mu_1)
local se = sqrt(r(sd_1)^2/r(N_1) + r(sd_2)^2/r(N_2))
local p = r(p)
local N = r(N_1) + r(N_2)
post `pf' ("price_stability") ("wm_price_change_did") (`diff') (`se') (`diff' - 1.96*`se') (`diff' + 1.96*`se') (`p') (`N') ("CFA, treatment minus poster")

* Means by group
sum price_change_bm if treat_num == 1
local m_poster = r(mean)
local sd_poster = r(sd)
local n_poster = r(N)
post `pf' ("price_stability") ("wm_price_change_poster") (`m_poster') (`sd_poster') (.) (.) (.) (`n_poster') ("CFA, within poster group")

sum price_change_bm if treat_num == 2
local m_treat = r(mean)
local sd_treat = r(sd)
local n_treat = r(N)
post `pf' ("price_stability") ("wm_price_change_treated") (`m_treat') (`sd_treat') (.) (.) (.) (`n_treat') ("CFA, within poster+comp group")
restore

* --- Non-wild meat dish prices ---
preserve
keep if is_bushmeat == 0
reshape wide mean_price n_dishes, i(maquis_id treat_num) j(phase) string
gen price_change_nonbm = mean_pricecontract - mean_pricepre
gen pct_change_nonbm = 100 * price_change_nonbm / mean_pricepre

display "=== Non-wild meat dish prices: treatment vs poster ==="
ttest price_change_nonbm, by(treat_num)
local diff = r(mu_2) - r(mu_1)
local se = sqrt(r(sd_1)^2/r(N_1) + r(sd_2)^2/r(N_2))
local p = r(p)
local N = r(N_1) + r(N_2)
post `pf' ("price_stability") ("nonwm_price_change_did") (`diff') (`se') (`diff' - 1.96*`se') (`diff' + 1.96*`se') (`p') (`N') ("CFA, treatment minus poster")

sum price_change_nonbm if treat_num == 1
local m_poster = r(mean)
post `pf' ("price_stability") ("nonwm_price_change_poster") (`m_poster') (r(sd)) (.) (.) (.) (r(N)) ("CFA, within poster group")

sum price_change_nonbm if treat_num == 2
local m_treat = r(mean)
post `pf' ("price_stability") ("nonwm_price_change_treated") (`m_treat') (r(sd)) (.) (.) (.) (r(N)) ("CFA, within poster+comp group")
restore


* ======================================================================
* PART 2: INDIVIDUAL PROFIT DISTRIBUTION + COMPENSATION COVERAGE
* ======================================================================
* How many owners were individually worse off? Did compensation cover it?

use "$working_ANALYSIS/processed/fieldexperiment_daily.dta", clear
* estimation sample only (2026-10-16): without it the treated denominator is 32
* (incl. 279, whose contract-vs-baseline change is missing) instead of 31.
keep if has_baseline == 1

* Create EUR profit
gen daily_profit_eur = daily_profit_w / $CFA_PER_EUR

* Collapse to maquis x phase averages
collapse (mean) mean_profit = daily_profit_eur ///
         (mean) mean_revenue = summed_revenues ///
         (count) n_days = daily_profit_eur, ///
    by(maquis_id treat phase_num)

* Reshape: one row per maquis with pre/contract/post profits
reshape wide mean_profit mean_revenue n_days, i(maquis_id treat) j(phase_num)

* Profit change: contract minus baseline
gen profit_change_contract = mean_profit2 - mean_profit1
label var profit_change_contract "Change in daily profit, contract vs baseline (EUR)"

* Weekly profit change (daily x 7)
gen weekly_profit_change = profit_change_contract * 7

* Compensation payment: 50,000 CFA/week = 76.22 EUR/week for treatment
local comp_weekly_eur = 50000 / $CFA_PER_EUR
gen compensation_eur = `comp_weekly_eur' if treat == 1
replace compensation_eur = 0 if treat == 0

* Net position: profit change + compensation
gen net_weekly_change = weekly_profit_change + compensation_eur

* --- Treatment group: how many worse off? ---
display "=== Poster+compensation group: individual profit changes ==="
display "Weekly compensation: `comp_weekly_eur' EUR"

count if treat == 1
local n_treat = r(N)

count if treat == 1 & profit_change_contract < 0
local n_worse = r(N)
local pct_worse = 100 * `n_worse' / `n_treat'
post `pf' ("individual_profits") ("n_treat_worse_off") (`n_worse') (.) (.) (.) (.) (`n_treat') ("`pct_worse'% of treated owners")

sum profit_change_contract if treat == 1 & profit_change_contract < 0
local mean_loss = r(mean)
post `pf' ("individual_profits") ("mean_daily_loss_among_losers") (`mean_loss') (r(sd)) (.) (.) (.) (r(N)) ("EUR/day, among those with losses")

* Net of compensation: how many still worse off?
count if treat == 1 & net_weekly_change < 0
local n_net_worse = r(N)
local pct_net_worse = 100 * `n_net_worse' / `n_treat'
post `pf' ("individual_profits") ("n_treat_net_worse_off") (`n_net_worse') (.) (.) (.) (.) (`n_treat') ("`pct_net_worse'% net of compensation")

sum net_weekly_change if treat == 1 & net_weekly_change < 0
if r(N) > 0 {
    post `pf' ("individual_profits") ("mean_weekly_net_loss") (r(mean)) (r(sd)) (.) (.) (.) (r(N)) ("EUR/week, among those still worse off")
}

* Compensation coverage ratio (for those with losses)
sum weekly_profit_change if treat == 1 & profit_change_contract < 0
local avg_weekly_loss = abs(r(mean))
local coverage = `comp_weekly_eur' / `avg_weekly_loss'
post `pf' ("individual_profits") ("compensation_coverage_ratio") (`coverage') (.) (.) (.) (.) (r(N)) ("compensation / avg weekly loss")

* Full distribution stats for the treatment group
sum profit_change_contract if treat == 1, detail
post `pf' ("individual_profits") ("treat_profit_change_p25") (r(p25)) (.) (.) (.) (.) (r(N)) ("EUR/day, 25th percentile")
post `pf' ("individual_profits") ("treat_profit_change_median") (r(p50)) (.) (.) (.) (.) (r(N)) ("EUR/day, median")
post `pf' ("individual_profits") ("treat_profit_change_p75") (r(p75)) (.) (.) (.) (.) (r(N)) ("EUR/day, 75th percentile")
post `pf' ("individual_profits") ("treat_profit_change_mean") (r(mean)) (r(sd)) (.) (.) (.) (r(N)) ("EUR/day, mean")

* --- Poster group: same distribution ---
display "=== Poster group: individual profit changes ==="
count if treat == 0
local n_poster = r(N)
count if treat == 0 & profit_change_contract < 0
local n_poster_worse = r(N)
local pct_poster_worse = 100 * `n_poster_worse' / `n_poster'
post `pf' ("individual_profits") ("n_poster_worse_off") (`n_poster_worse') (.) (.) (.) (.) (`n_poster') ("`pct_poster_worse'% of poster owners")

sum profit_change_contract if treat == 0, detail
post `pf' ("individual_profits") ("poster_profit_change_mean") (r(mean)) (r(sd)) (.) (.) (.) (r(N)) ("EUR/day, mean")
post `pf' ("individual_profits") ("poster_profit_change_median") (r(p50)) (.) (.) (.) (.) (r(N)) ("EUR/day, median")


* ======================================================================
* PART 3: POSTER-ONLY (WITHIN-GROUP) EFFECTS
* ======================================================================
* Did the poster group change from baseline?

display "=== Within poster group: pre vs contract ==="

* Paired t-test on daily profits
gen profit_change_post = mean_profit3 - mean_profit1

* Poster group: pre vs contract
ttest profit_change_contract = 0 if treat == 0
local t_stat = r(t)
local p = r(p)
local mean_chg = r(mu_1)
local se = r(se)
local N = r(N_1)
post `pf' ("poster_within") ("poster_profit_pre_vs_contract") (`mean_chg') (`se') (`mean_chg' - 1.96*`se') (`mean_chg' + 1.96*`se') (`p') (`N') ("EUR/day, paired t-test")

* Poster group: pre vs post
ttest profit_change_post = 0 if treat == 0
post `pf' ("poster_within") ("poster_profit_pre_vs_post") (r(mu_1)) (r(se)) (r(mu_1) - 1.96*r(se)) (r(mu_1) + 1.96*r(se)) (r(p)) (r(N_1)) ("EUR/day, paired t-test")

* Revenue changes in poster group
gen revenue_change_contract = mean_revenue2 - mean_revenue1
ttest revenue_change_contract = 0 if treat == 0
post `pf' ("poster_within") ("poster_revenue_pre_vs_contract") (r(mu_1)) (r(se)) (r(mu_1) - 1.96*r(se)) (r(mu_1) + 1.96*r(se)) (r(p)) (r(N_1)) ("CFA/day, paired t-test")

* Treatment group: same within-group changes (for comparison)
ttest profit_change_contract = 0 if treat == 1
post `pf' ("poster_within") ("treat_profit_pre_vs_contract") (r(mu_1)) (r(se)) (r(mu_1) - 1.96*r(se)) (r(mu_1) + 1.96*r(se)) (r(p)) (r(N_1)) ("EUR/day, paired t-test")


* ======================================================================
* SAVE RESULTS
* ======================================================================

postclose `pf'
use `pffile', clear
export delimited "$working_ANALYSIS/results/estimates/prices_and_distribution.csv", replace
list, separator(0) noobs

display "MARKER_DONE"

log close prices
