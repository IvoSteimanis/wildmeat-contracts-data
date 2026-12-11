*-----------------------------------------------
* 02_robustness_ce_sensitivity.do
* Cost-effectiveness sensitivity analysis
* (BV comment #1627: vary key assumptions)
*
* Varies: portion weight, persistence assumption,
* implementation cost, and displacement rate.
*
* INPUT:  Headline estimates (hardcoded from Results section)
* OUTPUT: $working_ANALYSIS/results/estimates/ce_sensitivity.csv
*         $working_ANALYSIS/results/estimates/ce_headline.csv
*         $working_ANALYSIS/results/tables/ce_sensitivity.tex   (SI Table S10)
*
* NOTE 2026-07-31: the .tex export was added today. The sweep had existed since
* it was written for BV comment #1627 (= Word comment C1936), but only as a CSV,
* so it never reached the manuscript and the comment was catalogued as
* RESOLVED-ANALYSIS while the paper still reported the point estimate alone.
* Nothing here is recomputed; the export reads the same postfile.
*-----------------------------------------------

*--- resolve working dir (standalone-safe) ---------------------------------
* Matches the guard added to 02_robustness_wcb.do on 2026-07-29. Without it the
* first `import delimited` resolves against an empty global and fails.
if "$working_ANALYSIS" == "" {
    local sd = c(pwd)
    global working_ANALYSIS "`sd'"
}
di as text "working_ANALYSIS = $working_ANALYSIS"

* --- Baseline parameters from Results ---
* Treatment effect: -12.14 dishes/day (contract), -6.67 dishes/day (follow-up)
* Operating days: computed from the panel below (baseline mean; formerly 5.6)
* N treated: 32 maquis started the poster + compensation contract (2026-12-07: started =
*   handed in accounting records; 33 signed, 593 handed in none).
* AS-PAID (2026-11-20, IS; decisions.md): exposure and compensation come from
*   processed/contract_payments_aspaid.dta (01_8_contract_payments.do): 30
*   completers x 4 contract weeks + 2 early enders x 2 weeks = 124 contract
*   restaurant-weeks; 30 x 2 = 60 post-contract restaurant-weeks; one restaurant
*   closed in week 1 and contributes nothing. Before 2026-11-20 the script assumed
*   33 x 4 and 33 x 2 and full compensation for all 33.
* Cost components (CFA; per full contract = what one completed contract costs):
*   Treatment-specific: compensation 200,000 CFA + poster payment 35,000 CFA
*     (added 2026-11-25) + 1% mobile-money fee on both.
*   Shared across the 54 maquis that started (32 T + 22 C), treated share = x32/54
*   (2026-12-07; was 33/56 over signers):
*     coordinator admin 320,000; implementation 6,187,500; screening 3,300,000 CFA.
*   Per full contract this is EUR 575; total cost uses the as-paid compensation.
*   At scale: compensation + 20,000 CFA monitoring per restaurant (BV: ~220,000 CFA).
* Baseline portion weight: 0.35 kg/dish

* Read the headline DiD estimates dynamically from the exported analysis output
* so the cost-effectiveness stays consistent with the accounting pipeline. These
* were hardcoded (12.14 / 6.67) and silently drifted when the raw accounting data
* were re-cleaned; reading coef_terms.csv guarantees they track the estimates.
import delimited "$working_ANALYSIS/results/estimates/coef_terms.csv", clear varnames(1)
quietly summarize estimate if outcome == "Wild-meat dishes/day" & term == "Interaction" & phase == "Contract"
local b_contract = abs(r(mean))
quietly summarize estimate if outcome == "Wild-meat dishes/day" & term == "Interaction" & phase == "Follow-up"
local b_followup = abs(r(mean))
clear
di "b_contract (from coef_terms.csv) = `b_contract'; b_followup = `b_followup'"
* Operating days per week, computed from the panel (2026-10-16; was the literal
* 5.6). Definition: baseline phase, estimation sample, recorded accounting days
* per project week (7-day weeks from 12 May 2025), averaged within maquis and
* then across maquis. This is what the former constant represented.
use maquis_id sales_date phase_num has_baseline using "$working_ANALYSIS/processed/fieldexperiment_daily.dta", clear
keep if phase_num == 1 & has_baseline == 1
gen weekno = floor((sales_date - td(12may2025))/7)
collapse (count) days_obs = sales_date, by(maquis_id weekno)
collapse (mean) days_per_week = days_obs, by(maquis_id)
quietly summarize days_per_week, detail
local ops_days = r(mean)
local ops_days_median = r(p50)
local ops_days_nmaquis = r(N)
di "ops_days (baseline mean recorded days per project week, est. sample) = " %9.4f `ops_days' " (median " %4.2f `ops_days_median' ", N maquis = `ops_days_nmaquis')"
clear
set obs 1
gen str60 quantity = "operating days per week (baseline, est. sample, maquis mean)"
gen double value = `ops_days'
gen double median = `ops_days_median'
gen int n_maquis = `ops_days_nmaquis'
export delimited using "$working_ANALYSIS/results/estimates/ce_ops_days.csv", replace
clear
* Shared costs are allocated over the restaurants that started a contract (IS 2026-12-07:
* started = handed in accounting records; 32 P+C of 54). Was 33 of 56 signers. 593
* (P+C, closed in week 1, no records) is no longer a starter, but its 17,500 CFA poster
* half was paid out and stays in the transfers (as-paid cost).
local n_treat = 32
local n_all   = 54
local fx      = 655.957
local base_weight = 0.35

* --- as-paid exposure and compensation (01_8_contract_payments.do) ---
use "$working_ANALYSIS/processed/contract_payments_aspaid.dta", clear
assert _N == 33   // all P+C signers, incl. 593 (transfers as paid)
quietly summarize contract_cfa
local comp_cfa_aspaid = r(sum)
quietly summarize contract_weeks
local rw_contract = r(sum)
quietly summarize post_weeks
local rw_post = r(sum)
quietly summarize poster_cfa
local poster_cfa_aspaid = r(sum)
clear
di "As-paid: compensation `comp_cfa_aspaid' CFA; poster payments `poster_cfa_aspaid' CFA; contract restaurant-weeks `rw_contract'; post `rw_post'"

* --- cost components (CFA) ---
local comp_cfa_full   = 200000               // one completed contract (4 x 50,000)
* Poster payment (2026-11-25, IS): 35,000 CFA in two halves, paid to both arms. It was
* missing from the as-implemented cost since the July 2026 rebuild (the implementation
* total below never contained it). Charged as paid to each P+C restaurant (593: 17,500).
* NOT in the at-scale cost: both groups received the poster, so the estimated effect
* is that of compensation alone (Methods).
local poster_cfa_full = 35000
local mm_fee        = 0.01                   // mobile-money transfer fee (all transfers)
local shared_cfa    = 320000 + 6187500 + 3300000
local mon_cfa       = 20000                  // at-scale monitoring per restaurant
* per full contract (EUR)
local comp_full_eur   = `comp_cfa_full' / `fx'
local poster_full_eur = `poster_cfa_full' / `fx'
local admin_full_eur  = (320000 / `n_all' + `mm_fee' * (`comp_cfa_full' + `poster_cfa_full')) / `fx'
local impl_full_eur   = 6187500 / `n_all' / `fx'
local scr_full_eur    = 3300000 / `n_all' / `fx'
local total_full_eur  = `comp_full_eur' + `poster_full_eur' + `admin_full_eur' + `impl_full_eur' + `scr_full_eur'
local scale_full_eur  = (`comp_cfa_full' + `mon_cfa') / `fx'
* as-paid totals (EUR)
local cost_total   = ((`comp_cfa_aspaid' + `poster_cfa_aspaid') * (1 + `mm_fee') + `shared_cfa' * `n_treat' / `n_all') / `fx'
local cost_scaleup = (`comp_cfa_aspaid' + `mon_cfa' * `n_treat') / `fx'
* guard: the components add up to the total for a full contract, and the as-paid
* total equals 32 shares (of 54) of the shared costs plus the transfers actually made
assert abs(`total_full_eur' - (`comp_cfa_full' + `poster_cfa_full') * (1 + `mm_fee') / `fx' - `shared_cfa' / `n_all' / `fx') < 1e-8
assert `poster_cfa_aspaid' == 32 * 35000 + 17500
di "Per full contract: " %8.2f `total_full_eur' " EUR (compensation " %6.2f `comp_full_eur' "); at scale " %6.2f `scale_full_eur'
di "As-paid total: " %10.2f `cost_total' " EUR; at scale " %10.2f `cost_scaleup'

* Avoided dishes (absolute)
local dishes_contract = `b_contract' * `ops_days' * `rw_contract'
local dishes_followup = `b_followup' * `ops_days' * `rw_post'
local dishes_total = `dishes_contract' + `dishes_followup'

di "Baseline: `dishes_total' avoided dishes"
di "  Contract: `dishes_contract', Follow-up: `dishes_followup'"

* --- Sensitivity dimensions ---
* 1. Portion weight: 0.25, 0.30, 0.35 (base), 0.40, 0.50 kg
* 2. Persistence: 0% (contract only), 50% (base), 100% (full follow-up)
* 3. Cost scenario: per-protocol (base), scale-up (monitoring only)
* 4. Displacement: 0% (base), 25%, 50% (conservative)

tempname pf
postfile `pf' str30 scenario str15 dimension double(dishes_avoided kg_avoided cost_per_dish cost_per_kg) ///
    using "$working_ANALYSIS/results/estimates/ce_sensitivity.dta", replace

* Helper: compute CE for given parameters
* dishes_c: contract dishes, dishes_f: follow-up dishes, weight: kg/dish
* displacement: fraction of avoided dishes replaced by non-sample sales
* cost: total EUR
program define calc_ce
    args dishes_c dishes_f weight displacement cost label dimension pf
    local dishes = (`dishes_c' + `dishes_f') * (1 - `displacement')
    local kg = `dishes' * `weight'
    local cpd = `cost' / `dishes'
    local cpk = `cost' / `kg'
    di %30s "`label'" " | " %8.0f `dishes' " | " %6.1f `kg' " | " %6.2f `cpd' " | " %6.2f `cpk'
    post `pf' ("`label'") ("`dimension'") (`dishes') (`kg') (`cpd') (`cpk')
end

di _n "{hline 80}"
di as result "COST-EFFECTIVENESS SENSITIVITY ANALYSIS"
di "{hline 80}"
di %30s "Scenario" " | " %8s "Dishes" " | " %6s "kg" " | " %6s "EUR/dish" " | " %6s "EUR/kg"
di "{hline 80}"

* Baseline
calc_ce `dishes_contract' `dishes_followup' `base_weight' 0 `cost_total' "Baseline" "baseline" `pf'

* 0. Avoided quantity on recorded days only (IS 2026-11-20; SI row, main text keeps the
* extrapolation because owners sometimes skipped the accounting). For each P+C restaurant
* in the estimation sample and each recorded contract / post-contract day:
* avoided = own pre-contract mean + poster group's mean change in that phase - recorded
* dishes (winsorized, as in the main model). No imputation for days without a record.
preserve
use maquis_id treat phase_num has_baseline total_bushmeat_sold_w using "$working_ANALYSIS/processed/fieldexperiment_daily.dta", clear
keep if has_baseline == 1
bysort maquis_id: egen double pre_m = mean(cond(phase_num == 1, total_bushmeat_sold_w, .))
bysort maquis_id phase_num: egen double ph_m = mean(total_bushmeat_sold_w)
gen double chg = ph_m - pre_m
foreach k in 2 3 {
    quietly summarize chg if treat == 0 & phase_num == `k'
    * mean over poster restaurants (one value per restaurant-phase)
    egen byte _tag`k' = tag(maquis_id) if treat == 0 & phase_num == `k'
    quietly summarize chg if _tag`k' == 1
    local trend`k' = r(mean)
}
gen double avoid = pre_m + cond(phase_num == 2, `trend2', `trend3') - total_bushmeat_sold_w if treat == 1 & inlist(phase_num, 2, 3)
quietly summarize avoid if phase_num == 2
local rec_c = r(sum)
local rec_cn = r(N)
quietly summarize avoid if phase_num == 3
local rec_f = r(sum)
local rec_fn = r(N)
restore
di "Recorded days: contract `rec_c' (`rec_cn' days), post `rec_f' (`rec_fn' days); poster change `trend2' / `trend3'"
calc_ce `rec_c' `rec_f' `base_weight' 0 `cost_total' "Recorded days only" "basis" `pf'

* 1. Portion weight sensitivity
foreach w in 0.25 0.30 0.40 0.50 {
    calc_ce `dishes_contract' `dishes_followup' `w' 0 `cost_total' "Weight `w' kg" "weight" `pf'
}

* 2. Persistence sensitivity
calc_ce `dishes_contract' 0 `base_weight' 0 `cost_total' "No persistence" "persistence" `pf'
local full_followup = `b_contract' * `ops_days' * `rw_post'
calc_ce `dishes_contract' `full_followup' `base_weight' 0 `cost_total' "Full persistence" "persistence" `pf'

* 3. Cost scenarios
* Scale-up: only monitoring + payments, no workshop/survey costs
* (cost_scaleup is computed above from the as-paid compensation)
calc_ce `dishes_contract' `dishes_followup' `base_weight' 0 `cost_scaleup' "Scale-up cost" "cost" `pf'

* 4. Displacement
foreach d in 0.25 0.50 {
    local pct = `d' * 100
    calc_ce `dishes_contract' `dishes_followup' `base_weight' `d' `cost_total' "`pct'% displacement" "displacement" `pf'
}

* Combined worst case: small weight, no persistence, high displacement, per-protocol cost
calc_ce `dishes_contract' 0 0.25 0.50 `cost_total' "Worst case" "combined" `pf'

* Combined best case: large weight, full persistence, no displacement, scale-up cost
calc_ce `dishes_contract' `full_followup' 0.50 0 `cost_scaleup' "Best case" "combined" `pf'

postclose `pf'

preserve
use "$working_ANALYSIS/results/estimates/ce_sensitivity.dta", clear
export delimited using "$working_ANALYSIS/results/estimates/ce_sensitivity.csv", replace
list, noobs separator(0)

*-----------------------------------------------
* SI Table S10: the same sweep as a booktabs fragment for si.qmd.
* Row order is the postfile order, which is already baseline-first and grouped
* by dimension; group headings are inserted where `dimension` changes.
*-----------------------------------------------
local D  = char(36)
local BS = char(92)

tempname tex
file open `tex' using "$working_ANALYSIS/results/tables/ce_sensitivity.tex", ///
    write replace text

file write `tex' "`BS'begin{tabular}{lrrrr}" _n
file write `tex' "`BS'toprule" _n
file write `tex' "Scenario & Dishes & Kilograms & EUR per & EUR per `BS'`BS'" _n
file write `tex' " & avoided & avoided & dish & kilogram `BS'`BS'" _n
file write `tex' "`BS'midrule" _n

local prevdim ""
local N = _N
forvalues i = 1/`N' {
    local sc  = scenario[`i']
    local dim = dimension[`i']

    * group heading when the dimension changes (baseline row stands alone)
    if "`dim'" != "`prevdim'" & "`dim'" != "baseline" {
        local head ""
        if "`dim'" == "basis"        local head "Avoided quantity without extrapolation to days without a record"
        if "`dim'" == "weight"       local head "Portion weight per dish"
        if "`dim'" == "persistence"  local head "Persistence beyond the contract"
        if "`dim'" == "cost"         local head "Cost basis"
        if "`dim'" == "displacement" local head "Displacement to sellers outside the study"
        if "`dim'" == "combined"     local head "Combined scenarios"
        file write `tex' "`BS'addlinespace" _n
        file write `tex' "`BS'multicolumn{5}{l}{`BS'textit{`head'}} `BS'`BS'" _n
    }
    local prevdim "`dim'"

    local dsh = trim(string(dishes_avoided[`i'], "%12.0fc"))
    local kg  = trim(string(kg_avoided[`i'],     "%12.0fc"))
    local cpd = trim(string(cost_per_dish[`i'],  "%12.2f"))
    local cpk = trim(string(cost_per_kg[`i'],    "%12.2f"))

    * indent everything except the standalone baseline row
    local lbl "`sc'"
    if "`dim'" != "baseline" local lbl "`BS'quad `sc'"
    if "`dim'" == "baseline" local lbl "Main assumptions"

    * escape the percent signs in the displacement labels; unescaped, LaTeX
    * reads % as a comment and silently swallows the rest of the row
    local lbl = subinstr("`lbl'", "%", "`BS'%", .)

    file write `tex' "`lbl' & `dsh' & `kg' & `cpd' & `cpk' `BS'`BS'" _n
}

file write `tex' "`BS'bottomrule" _n
file write `tex' "`BS'end{tabular}" _n
file close `tex'

di as result "CE sensitivity .tex written to results/tables/ce_sensitivity.tex"
restore

*-----------------------------------------------
* Headline cost-effectiveness WITH 95% CIs (single source for the Results
* "Scalability" numbers and the cost-effectiveness figure).
* The avoided-dishes CI propagates the DiD dishes/day effect CIs (Contract +
* Follow-up) read from the model output phase_effects.csv, so the headline CE
* and its uncertainty trace to the estimated treatment effects rather than
* being hardcoded. Everything downstream (kg, EUR/dish, EUR/kg, per-protocol +
* at-scale) is a deterministic transform. Conservative horizon: contract 4 wk +
* observed 2-wk post effect, zero persistence thereafter (supported by the
* 12-month null).
*-----------------------------------------------
import delimited "$working_ANALYSIS/results/estimates/phase_effects.csv", varnames(1) clear
keep if outcome == "Wild-meat dishes/day"
quietly sum estimate  if phase == "Contract",  meanonly
local bc    = r(mean)
quietly sum conf_low  if phase == "Contract",  meanonly
local bc_lo = r(mean)
quietly sum conf_high if phase == "Contract",  meanonly
local bc_hi = r(mean)
quietly sum estimate  if phase == "Follow-up", meanonly
local bf    = r(mean)
quietly sum conf_low  if phase == "Follow-up", meanonly
local bf_lo = r(mean)
quietly sum conf_high if phase == "Follow-up", meanonly
local bf_hi = r(mean)

local M_C = `ops_days' * `rw_contract'   // as-paid contract restaurant-weeks
local M_F = `ops_days' * `rw_post'       // as-paid post-contract restaurant-weeks

* avoided dishes: effects are negative; avoided = -(effect * multiplier).
* lower bound = least reduction (effect CIs closest to zero); upper = most.
local dish_pt = -(`bc'    * `M_C' + `bf'    * `M_F')
local dish_lo = -(`bc_hi' * `M_C' + `bf_hi' * `M_F')
local dish_hi = -(`bc_lo' * `M_C' + `bf_lo' * `M_F')
local kg_pt = `dish_pt' * `base_weight'
local kg_lo = `dish_lo' * `base_weight'
local kg_hi = `dish_hi' * `base_weight'

local cost_pp = `cost_total'          // per-protocol total (EUR)
local cost_su = `cost_scaleup'        // at-scale (payment + monitoring only, as paid)

tempname hf
postfile `hf' str16 metric str13 scenario double(estimate conf_low conf_high) ///
    using "$working_ANALYSIS/results/estimates/ce_headline.dta", replace
* impact (lower/upper follow avoided-quantity direction)
post `hf' ("avoided_dishes") ("observed")     (`dish_pt') (`dish_lo') (`dish_hi')
post `hf' ("avoided_kg")     ("observed")     (`kg_pt')   (`kg_lo')   (`kg_hi')
* cost-effectiveness (lower cost uses MORE avoided quantity, hence dish_hi/kg_hi)
post `hf' ("cost_per_dish")  ("per_protocol") (`cost_pp'/`dish_pt') (`cost_pp'/`dish_hi') (`cost_pp'/`dish_lo')
post `hf' ("cost_per_kg")    ("per_protocol") (`cost_pp'/`kg_pt')   (`cost_pp'/`kg_hi')   (`cost_pp'/`kg_lo')
post `hf' ("cost_per_dish")  ("at_scale")     (`cost_su'/`dish_pt') (`cost_su'/`dish_hi') (`cost_su'/`dish_lo')
post `hf' ("cost_per_kg")    ("at_scale")     (`cost_su'/`kg_pt')   (`cost_su'/`kg_hi')   (`cost_su'/`kg_lo')
* program cost composition per FULL contract (EUR/maquis; budget facts, no CI).
* Computed from the CFA components above (were literals 305/12/168/90/575/335).
post `hf' ("comp_maquis")    ("per_protocol") (`comp_full_eur')  (.) (.)
post `hf' ("poster_maquis")  ("per_protocol") (`poster_full_eur') (.) (.)
post `hf' ("admin_maquis")   ("per_protocol") (`admin_full_eur') (.) (.)
post `hf' ("impl_maquis")    ("per_protocol") (`impl_full_eur')  (.) (.)
post `hf' ("screen_maquis")  ("per_protocol") (`scr_full_eur')   (.) (.)
post `hf' ("total_maquis")   ("per_protocol") (`total_full_eur') (.) (.)
post `hf' ("total_maquis")   ("at_scale")     (`scale_full_eur') (.) (.)
post `hf' ("weekly_comp")    ("per_protocol") (50000 / `fx')     (.) (.)
* as-paid totals and exposure (2026-11-20)
post `hf' ("total_cost")     ("per_protocol") (`cost_pp')        (.) (.)
post `hf' ("total_cost")     ("at_scale")     (`cost_su')        (.) (.)
post `hf' ("comp_paid")      ("per_protocol") (`comp_cfa_aspaid' / `fx') (.) (.)
post `hf' ("poster_paid")    ("per_protocol") (`poster_cfa_aspaid' / `fx') (.) (.)
post `hf' ("rw_contract")    ("observed")     (`rw_contract')    (.) (.)
post `hf' ("rw_post")        ("observed")     (`rw_post')        (.) (.)
postclose `hf'

preserve
use "$working_ANALYSIS/results/estimates/ce_headline.dta", clear
export delimited using "$working_ANALYSIS/results/estimates/ce_headline.csv", replace
di as result _n "Headline CE (reproduces Results prose):"
list metric scenario estimate conf_low conf_high, noobs separator(0)
restore

di _n "CE sensitivity table written to results/estimates/ce_sensitivity.csv"
di "CE headline table written to results/estimates/ce_headline.csv"
di "MARKER_DONE"
