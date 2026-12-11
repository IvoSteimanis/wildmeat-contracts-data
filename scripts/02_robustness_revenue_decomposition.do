*-----------------------------------------------
* 02_robustness_revenue_decomposition.do
* Revenue decomposition and bounded null on profit
* (BV comment C1893 / C1912: decompose revenue; show substitution)
*
* (1) Decomposition DiD: total dishes, wild-meat dishes, non-wild-meat dishes,
*     total revenue, wild-meat revenue, non-wild-meat revenue,
*     wild-meat revenue share, daily profit
* (2) Substitution accounting: lost wild-meat revenue vs substitute sales,
*     with the net (total revenue) as the properly-inferred summary
* (3) Bounded null on daily profit (CI-based ruled-out loss)
*
* NOTE 2026-07-28: the equivalence / non-inferiority framing was dropped by
* IS. The one-sided test at delta = 5,000 CFA/day fails to reject inferiority
* (contract p = 0.53), which is expected given the width of the profit CI.
* It is retained below as a diagnostic ONLY and is not reported in the
* manuscript. The manuscript-facing quantity is the bounded null in Section 3.
*
* UNITS FIX 2026-07-28: in fieldexperiment_daily.dta all monetary variables are
* stored in RAW CFA (mean daily revenue ~87,600; mean daily profit ~21,500).
* The previous version of this script built nonwild_revenue in raw CFA but
* labelled it "(1000 CFA)" and placed it in the same table as
* daily_bush_revenue_eur, so the wild-meat and non-wild-meat revenue columns
* differed by a factor of 1,000. All monetary outcomes are now put on a single
* single EUR scale before estimation.
*
* INPUT:  $working_ANALYSIS/processed/fieldexperiment_daily.dta
*         $working_ANALYSIS/processed/pre_averages.dta
* OUTPUT: $working_ANALYSIS/results/tables/revenue_decomposition.rtf
*         $working_ANALYSIS/results/tables/revenue_decomposition.tex
*         $working_ANALYSIS/results/estimates/revenue_decomposition.csv
*         $working_ANALYSIS/results/estimates/profit_bounds.csv
*         $working_ANALYSIS/results/estimates/noninferiority.csv   (diagnostic)
*-----------------------------------------------

*--- resolve working dir (standalone-safe) ---------------------------------
* Added 2026-07-29: the script previously relied on run.do having set the
* global, so running it on its own failed at the first `use` with r(601) and
* an empty path. Test the macro directly; `confirm` has no `global` subcommand.
if "$working_ANALYSIS" == "" {
    local sd = c(pwd)
    global working_ANALYSIS "`sd'"
}
di as text "working_ANALYSIS = $working_ANALYSIS"

use "$working_ANALYSIS/processed/fieldexperiment_daily.dta", clear

bysort maquis_id: egen sold_in_pre = max(cond(phase_num==1, sold_bushmeat_today, .))
gen sold_bushmeat_today100 = sold_bushmeat_today * 100

merge m:1 maquis_id using "$working_ANALYSIS/processed/pre_averages.dta", nogenerate


*===============================================
* SECTION 0: Put every monetary outcome on one scale (EUR)
*===============================================
* Raw-CFA source variables: summed_revenues_w, total_bushmeat_revenue_w,
* daily_profit_w. Everything monetary below is expressed in EUR.

if "$CFA_PER_EUR" == "" global CFA_PER_EUR = 655.957   // EUR reporting unit; see run.do
* 2026-11-02 (decisions.md): dishes and wild vs non-wild meat revenue are food only; total revenue keeps every
* line, so drinks revenue is its own component (total = wild + non-wild food + drinks).
gen rev_total    = summed_revenues_w / $CFA_PER_EUR
gen rev_wild     = total_bushmeat_revenue_w / $CFA_PER_EUR
gen rev_nonwild  = (summed_dish_revenues_w - total_bushmeat_revenue_w) / $CFA_PER_EUR
gen rev_drinks   = (summed_revenues_w - summed_dish_revenues_w) / $CFA_PER_EUR
gen profit_eur = daily_profit_w / $CFA_PER_EUR

gen dish_total   = summed_dishes_w
gen dish_wild    = total_bushmeat_sold_w
gen dish_nonwild = summed_dishes_w - total_bushmeat_sold_w

lab var dish_total   "Total dishes/day"
lab var dish_wild    "Wild-meat dishes/day"
lab var dish_nonwild "Non-wild-meat dishes/day"
lab var rev_total    "Total revenue (EUR)"
lab var rev_wild     "Wild-meat revenue (EUR)"
lab var rev_nonwild  "Non-wild-meat revenue (EUR)"
lab var rev_drinks   "Drinks revenue (EUR)"
lab var profit_eur "Daily profit (EUR)"
lab var bushmeat_revenue_share_w "Wild-meat revenue share (pp)"

* Baseline (pre-period) mean of each outcome, used as the ANCOVA control
* following McKenzie (2012), consistent with the main DiD specification.
local dec_outcomes "dish_total dish_wild dish_nonwild rev_total rev_wild rev_nonwild rev_drinks bushmeat_revenue_share_w profit_eur"

foreach v of local dec_outcomes {
    cap drop pre_`v'
    bys maquis_id: egen pre_`v' = mean(cond(phase_num==1, `v', .))
}


*===============================================
* SECTION 1: Decomposition DiD
*===============================================
di _n "{hline 70}"
di as result "REVENUE DECOMPOSITION (DiD, mixed model, ANCOVA control)"
di "{hline 70}"

tempname pf
postfile `pf' str32 outcome str12 phase double(estimate se ci_low ci_high pvalue) ///
    long(n_obs n_clusters) ///
    using "$working_ANALYSIS/results/estimates/revenue_decomposition.dta", replace

local z = invnormal(0.975)
local i = 0
foreach y of local dec_outcomes {
    local ++i
    local lab : variable label `y'

    di _n "--- `lab' ---"
    eststo dec`i': mixed `y' i.treat##i.phase_num `=cond("$PRE_COV"=="1","pre_`y'","")' || maquis_id:, ///
        vce(cluster maquis_id)

    local nobs = e(N)
    local nclu = e(N_clust)

    foreach ph in 2 3 {
        local phname = cond(`ph'==2, "Contract", "Follow-up")
        local b  = _b[1.treat#`ph'.phase_num]
        local se = _se[1.treat#`ph'.phase_num]
        local p  = 2*(1 - normal(abs(`b'/`se')))
        post `pf' ("`y'") ("`phname'") (`b') (`se') ///
            (`b' - `z'*`se') (`b' + `z'*`se') (`p') (`nobs') (`nclu')
    }
}
postclose `pf'

preserve
use "$working_ANALYSIS/results/estimates/revenue_decomposition.dta", clear
export delimited using "$working_ANALYSIS/results/estimates/revenue_decomposition.csv", replace
list, sepby(outcome) noobs
restore

* --- Formatted tables (RTF for co-authors, TeX for the SI include) ---
local mt `" "Total dishes" "WM dishes" "Non-WM dishes" "Total rev" "WM rev" "Non-WM rev" "Drinks rev" "WM rev share" "Profit" "'

esttab dec1 dec2 dec3 dec4 dec5 dec6 dec7 dec8 dec9 using ///
    "$working_ANALYSIS/results/tables/revenue_decomposition.rtf", ///
    keep(1.treat#2.phase_num 1.treat#3.phase_num) ///
    label se(%9.2f) b(%9.2f) ///
    star(* 0.05 ** 0.01 *** 0.001) ///
    mtitles(`mt') ///
    coeflabels(1.treat#2.phase_num "Treatment x Contract" ///
               1.treat#3.phase_num "Treatment x Follow-up") ///
    stats(N N_clust, labels("Observations" "Restaurants")) ///
    nonotes addnotes("DiD treatment effects from mixed-effects models with a random intercept at the maquis level and the baseline mean of the outcome as an ANCOVA control." ///
    "Monetary outcomes in EUR. Standard errors clustered at the maquis level. * p<0.05, ** p<0.01, *** p<0.001.") ///
    replace

if "$LAB_T" == "" do "$working_ANALYSIS/scripts/00_labels.do"
esttab dec1 dec2 dec3 dec4 dec5 dec6 dec7 dec8 dec9 using ///
    "$working_ANALYSIS/results/tables/revenue_decomposition.tex", ///
    keep(1.treat#2.phase_num 1.treat#3.phase_num) ///
    label se(%9.2f) b(%9.2f) booktabs ///
    star(* 0.05 ** 0.01 *** 0.001) ///
    mtitles(`mt') eqlabels(none) ///
    coeflabels(1.treat#2.phase_num "$LAB_T $\times$ $LAB_CON_S" ///
               1.treat#3.phase_num "$LAB_T $\times$ $LAB_POST_S") ///
    stats(N N_clust, fmt(%9.0fc %9.0f) labels("Observations" "Restaurants")) ///
    nonotes ///
    replace
* NOTE: `fragment` was removed 2026-07-29. It suppresses the \begin{tabular}
* wrapper, so the exported .tex could not be \input{} by the manuscript (whose
* SI convention is \adjustbox{...}{\input{...}}) and could not be parsed by
* tools/tables_to_docx.py. Every other SI table in this repo exports without it.


*===============================================
* SECTION 2: Substitution accounting
*===============================================
di _n "{hline 70}"
di as result "SUBSTITUTION ACCOUNTING (contract phase)"
di "{hline 70}"

* Re-estimate the three revenue components to hold their coefficients
quietly {
    mixed rev_wild i.treat##i.phase_num `=cond("$PRE_COV"=="1","pre_rev_wild","")' || maquis_id:, vce(cluster maquis_id)
    local b_wild  = _b[1.treat#2.phase_num]
    local se_wild = _se[1.treat#2.phase_num]

    mixed rev_nonwild i.treat##i.phase_num `=cond("$PRE_COV"=="1","pre_rev_nonwild","")' || maquis_id:, vce(cluster maquis_id)
    local b_non  = _b[1.treat#2.phase_num]
    local se_non = _se[1.treat#2.phase_num]

    mixed rev_drinks i.treat##i.phase_num `=cond("$PRE_COV"=="1","pre_rev_drinks","")' || maquis_id:, vce(cluster maquis_id)
    local b_drk  = _b[1.treat#2.phase_num]
    local se_drk = _se[1.treat#2.phase_num]

    mixed rev_total i.treat##i.phase_num `=cond("$PRE_COV"=="1","pre_rev_total","")' || maquis_id:, vce(cluster maquis_id)
    local b_tot  = _b[1.treat#2.phase_num]
    local se_tot = _se[1.treat#2.phase_num]
}

di _n "Contract-phase DiD on revenue components (EUR/day):"
di "  Wild-meat revenue    : " %8.2f `b_wild' "  [" %7.2f `b_wild'-`z'*`se_wild' ", " %7.2f `b_wild'+`z'*`se_wild' "]"
di "  Non-wild-meat revenue: " %8.2f `b_non'  "  [" %7.2f `b_non'-`z'*`se_non'  ", " %7.2f `b_non'+`z'*`se_non'  "]"
di "  Drinks revenue       : " %8.2f `b_drk'  "  [" %7.2f `b_drk'-`z'*`se_drk'  ", " %7.2f `b_drk'+`z'*`se_drk'  "]"
di "  Total revenue (net)  : " %8.2f `b_tot'  "  [" %7.2f `b_tot'-`z'*`se_tot'  ", " %7.2f `b_tot'+`z'*`se_tot'  "]"

* Descriptive offset ratio. NOT reported with a confidence interval: it is a
* ratio whose denominator is estimated with substantial uncertainty, so a
* Fieller/delta-method interval is very wide and can be unbounded. The
* properly-inferred summary of substitution is the total-revenue row above.
if `b_wild' < 0 {
    local offset = -`b_non' / `b_wild' * 100
    di _n "  Descriptive offset ratio: " %5.1f `offset' "% of the wild-meat revenue"
    di "  decline is matched by higher non-wild-meat revenue."
    di "  (point estimate only; no CI reported by design, see script header)"
}

tempname pb
postfile `pb' str24 component double(estimate se ci_low ci_high) ///
    using "$working_ANALYSIS/results/estimates/substitution_contract.dta", replace
post `pb' ("Wild-meat revenue")     (`b_wild') (`se_wild') (`b_wild'-`z'*`se_wild') (`b_wild'+`z'*`se_wild')
post `pb' ("Non-wild-meat revenue") (`b_non')  (`se_non')  (`b_non'-`z'*`se_non')   (`b_non'+`z'*`se_non')
post `pb' ("Drinks revenue")        (`b_drk')  (`se_drk')  (`b_drk'-`z'*`se_drk')   (`b_drk'+`z'*`se_drk')
post `pb' ("Total revenue (net)")   (`b_tot')  (`se_tot')  (`b_tot'-`z'*`se_tot')   (`b_tot'+`z'*`se_tot')
postclose `pb'

preserve
use "$working_ANALYSIS/results/estimates/substitution_contract.dta", clear
export delimited using "$working_ANALYSIS/results/estimates/substitution_contract.csv", replace
restore


*===============================================
* SECTION 3: Bounded null on daily profit (manuscript-facing)
*===============================================
di _n "{hline 70}"
di as result "BOUNDED NULL ON DAILY PROFIT"
di "{hline 70}"

mixed profit_eur i.treat##i.phase_num `=cond("$PRE_COV"=="1","pre_profit_eur","")' || maquis_id:, vce(cluster maquis_id)

tempname pp
* 2026-08-13: column renamed ruled_out_loss_cfa -> ruled_out_loss_eur and the stray
* *1000 removed below. The model is fitted on profit_eur, so the old CFA-era scaling
* produced EUR*1000 under a column named _cfa: 28,328 where the true bound is EUR 28.33.
* The 2026-08-12 conversion check could not have caught this, because it verified
* estimates, SEs and CI bounds, and this is a column derived from them.
postfile `pp' str12 phase double(estimate se ci_low ci_high ruled_out_loss_eur) ///
    using "$working_ANALYSIS/results/estimates/profit_bounds.dta", replace

foreach ph in 2 3 {
    local phname = cond(`ph'==2, "Contract", "Follow-up")
    local b  = _b[1.treat#`ph'.phase_num]
    local se = _se[1.treat#`ph'.phase_num]
    local lo = `b' - `z'*`se'
    local hi = `b' + `z'*`se'
    * Largest daily loss (in EUR) consistent with the data at 95%
    local ruled = -`lo'

    di _n "`phname' period:"
    di "  DiD estimate: " %8.2f `b' " EUR/day  [" %8.2f `lo' ", " %8.2f `hi' "]"
    di "  Losses larger than " %8.2f `ruled' " EUR/day are ruled out at 95%."

    post `pp' ("`phname'") (`b') (`se') (`lo') (`hi') (`ruled')
}
postclose `pp'

preserve
use "$working_ANALYSIS/results/estimates/profit_bounds.dta", clear
export delimited using "$working_ANALYSIS/results/estimates/profit_bounds.csv", replace
list, noobs
restore


*===============================================
* SECTION 4: Non-inferiority test (DIAGNOSTIC ONLY, not reported)
*===============================================
* Retained for the record. Dropped from the manuscript 2026-07-28: the profit
* CI is far wider than any defensible margin, so the test is uninformative
* rather than evidence either way. Do NOT report a failure to reject
* inferiority as if it supported the null.

local delta_cfa = 5000
local delta = `delta_cfa' / $CFA_PER_EUR   // 5,000 CFA = EUR 7.62

di _n "{hline 70}"
di as result "NON-INFERIORITY (diagnostic only, delta = `delta_cfa' CFA/day)"
di "{hline 70}"

quietly mixed profit_eur i.treat##i.phase_num `=cond("$PRE_COV"=="1","pre_profit_eur","")' || maquis_id:, vce(cluster maquis_id)

local df_c = e(N) - e(k)

tempname pn
postfile `pn' str12 phase double(estimate se delta t_noninf p_noninf) ///
    using "$working_ANALYSIS/results/estimates/noninferiority.dta", replace

foreach ph in 2 3 {
    local phname = cond(`ph'==2, "Contract", "Follow-up")
    local b  = _b[1.treat#`ph'.phase_num]
    local se = _se[1.treat#`ph'.phase_num]
    local t  = (`b' + `delta') / `se'
    local p  = 1 - t(`df_c', `t')
    di "  `phname': t = " %6.3f `t' ", one-sided p = " %6.4f `p' ///
        cond(`p' < 0.05, "  (rejects inferiority)", "  (does not reject)")
    post `pn' ("`phname'") (`b') (`se') (`delta') (`t') (`p')
}
postclose `pn'

preserve
use "$working_ANALYSIS/results/estimates/noninferiority.dta", clear
export delimited using "$working_ANALYSIS/results/estimates/noninferiority.csv", replace
restore

di _n "Decomposition  -> results/tables/revenue_decomposition.{rtf,tex}"
di "Coefficients   -> results/estimates/revenue_decomposition.csv"
di "Substitution   -> results/estimates/substitution_contract.csv"
di "Profit bounds  -> results/estimates/profit_bounds.csv"
di "MARKER_DONE"
