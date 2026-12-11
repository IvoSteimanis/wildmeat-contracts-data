*-----------------------------------------------
* 02_robustness_takeup_bounds.do
* Lee (2009) bounds for differential contract take-up (IS / EB / NS meeting, 2026-10-28)
*
* Contract offers were randomized among the 68 workshop attendees (36 poster + compensation,
* 32 poster). Accounting data exist only for owners who signed (data collection was part of
* the contract), and three signers have no usable baseline or accounting data. The main
* estimates therefore compare owners with accounting data, not everyone randomized: neither
* the intention-to-treat effect pre-registered in the PAP nor an IV/LATE estimate is
* identified. This script bounds the arm difference for owners who would have data under
* either offer, assuming monotonicity (the compensation offer never makes an owner less
* likely to sign). Trimming follows Lee (2009).
* 2026-12-09 (audit 2026-12-08, B8): bounds from -leefrac- (scripts/libraries/stata/leefrac.ado),
* not -leebounds-. leebounds trims tied values at the cutoff as whole units, so its bounds moved
* with float vs double storage; leefrac trims fractionally (exact Lee 2009), takes SEs from 999
* bootstrap draws stratified by arm (seed 20261209), and reports the Imbens-Manski (2004) 95% CI
* for the effect. ci_low/ci_high hold that CI on both bound rows.
*
* Unit: the 68 randomized owners. Statistic: each owner's change from her own baseline mean,
* so the arm difference in these changes is the two-period difference-in-differences.
* Selection: the owner has a baseline mean and a mean in the phase considered.
*
* INPUT:  processed/2025_field_study_surveys_anon.dta (assignment of the 68)
*         processed/fieldexperiment_daily.dta         (daily accounting panel)
* OUTPUT: results/estimates/takeup_bounds.csv
*         results/tables/takeup_bounds.tex             (SI table)
*-----------------------------------------------
* standalone runs only: inside run.do this closed the master log (audit 2026-12-08, B9)
if "$working_ANALYSIS" == "" capture log close _all
version 16

if "$working_ANALYSIS" == "" {
    * standalone run from scripts/ (tools/run_stata.ps1): the project root is one level up
    if regexm(c(pwd), "[/\\]scripts$") quietly cd ..
    global working_ANALYSIS "`c(pwd)'"
}
capture confirm file "$working_ANALYSIS/processed/fieldexperiment_daily.dta"
if _rc {
    display as error "Project root looks wrong: $working_ANALYSIS"
    exit 601
}
if "$CFA_PER_EUR" == "" global CFA_PER_EUR = 655.957
adopath ++ "$working_ANALYSIS/scripts/libraries/stata"

*--- the 68 randomized owners ---------------------------------------------
use maquis_id wave2 participation using "$working_ANALYSIS/processed/2025_field_study_surveys_anon.dta", clear
keep if wave2 == 1 & inlist(participation, 1, 2)
duplicates drop maquis_id, force
gen byte treat = (participation == 2)
keep maquis_id treat
quietly count
di "TUB randomized owners = " r(N)
assert r(N) == 68
tempfile rand
save `rand'

*--- per-owner phase means from the accounting panel ----------------------
use "$working_ANALYSIS/processed/fieldexperiment_daily.dta", clear
gen double nonwm_dishes = summed_dishes_w - total_bushmeat_sold_w
gen double profit_eur = daily_profit_w / $CFA_PER_EUR
gen y1 = sold_bushmeat_today * 100
gen y2 = total_bushmeat_sold_w
gen y3 = nonwm_dishes
gen y4 = bushmeat_sales_share_w
gen y5 = profit_eur
collapse (mean) y1 y2 y3 y4 y5 (first) treat_panel = treat, by(maquis_id phase_num)
reshape wide y1 y2 y3 y4 y5, i(maquis_id treat_panel) j(phase_num)

merge 1:1 maquis_id using `rand'
* every owner in the accounting panel must be one of the 68, in the same arm
assert _merge != 1
assert treat == treat_panel if _merge == 3
drop _merge treat_panel

gen byte obs_c = !missing(y11) & !missing(y12)
gen byte obs_f = !missing(y11) & !missing(y13)
foreach t in 0 1 {
    quietly count if treat == `t'
    local n`t' = r(N)
    foreach ph in c f {
        quietly count if treat == `t' & obs_`ph'
        local k`t'`ph' = r(N)
    }
    di "TUB arm `t': randomized `n`t'', with contract data `k`t'c', with follow-up data `k`t'f'"
}
foreach ph in c f {
    local r0 = `k0`ph''/`n0'
    local r1 = `k1`ph''/`n1'
    local trim`ph' = abs(`r1' - `r0')/max(`r1', `r0')
    di "TUB phase `ph': retention P+C " %5.3f `r1' ", poster " %5.3f `r0' ", trim share " %5.3f `trim`ph''
}

forvalues k = 1/5 {
    gen d`k'_c = y`k'2 - y`k'1 if obs_c
    gen d`k'_f = y`k'3 - y`k'1 if obs_f
}
local labs `" "Any wild meat sale (pp)" "Wild meat dishes per day" "Non-wild meat dishes per day" "Wild meat dish share (pp)" "Daily profit (EUR)" "'

tempname pf
postfile `pf' str40 outcome str12 phase str12 bound double(estimate se ci_low ci_high trim n_obs) ///
    using "$working_ANALYSIS/results/estimates/takeup_bounds.dta", replace
forvalues k = 1/5 {
    local lab : word `k' of `labs'
    foreach ph in c f {
        local phase = cond("`ph'" == "c", "Contract", "Follow-up")
        quietly regress d`k'_`ph' treat
        local nv = _b[treat]
        local ns = _se[treat]
        local nn = e(N)
        post `pf' ("`lab'") ("`phase'") ("Observed") (`nv') (`ns') (`nv' - 1.96*`ns') (`nv' + 1.96*`ns') (`trim`ph'') (`nn')
        leefrac d`k'_`ph', treat(treat) select(obs_`ph')
        assert reldif(r(trim), `trim`ph'') < 1e-9
        foreach b in lower upper {
            post `pf' ("`lab'") ("`phase'") (proper("`b'")) (r(`b')) (r(se_`b')) (r(ci_lower)) (r(ci_upper)) (`trim`ph'') (`nn')
        }
        di "TUB `lab' `phase': observed " %8.2f `nv' "  bounds [" %8.2f r(lower) ", " %8.2f r(upper) "]  IM CI [" %8.2f r(ci_lower) ", " %8.2f r(ci_upper) "]"
    }
}
postclose `pf'

*--- outputs ---------------------------------------------------------------
use "$working_ANALYSIS/results/estimates/takeup_bounds.dta", clear
export delimited using "$working_ANALYSIS/results/estimates/takeup_bounds.csv", replace

local BS = char(92)
tempname tex
file open `tex' using "$working_ANALYSIS/results/tables/takeup_bounds.tex", write replace text
file write `tex' "`BS'begin{tabular}{llrcc}" _n
file write `tex' "`BS'toprule" _n
file write `tex' " & & Owners with & Bounds for owners & 95`BS'% CI `BS'`BS'" _n
file write `tex' "Outcome & Period & data & with data in both arms & (Imbens-Manski) `BS'`BS'" _n
file write `tex' "`BS'midrule" _n
local first = 1
foreach o of local labs {
    if `first' == 0 file write `tex' "`BS'addlinespace" _n
    local first = 0
    foreach ph in "Contract" "Follow-up" {
        quietly summarize estimate if outcome == "`o'" & phase == "`ph'" & bound == "Observed", meanonly
        local nv = trim(string(r(mean), "%12.2f"))
        quietly summarize estimate if outcome == "`o'" & phase == "`ph'" & bound == "Lower", meanonly
        local lo = trim(string(r(mean), "%12.2f"))
        quietly summarize estimate if outcome == "`o'" & phase == "`ph'" & bound == "Upper", meanonly
        local hi = trim(string(r(mean), "%12.2f"))
        quietly summarize ci_low if outcome == "`o'" & phase == "`ph'" & bound == "Lower", meanonly
        local cl = trim(string(r(mean), "%12.2f"))
        quietly summarize ci_high if outcome == "`o'" & phase == "`ph'" & bound == "Upper", meanonly
        local ch = trim(string(r(mean), "%12.2f"))
        lab_outcome "`o'"
        local rowlab = cond("`ph'" == "Contract", "`s(lab)'", "")
        if "$LAB_T" == "" do "$working_ANALYSIS/scripts/00_labels.do"
        lab_period "`ph'"
        file write `tex' "`rowlab' & `s(lab)' & `nv' & [`lo', `hi'] & [`cl', `ch'] `BS'`BS'" _n
    }
}
file write `tex' "`BS'bottomrule" _n
file write `tex' "`BS'end{tabular}" _n
file close `tex'

di "TUB written results/estimates/takeup_bounds.csv and results/tables/takeup_bounds.tex"
di "MARKER_DONE"
