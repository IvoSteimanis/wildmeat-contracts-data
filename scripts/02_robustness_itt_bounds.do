*-----------------------------------------------
* 02_robustness_itt_bounds.do
* Worst-case (Manski) bounds on the intention-to-treat effect of the contract offer,
* over all 68 randomized owners. REWRITTEN 2026-12-09 (audit 2026-12-08, B8; decisions.md).
*
* 14 of the 68 owners offered a contract never handed in accounting records, and a few
* more have no records in a given period, so the ITT registered in the PAP is not point
* identified. Without any assumption on the missing owners, it lies between:
*   lower = owners without data set to the outcome minimum in the compensation arm and to
*           the maximum in the poster arm;
*   upper = the reverse.
* Arm mean = (sum of observed restaurant means + n_missing x imputed value) / n_offered.
* Statistic: restaurant mean of the outcome in the period, in LEVELS. A change from own
* baseline would need a baseline, which most non-starters lack, and its range is twice
* as wide, which makes worst-case bounds uninformative. Support: any wild meat sale
* [0, 100] (a share of days, pp); dishes per day [0, M], M = the largest restaurant mean
* observed in that period in either arm (an assumption, stated in the table).
* 95% CI: Imbens-Manski (2004), with each bound's SE from the sampling variance of the
* observed means (the imputed parts are fixed).
* The old rows (signer means applied to all signers, decliners at 100% in both arms,
* the "as described" rows) are retired; the imputed ITT (02_robustness_itt_imputed.do)
* was dropped from the pipeline on the same date.
*
* INPUT:  processed/2025_field_study_surveys_anon.dta (assignment of the 68)
*         processed/fieldexperiment_daily.dta
* OUTPUT: results/estimates/itt_bounds.csv, results/tables/itt_bounds.tex (SI)
* AGGREGATE OUTPUT ONLY.
*-----------------------------------------------
* standalone runs only: inside run.do this would close the master log (audit 2026-12-08, B9)
if "$working_ANALYSIS" == "" capture log close _all
version 16

if "$working_ANALYSIS" == "" {
    if regexm(c(pwd), "[/\\]scripts$") quietly cd ..
    global working_ANALYSIS "`c(pwd)'"
}
capture confirm file "$working_ANALYSIS/processed/fieldexperiment_daily.dta"
if _rc {
    display as error "Project root looks wrong: $working_ANALYSIS"
    exit 601
}
adopath ++ "$working_ANALYSIS/scripts/libraries/stata"

*--- the 68 randomized owners (as 02_robustness_takeup_bounds.do) -----------
use maquis_id wave2 participation using "$working_ANALYSIS/processed/2025_field_study_surveys_anon.dta", clear
keep if wave2 == 1 & inlist(participation, 1, 2)
duplicates drop maquis_id, force
gen byte treat = (participation == 2)
keep maquis_id treat
quietly count
assert r(N) == 68
tempfile rand
save `rand'

*--- restaurant x period means ---------------------------------------------
use "$working_ANALYSIS/processed/fieldexperiment_daily.dta", clear
keep if inlist(phase_num, 2, 3)
gen double y1 = sold_bushmeat_today * 100
gen double y2 = total_bushmeat_sold_w
collapse (mean) y1 y2 (first) treat_panel = treat, by(maquis_id phase_num)
reshape wide y1 y2, i(maquis_id treat_panel) j(phase_num)
merge 1:1 maquis_id using `rand'
assert _merge != 1
assert treat == treat_panel if _merge == 3
drop _merge treat_panel
foreach t in 0 1 {
    quietly count if treat == `t'
    di "ITB arm `t': offered " r(N)
}

local labs `" "Any wild meat sale (pp)" "Wild meat dishes per day" "'
tempname pf
postfile `pf' str40 outcome str12 phase double(observed lower upper se_lower se_upper ci_low ci_high ymax) ///
    int(n_obs1 n_obs0 n_off1 n_off0) using "$working_ANALYSIS/results/estimates/itt_bounds.dta", replace

forvalues k = 1/2 {
    local lab : word `k' of `labs'
    foreach ph in 2 3 {
        local phase = cond(`ph' == 2, "Contract", "Follow-up")
        local v y`k'`ph'
        quietly summarize `v'
        local ymax = cond(`k' == 1, 100, r(max))
        foreach t in 0 1 {
            quietly count if treat == `t'
            local O`t' = r(N)
            quietly summarize `v' if treat == `t'
            local S`t' = r(N)
            local m`t' = r(mean)
            local sd`t' = r(sd)
            local D`t' = `O`t'' - `S`t''
            * SE of (S/O) x observed mean
            local se`t' = (`S`t''/`O`t'') * `sd`t'' / sqrt(`S`t'')
        }
        local obs = `m1' - `m0'
        local lo  = (`S1'*`m1' + `D1'*0)/`O1'       - (`S0'*`m0' + `D0'*`ymax')/`O0'
        local hi  = (`S1'*`m1' + `D1'*`ymax')/`O1' - (`S0'*`m0' + `D0'*0)/`O0'
        local se  = sqrt(`se1'^2 + `se0'^2)          // same for both bounds
        * Imbens-Manski critical value: Phi(c + (hi - lo)/se) - Phi(-c) = 0.95
        local a = invnormal(0.95)
        local b = invnormal(0.975)
        forvalues it = 1/100 {
            local c = (`a' + `b')/2
            if normal(`c' + (`hi' - `lo')/`se') - normal(-`c') < 0.95 local a = `c'
            else local b = `c'
        }
        local c = (`a' + `b')/2
        post `pf' ("`lab'") ("`phase'") (`obs') (`lo') (`hi') (`se') (`se') (`lo' - `c'*`se') (`hi' + `c'*`se') ///
            (`ymax') (`S1') (`S0') (`O1') (`O0')
        di "ITB `lab' `phase': observed " %7.2f `obs' " (with data " `S1' "/" `O1' " P+C, " `S0' "/" `O0' ///
            " poster); worst-case [" %7.2f `lo' ", " %7.2f `hi' "], IM CI [" %7.2f (`lo' - `c'*`se') ", " ///
            %7.2f (`hi' + `c'*`se') "], max " %6.2f `ymax'
    }
}
postclose `pf'

use "$working_ANALYSIS/results/estimates/itt_bounds.dta", clear
export delimited using "$working_ANALYSIS/results/estimates/itt_bounds.csv", replace

*--- SI table fragment -----------------------------------------------------
if "$LAB_T" == "" do "$working_ANALYSIS/scripts/00_labels.do"
local BS = char(92)
tempname tex
file open `tex' using "$working_ANALYSIS/results/tables/itt_bounds.tex", write replace text
file write `tex' "`BS'begin{tabular}{llrccc}" _n
file write `tex' "`BS'toprule" _n
file write `tex' " & & Owners with & Worst-case bounds, & 95`BS'% CI & Assumed `BS'`BS'" _n
file write `tex' "Outcome & Period & data & all 68 owners & (Imbens-Manski) & maximum `BS'`BS'" _n
file write `tex' "`BS'midrule" _n
local first = 1
forvalues i = 1/`=_N' {
    local o = outcome[`i']
    local ph = phase[`i']
    if "`ph'" == "Contract" & `first' == 0 file write `tex' "`BS'addlinespace" _n
    local first = 0
    lab_outcome "`o'"
    local rowlab = cond("`ph'" == "Contract", "`s(lab)'", "")
    lab_period "`ph'"
    local plab "`s(lab)'"
    foreach x in observed lower upper ci_low ci_high {
        local `x' = trim(string(`x'[`i'], "%12.2f"))
    }
    local mx = trim(string(ymax[`i'], "%12.1f"))
    file write `tex' "`rowlab' & `plab' & `observed' & [`lower', `upper'] & [`ci_low', `ci_high'] & `mx' `BS'`BS'" _n
}
file write `tex' "`BS'bottomrule" _n
file write `tex' "`BS'end{tabular}" _n
file close `tex'
di "ITT_BOUNDS_DONE"
