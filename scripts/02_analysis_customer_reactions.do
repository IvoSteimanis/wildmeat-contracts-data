*-----------------------------------------------
* 02_analysis_customer_reactions.do
* What owners report their customers did when wild meat was withdrawn
* (WCERE conference comment 1; Word comment C1540, Struwe -> Steimanis/Benda)
*
* EXPLORATORY / DESCRIPTIVE. Not pre-registered.
*
* SOURCE: the 2025 ENDLINE, not the 2026 follow-up. The same question was
* carried into the 2026 instrument but was asked of only 2 owners there, an
* unusable denominator. The 2025 endline asked it of 22.
*
* INTERPRETATION LIMIT (state wherever this is reported): these are owners'
* accounts of what their customers did, collected from owners who stopped
* selling, with a denominator of 22. They are descriptive context on the
* supply side. They are NOT evidence about consumer demand, and must not be
* used to answer the demand-side question the intervention was unable to
* measure (the consumer app failed for distribution reasons; see Methods).
*
* stop_customer_reaction codes (2025 XLSForm, select_multiple):
*   1 They accepted it without complaints
*   2 They asked for bushmeat anyway
*   3 Some stopped coming
*   4 They were curious and tried the new dishes
*   5 They appreciated the change
* -66 Other, specify   -88 Don't know
*
* poster_customer_reaction (select_one): 1 Positive/interested,
*   2 Negative/complained, 3 No reaction/ignored, 4 Mixed
*
* INPUT:  $working_ANALYSIS/processed/2025_endline_rdy.dta
*         $working_ANALYSIS/processed/2025_field_study_surveys.dta (assignment)
* OUTPUT: $working_ANALYSIS/results/estimates/customer_reactions.csv
*-----------------------------------------------

*--- resolve working dir (standalone-safe) ---------------------------------
* Added 2026-07-31. Without it the first `use` resolves against an empty global
* and the script halts there silently.
if "$working_ANALYSIS" == "" {
    local sd = c(pwd)
    global working_ANALYSIS "`sd'"
}
di as text "working_ANALYSIS = $working_ANALYSIS"

use "$working_ANALYSIS/processed/2025_endline_rdy.dta", clear

preserve
    use "$working_ANALYSIS/processed/2025_field_study_surveys.dta", clear
    keep maquis_id participation started_project
    bys maquis_id: keep if _n == 1
    tempfile assign
    save `assign', replace
restore

merge m:1 maquis_id using `assign', keep(master match) nogenerate

* Denominator: owners for whom the question was fielded at all
gen byte asked = !missing(stop_customer_reaction1)
quietly count if asked
local n_asked = r(N)

di _n "{hline 70}"
di as result "CUSTOMER REACTIONS TO WITHDRAWAL OF WILD MEAT (2025 endline)"
di "{hline 70}"
di "Owners asked: `n_asked'. Multi-select, so shares sum to more than 1."

label define reactlab25 1 "Accepted without complaints" ///
                        2 "Asked for wild meat anyway" ///
                        3 "Some stopped coming" ///
                        4 "Curious, tried the new dishes" ///
                        5 "Appreciated the change", replace

tempname pf
postfile `pf' str40 response double(code n_yes n_asked share) ///
    using "$working_ANALYSIS/results/estimates/customer_reactions.dta", replace

forvalues k = 1/5 {
    local lab : label reactlab25 `k'
    quietly count if stop_customer_reaction`k'==1 & asked
    local ny = r(N)
    local sh = `ny' / `n_asked'
    di "  " %-32s "`lab'" ": " %3.0f `ny' " / `n_asked'  (" %5.1f 100*`sh' "%)"
    post `pf' ("`lab'") (`k') (`ny') (`n_asked') (`sh')
}
foreach code in 66 88 {
    local nm = cond(`code'==66, "Other", "Don't know")
    quietly count if stop_customer_reaction`code'==1 & asked
    local ny = r(N)
    di "  " %-32s "`nm'" ": " %3.0f `ny' " / `n_asked'"
    post `pf' ("`nm'") (`code') (`ny') (`n_asked') (`ny'/`n_asked')
}

*--- poster reaction (distinct question, larger denominator) ---
di _n "Customer reaction to the poster (select_one):"
quietly count if !missing(poster_customer_reaction)
local n_post = r(N)
di "  asked of `n_post' owners"
tab poster_customer_reaction, missing
forvalues k = 1/4 {
    quietly count if poster_customer_reaction==`k'
    post `pf' ("poster_reaction_`k'") (`k') (r(N)) (`n_post') (r(N)/`n_post')
}
postclose `pf'

di _n "By assignment arm (1 = control, 2 = treatment):"
forvalues k = 1/5 {
    local lab : label reactlab25 `k'
    quietly count if asked & !missing(participation)
    if r(N) > 0 {
        di _n "  `lab':"
        tabstat stop_customer_reaction`k' if asked, by(participation) stat(mean n) format(%5.3f)
    }
}

preserve
use "$working_ANALYSIS/results/estimates/customer_reactions.dta", clear
export delimited using "$working_ANALYSIS/results/estimates/customer_reactions.csv", replace
list, noobs

*-----------------------------------------------
* SI Table S14: booktabs fragment for si.qmd.
* Added 2026-07-31. This analysis existed since 2026-07-28 and had never
* reached the manuscript, which is why WCERE item 1 and C1540 both still read
* as open.
*
* Two panels because the two questions are not comparable: the withdrawal
* question is select_multiple over 22 owners (shares therefore sum to well
* over 100), the poster question is select_one over 42.
*-----------------------------------------------
local BS = char(92)
local PC = char(37)

tempname tex
file open `tex' using "$working_ANALYSIS/results/tables/customer_reactions.tex", ///
    write replace text

file write `tex' "`BS'begin{tabular}{lrr}" _n
file write `tex' "`BS'toprule" _n
file write `tex' "Reported reaction & Owners & Share `BS'`BS'" _n
file write `tex' "`BS'midrule" _n

file write `tex' "`BS'multicolumn{3}{l}{`BS'textit{When wild meat was withdrawn (select multiple, n = 22)}} `BS'`BS'" _n
* Filter out the poster rows: they reuse codes 1-4, so selecting on `code`
* alone matched two rows per code, averaged their counts and concatenated their
* labels. The table rendered cleanly with wrong numbers.
forvalues k = 1/5 {
    quietly summarize n_yes if code == `k' & strpos(response, "poster") == 0, meanonly
    local ny = r(mean)
    quietly summarize share if code == `k' & strpos(response, "poster") == 0, meanonly
    local sh = trim(string(100*r(mean), "%12.1f"))
    levelsof response if code == `k' & strpos(response, "poster") == 0, local(lb) clean
    file write `tex' "`BS'quad `lb' & `=`ny'' & `sh'`BS'`PC' `BS'`BS'" _n
}

file write `tex' "`BS'addlinespace" _n
file write `tex' "`BS'multicolumn{3}{l}{`BS'textit{Reaction to the poster (select one, n = 42)}} `BS'`BS'" _n
local plab1 "Positive or interested"
local plab2 "Negative or complained"
local plab3 "No reaction or ignored"
local plab4 "Mixed"
forvalues k = 1/4 {
    quietly summarize n_yes if response == "poster_reaction_`k'", meanonly
    local ny = r(mean)
    quietly summarize share if response == "poster_reaction_`k'", meanonly
    local sh = trim(string(100*r(mean), "%12.1f"))
    file write `tex' "`BS'quad `plab`k'' & `=`ny'' & `sh'`BS'`PC' `BS'`BS'" _n
}

file write `tex' "`BS'bottomrule" _n
file write `tex' "`BS'end{tabular}" _n
file close `tex'

di as result "Customer reactions .tex -> results/tables/customer_reactions.tex"
restore

di _n "Customer reactions -> results/estimates/customer_reactions.csv"
di "MARKER_DONE"
