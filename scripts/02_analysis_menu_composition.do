*-----------------------------------------------
* Menu composition: did treated maquis add NEW dishes, or sell MORE of the
* dishes they already had?  (IS comment 60, 2026-08-12)
*
* QUESTION. The manuscript says owners "replaced" wild meat with other dishes.
* The accounting panel establishes only that non-wild volume rose while wild
* volume fell. That is consistent with two different stories: a change of menu,
* or more volume through the existing menu. This script separates them.
*
* STATISTIC. For each maquis, the share of its non-wild dish volume in a phase
* that was sold under a dish name the SAME maquis already recorded during the
* baseline phase. Reported per arm, pooled and as a mean of maquis-level shares.
*
* WHY THE CONTROL ARM IS THE BENCHMARK. A treated-arm share alone cannot be
* read: some churn in recorded dish names is normal. Control maquis operated
* without a contract, so their share is the no-intervention churn rate. The
* comparison of interest is treatment against control in the same phase.
*
* MEASUREMENT CAVEATS (both inflate apparent menu change, so a HIGH
* pre-existing share is the conservative finding):
*   1. The baseline phase covers about ten observed days per maquis. A dish
*      absent from that window is not necessarily off the menu; it may simply
*      not have sold. "New" is therefore an upper bound.
*   2. dish_name is free text transcribed from paper sheets and contains
*      spelling variants (the cleaning script documents e.g. "MANIOC PPLUS
*      VIANDE BROUSSE"). Normalisation below is deliberately crude, so residual
*      variants still count as new dishes.
* This is descriptive and was NOT pre-registered.
*
* INPUT:  processed/daily_raw_sales.dta      (dish level)
*         processed/fieldexperiment_daily.dta (phase and arm, by day_id)
* OUTPUT: results/estimates/menu_composition.csv
*
* AGGREGATE OUTPUT ONLY. daily_raw_sales carries maquis_name and contact_name;
* nothing at row level is listed or exported.
*-----------------------------------------------

if "$working_ANALYSIS" == "" {
    capture log close _all
    capture confirm file "`c(pwd)'/processed/daily_raw_sales.dta"
    if _rc {
        cd ..
    }
    global working_ANALYSIS "`c(pwd)'"
}
di "working_ANALYSIS = $working_ANALYSIS"

version 16
set more off

use "$working_ANALYSIS/processed/daily_raw_sales.dta", clear

* phase and arm come from the analysis daily file, keyed on day_id
merge m:1 day_id using "$working_ANALYSIS/processed/fieldexperiment_daily.dta", ///
    keepusing(phase_num treat has_baseline) keep(match) nogenerate

* estimation sample only (2026-10-16): a maquis without baseline days has no
* baseline menu, so its "pre-existing" share would be a mechanical 0.
keep if has_baseline == 1

* non-wild dishes only: the question is what the replacement volume consisted of
keep if is_bushmeat == 0
drop if missing(number_sold) | number_sold <= 0
* dishes only: drinks (dish_category 5) are not dishes (decisions.md 2026-11-02)
drop if dish_category == 5
* main dishes only (IS 2026-11-03): the question is what replaced wild meat MAINS, so sides and meatless dishes
* ("Other, specify"), "Don't know" and lines without a category are excluded. Kept: farmed meat (1), snail/frog
* dishes recorded as bushmeat but not wild meat under the main definition (2), unknown meat (3), fish (4).
keep if inlist(dish_category, 1, 2, 3, 4)

* ---- dish name normalisation (crude on purpose; see caveat 2) --------------
* ustrupper/usubinstr throughout: the names are French and contain multibyte
* characters, on which the byte-based upper() and substr() misbehave. The
* apostrophe and double quote are handled via char() rather than in a foreach
* list, because Stata reads a literal apostrophe in a macro list as a macro
* delimiter and the parse stalls.
gen str100 dish_norm = ustrupper(strtrim(stritrim(dish_name)))
replace dish_norm = ustrupper(strtrim(stritrim(dish_category_other))) if dish_norm == ""

foreach ch in "." "," ";" ":" "(" ")" "/" "-" "_" {
    replace dish_norm = usubinstr(dish_norm, "`ch'", " ", .)
}
replace dish_norm = usubinstr(dish_norm, char(39), " ", .)
replace dish_norm = usubinstr(dish_norm, char(34), " ", .)

* strip the common French accents so ATIEKE and ATIÉKÉ do not split
replace dish_norm = usubinstr(dish_norm, "É", "E", .)
replace dish_norm = usubinstr(dish_norm, "È", "E", .)
replace dish_norm = usubinstr(dish_norm, "Ê", "E", .)
replace dish_norm = usubinstr(dish_norm, "Ë", "E", .)
replace dish_norm = usubinstr(dish_norm, "À", "A", .)
replace dish_norm = usubinstr(dish_norm, "Â", "A", .)
replace dish_norm = usubinstr(dish_norm, "Ä", "A", .)
replace dish_norm = usubinstr(dish_norm, "Î", "I", .)
replace dish_norm = usubinstr(dish_norm, "Ï", "I", .)
replace dish_norm = usubinstr(dish_norm, "Ô", "O", .)
replace dish_norm = usubinstr(dish_norm, "Ö", "O", .)
replace dish_norm = usubinstr(dish_norm, "Ù", "U", .)
replace dish_norm = usubinstr(dish_norm, "Û", "U", .)
replace dish_norm = usubinstr(dish_norm, "Ü", "U", .)
replace dish_norm = usubinstr(dish_norm, "Ç", "C", .)

* normalise "+" spacing: "Cape + riz", "Cape+riz", "Cape +riz" -> "CAPE RIZ"
* Added 2026-09-23: enumerators used inconsistent spacing around "+", creating
* false dish variants (e.g. 6 spellings of "cape+riz" in one maquis).
replace dish_norm = usubinstr(dish_norm, "+", " ", .)

* strip trailing digits (e.g. "POULET 2" -> "POULET")
replace dish_norm = regexr(dish_norm, " [0-9]+$", "")

* collapse multiple spaces and re-trim
replace dish_norm = strtrim(stritrim(dish_norm))
drop if dish_norm == ""

* ---- each maquis' baseline repertoire --------------------------------------
preserve
    keep if phase_num == 1
    keep maquis_id dish_norm
    duplicates drop
    gen byte in_baseline_menu = 1
    tempfile basemenu
    save `basemenu'
restore

merge m:1 maquis_id dish_norm using `basemenu', keep(master match) nogenerate
replace in_baseline_menu = 0 if missing(in_baseline_menu)

* ---- spelling variants (2026-11-02, IS; exploratory) ------------------------
* Most "new" names are the same dish spelled differently (caveat 2). A name not on the restaurant's pre-contract
* menu counts as a VARIANT of a pre-contract dish if its similarity to a pre-contract name of the same restaurant is
* at least 0.80 (1 - Levenshtein distance / length of the longer name), or if one name contains the other and the
* shorter has more than four characters. Remaining names are NEW. Self-contained (Mata), no package needed.
capture mata: mata drop _lev() _variants()
mata:
real scalar _lev(string scalar a, string scalar b)
{
    real scalar n, m, i, j, c
    real rowvector prev, cur
    n = ustrlen(a); m = ustrlen(b)
    if (n == 0) return(m)
    if (m == 0) return(n)
    prev = (0..m)
    for (i = 1; i <= n; i++) {
        cur = J(1, m + 1, 0); cur[1] = i
        for (j = 1; j <= m; j++) {
            c = (usubstr(a, i, 1) != usubstr(b, j, 1))
            cur[j + 1] = min((prev[j + 1] + 1, cur[j] + 1, prev[j] + c))
        }
        prev = cur
    }
    return(prev[m + 1])
}
void _variants()
{
    real colvector id, isb, out
    string colvector nm
    real scalar r, k, la, lb, sim
    id = st_data(., "maquis_id"); isb = st_data(., "_isbase"); nm = st_sdata(., "dish_norm")
    out = J(rows(id), 1, 0)
    for (r = 1; r <= rows(id); r++) {
        if (isb[r]) continue
        for (k = 1; k <= rows(id); k++) {
            if (!isb[k] | id[k] != id[r]) continue
            la = ustrlen(nm[r]); lb = ustrlen(nm[k])
            sim = 1 - _lev(nm[r], nm[k]) / max((la, lb))
            if (sim >= 0.80 | (min((la, lb)) > 4 & (strpos(nm[r], nm[k]) | strpos(nm[k], nm[r])))) {
                out[r] = 1
                break
            }
        }
    }
    st_store(., "is_variant", out)
}
end
preserve
    keep if in_baseline_menu == 0
    keep maquis_id dish_norm
    duplicates drop
    gen byte _isbase = 0
    append using `basemenu'
    replace _isbase = 1 if missing(_isbase)
    gen byte is_variant = 0
    mata: _variants()
    keep if _isbase == 0
    keep maquis_id dish_norm is_variant
    tempfile variants
    save `variants'
restore
merge m:1 maquis_id dish_norm using `variants', keep(master match) nogenerate
replace is_variant = 0 if missing(is_variant) | in_baseline_menu == 1

* ---- maquis x phase shares --------------------------------------------------
gen double vol_preexisting = number_sold * in_baseline_menu
gen double vol_variant     = number_sold * is_variant

preserve
collapse (sum) vol_total = number_sold vol_preexisting vol_variant ///
         (max) treat, by(maquis_id phase_num)
gen double share_preexisting = vol_preexisting / vol_total
gen double share_variant     = vol_variant / vol_total
gen double share_new         = 1 - share_preexisting - share_variant

* ---- arm contrast in each post-baseline phase ------------------------------
* The question is whether treated maquis routed their extra non-wild volume
* through NEW dishes more than controls did. Baseline is omitted because the
* share is 1 by construction there.
tempname mc
postfile `mc' int phase_num double(diff se t pval mean_c mean_t n_c n_t) ///
    using "$working_ANALYSIS/results/estimates/menu_composition_tests.dta", replace
forvalues ph = 2/3 {
    quietly reg share_preexisting treat if phase_num == `ph', vce(robust)
    local d  = _b[treat]
    local s  = _se[treat]
    local t  = `d'/`s'
    local p  = 2*ttail(e(df_r), abs(`t'))
    quietly summarize share_preexisting if phase_num == `ph' & treat == 0
    local mc0 = r(mean)
    local n0  = r(N)
    quietly summarize share_preexisting if phase_num == `ph' & treat == 1
    local mc1 = r(mean)
    local n1  = r(N)
    post `mc' (`ph') (`d') (`s') (`t') (`p') (`mc0') (`mc1') (`n0') (`n1')
}
postclose `mc'
* same contrast for the share of volume from NEW dishes, after matching spelling variants (exploratory)
tempname mn
postfile `mn' int phase_num double(diff se t pval mean_c mean_t n_c n_t) ///
    using "$working_ANALYSIS/results/estimates/menu_composition_new_tests.dta", replace
forvalues ph = 2/3 {
    quietly reg share_new treat if phase_num == `ph', vce(robust)
    local d  = _b[treat]
    local s  = _se[treat]
    local p  = 2*ttail(e(df_r), abs(`d'/`s'))
    quietly summarize share_new if phase_num == `ph' & treat == 0
    local mc0 = r(mean)
    local n0  = r(N)
    quietly summarize share_new if phase_num == `ph' & treat == 1
    local mc1 = r(mean)
    local n1  = r(N)
    post `mn' (`ph') (`d') (`s') (`d'/`s') (`p') (`mc0') (`mc1') (`n0') (`n1')
}
postclose `mn'
* The .dta is converted to .csv at the end of the script: this code sits inside
* a preserve block already, and Stata permits only one level (a nested preserve
* fails with r(621)).

* pooled across maquis, and the mean of maquis-level shares
collapse (sum) vol_total vol_preexisting vol_variant ///
         (mean) mean_share = share_preexisting mean_share_variant = share_variant mean_share_new = share_new ///
         (sd)   sd_share   = share_preexisting ///
         (count) n_maquis  = share_preexisting, by(phase_num treat)
gen double pooled_share = vol_preexisting / vol_total
label define phaselbl2 1 "Baseline" 2 "Contract" 3 "Follow-up", replace
label values phase_num phaselbl2
order phase_num treat n_maquis vol_total vol_preexisting vol_variant pooled_share mean_share mean_share_variant mean_share_new sd_share
di "--- share of non-wild volume on dishes already sold at baseline ---"
list, clean noobs
export delimited using "$working_ANALYSIS/results/estimates/menu_composition.csv", replace
restore

* ---- how many distinct dish names, and how many are new ---------------------
preserve
collapse (max) in_baseline_menu (max) is_variant (max) treat, by(maquis_id phase_num dish_norm)
gen byte new_dish = 1 - in_baseline_menu
* genuinely new = not on the pre-contract menu AND not a spelling variant of a pre-contract dish
* (IS 2026-11-03: the main text reports these, not the unmatched names; exploratory)
gen byte new_genuine = new_dish * (1 - is_variant)
collapse (count) n_names = new_dish (sum) n_new_names = new_dish (sum) n_new_genuine = new_genuine, ///
         by(maquis_id phase_num treat)
* arm contrast in the number of genuinely new dishes per restaurant (robust SE), contract and post-contract
tempname mg
postfile `mg' int phase_num double(diff se pval mean_c mean_t n_c n_t) ///
    using "$working_ANALYSIS/results/estimates/menu_names_tests.dta", replace
forvalues ph = 2/3 {
    quietly reg n_new_genuine treat if phase_num == `ph', vce(robust)
    local d = _b[treat]
    local s = _se[treat]
    local p = 2*ttail(e(df_r), abs(`d'/`s'))
    quietly summarize n_new_genuine if phase_num == `ph' & treat == 0
    local mc0 = r(mean)
    local n0  = r(N)
    quietly summarize n_new_genuine if phase_num == `ph' & treat == 1
    local mc1 = r(mean)
    local n1  = r(N)
    post `mg' (`ph') (`d') (`s') (`p') (`mc0') (`mc1') (`n0') (`n1')
}
postclose `mg'
gen byte any_new_genuine = n_new_genuine > 0
collapse (mean) mean_names = n_names (mean) mean_new_names = n_new_names ///
         (mean) mean_new_genuine = n_new_genuine (p50) median_new_genuine = n_new_genuine ///
         (mean) share_any_new_genuine = any_new_genuine ///
         (count) n_maquis = n_names, by(phase_num treat)
label values phase_num phaselbl2
di "--- distinct non-wild dish names per maquis, and how many are new ---"
list, clean noobs
export delimited using "$working_ANALYSIS/results/estimates/menu_names.csv", replace
restore

* arm contrasts, written by the postfile above (outside any preserve block)
use "$working_ANALYSIS/results/estimates/menu_composition_new_tests.dta", clear
label define phaselbl3 2 "Contract" 3 "Follow-up", replace
label values phase_num phaselbl3
di "--- treatment minus control in share of volume on NEW dishes (variants matched) ---"
list, clean noobs
export delimited using "$working_ANALYSIS/results/estimates/menu_composition_new_tests.csv", replace
tempfile newtests
save `newtests'

use "$working_ANALYSIS/results/estimates/menu_names_tests.dta", clear
label define phaselbl3 2 "Contract" 3 "Follow-up", replace
label values phase_num phaselbl3
export delimited using "$working_ANALYSIS/results/estimates/menu_names_tests.csv", replace
tempfile nametests
save `nametests'

use "$working_ANALYSIS/results/estimates/menu_composition_tests.dta", clear
label values phase_num phaselbl3
di "--- treatment minus control in share of volume on pre-existing dishes ---"
list, clean noobs
export delimited using "$working_ANALYSIS/results/estimates/menu_composition_tests.csv", replace

* ---- SI Table S17 ----------------------------------------------------------
cap mkdir "$working_ANALYSIS/results/tables"
file open tex using "$working_ANALYSIS/results/tables/menu_composition.tex", write replace
file write tex "{" _n
file write tex "\begin{tabular}{lccc}" _n
file write tex "\toprule" _n
file write tex " & Poster & Poster + compensation & Difference \\" _n
file write tex "\midrule" _n
* IS 2026-11-03: main dishes only; only the variant-matched measures are reported (the exact-name share counted
* spelling variants as new dishes and is dropped from the table; it stays in menu_composition_tests.csv).
use `newtests', clear
if "$LAB_T" == "" do "$working_ANALYSIS/scripts/00_labels.do"
file write tex "\multicolumn{4}{l}{\textit{A. Share of main-dish sales from new main dishes (\%)}} \\" _n
forvalues r = 1/`=_N' {
    local ph  : label (phase_num) `=phase_num[`r']'
    local mc0 = string(100*mean_c[`r'], "%9.1f")
    local mc1 = string(100*mean_t[`r'], "%9.1f")
    local d   = string(100*diff[`r'],   "%9.1f")
    local s   = string(100*se[`r'],     "%9.1f")
    local p   = string(pval[`r'],       "%9.2f")
    local n0  = n_c[`r']
    local n1  = n_t[`r']
    lab_period "`ph'"
    file write tex "`s(lab)' & `mc0' & `mc1' & `d' \\" _n
    file write tex " &  &  & (`s') \\" _n
    file write tex " & \textit{n} = `n0' & \textit{n} = `n1' & \textit{p} = `p' \\" _n
    file write tex "\addlinespace" _n
}
use `nametests', clear
file write tex "\multicolumn{4}{l}{\textit{B. New main dishes per restaurant (mean)}} \\" _n
forvalues r = 1/`=_N' {
    local ph  : label (phase_num) `=phase_num[`r']'
    local mc0 = string(mean_c[`r'], "%9.1f")
    local mc1 = string(mean_t[`r'], "%9.1f")
    local d   = string(diff[`r'],   "%9.1f")
    local s   = string(se[`r'],     "%9.1f")
    local p   = string(pval[`r'],   "%9.2f")
    local n0  = n_c[`r']
    local n1  = n_t[`r']
    lab_period "`ph'"
    file write tex "`s(lab)' & `mc0' & `mc1' & `d' \\" _n
    file write tex " &  &  & (`s') \\" _n
    file write tex " & \textit{n} = `n0' & \textit{n} = `n1' & \textit{p} = `p' \\" _n
    file write tex "\addlinespace" _n
}
file write tex "\bottomrule" _n
file write tex "\end{tabular}" _n
file write tex "}" _n
file close tex

di "MENU_DONE"
