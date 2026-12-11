*-----------------------------
* (1) IMPORT DATA FROM KOBO
*------------------------------
clear all

* standalone run (without run.do): find analysis/ from pwd = analysis/ or analysis/scripts/
if "$working_ANALYSIS" == "" | "$DATA_RAW" == "" {
    capture confirm file "`c(pwd)'/run.do"
    if _rc {
        capture confirm file "`c(pwd)'/../run.do"
        if _rc {
            di as error "Cannot locate analysis/ (run.do) from `c(pwd)'. Run run.do, or cd to papers/field_study/analysis."
            exit 601
        }
        quietly cd ..
    }
    global working_ANALYSIS "`c(pwd)'"
    global DATA_RAW "$working_ANALYSIS/../../../01_data_raw"
    adopath ++ "$working_ANALYSIS/scripts/libraries/stata"
    di "Standalone paths: $working_ANALYSIS | $DATA_RAW"
}

** Import dataset and automatically label dataset from survey xls form using kobo2stata
kobo2stata using "$DATA_RAW/civ/field_study_yopougon_2025_accounting/accounting_data_2025_07_24.xlsx", xlsform("$DATA_RAW/civ/field_study_yopougon_2025_accounting/2025_accounting_data_entry.xlsx") surveylabel("label::English") choiceslabel("label::English(en)") dropnotes
*creates seperate .dta files in long-format for each repeat group question that need to be combined ("merged") with the main dataset

*------------------------------------------------------------------------------
* Photo-verified data-entry corrections (decision 2026-10-12, see decisions.md)
* Flagged entries were checked against the photographed accounting sheets
* (data_corrections/PHOTO_REVIEW_PROTOCOL.md). Corrections are applied to the raw
* lines before any recovery rule, bushmeat coding or winsorizing.
* Set global PHOTO_CORR to "off" to reproduce the uncorrected data.
*------------------------------------------------------------------------------
if "$PHOTO_CORR" == "" global PHOTO_CORR "on"
global CORRFILE "$working_ANALYSIS/data_corrections/accounting_photo_corrections.csv"
di "Photo corrections: $PHOTO_CORR"

* load the corrections file. With PHOTO_CORR off, only the day drops / date fixes
* that used to be hard-coded in 01_6 apply (notes starting "from 01_6"), so the
* original pipeline is reproduced exactly.
capture program drop _load_corr
program define _load_corr
    quietly import delimited using "$CORRFILE", clear varnames(1) stringcols(_all) encoding("utf-8")
    if "$PHOTO_CORR" != "on" quietly keep if substr(note, 1, 9) == "from 01_6"
    * legacy drops shown wrong by the photo review apply only to the original data
    if "$PHOTO_CORR" == "on" quietly drop if substr(note, 1, 20) == "from 01_6 [OFF only]"
end

* restaurant id and reporting week from an ADD_DAY token "NEW:<maquis_id>:<YYYY-MM-DD>"
capture program drop _parse_newday
program define _parse_newday
    gen _tok = day_id
    * the corrections file carries maquis_id as a string column; the id of a new
    * day comes from its token (reassigned days get theirs from new_value later)
    capture drop maquis_id
    capture drop wk_num
    gen long maquis_id = real(word(subinstr(_tok, ":", " ", .), 2))
    gen _newdate = date(word(subinstr(_tok, ":", " ", .), 3), "YMD")
    gen int wk_num = floor((_newdate - td(12may2025)) / 7) + 1
end

* lines of a day keyed from a photo carry the token "NEW:<maquis>:<date>" as day_id;
* map it to the new day's id (map written in the daily section)
capture program drop _map_newday
program define _map_newday
    capture confirm file "$working_ANALYSIS/processed/added_days_map.dta"
    if !_rc {
        gen _tok = day_id
        quietly merge m:1 _tok using "$working_ANALYSIS/processed/added_days_map.dta", keep(master match) nogen
        quietly replace _parent_index = _newday if missing(_parent_index) & !missing(_newday)
        drop _tok _newday
    }
    quietly count if missing(_parent_index)
    if r(N) > 0 {
        di as error "  WARNING: " r(N) " added lines have no day (dropped)"
        drop if missing(_parent_index)
    }
end

* field updates for one table; ids are the kobo _index of that table
capture program drop _apply_corr
program define _apply_corr
    args table fields
    local n = 0
    preserve
    _load_corr
    quietly keep if table == "`table'" & action == "update"
    local n = _N
    if `n' > 0 {
        keep line_id field new_value
        quietly replace field = "calculated_revenue" if field == "revenue"
        gen double _cv_ = real(new_value)
        quietly replace _cv_ = date(new_value, "YMD") if field == "sales_date"
        gen byte _cs_ = 1
        drop new_value
        quietly reshape wide _cv_ _cs_, i(line_id) j(field) string
        gen long _index = real(line_id)
        drop line_id
        tempfile u
        quietly save `u'
    }
    restore
    if `n' > 0 {
        quietly merge 1:1 _index using `u', keep(master match) nogen
    }
    foreach f of local fields {
        capture gen byte _cs_`f' = .
        capture gen double _cv_`f' = .
        quietly count if _cs_`f' == 1
        di "  `table': `f' corrected in " r(N) " lines"
        if "`f'" != "calculated_revenue" quietly replace `f' = _cv_`f' if _cs_`f' == 1
    }
end

* deletions for one table: lines keyed twice (action delete) or whole days
* (action drop_day: duplicate, foreign or placeholder days)
capture program drop _delete_corr
program define _delete_corr
    args table act
    if "`act'" == "" local act "delete"
    local n = 0
    preserve
    _load_corr
    quietly keep if table == "`table'" & action == "`act'"
    local n = _N
    if `n' > 0 {
        gen long _index = real(line_id)
        keep _index
        quietly duplicates drop
        gen byte _del = 1
        tempfile d
        quietly save `d'
    }
    restore
    if `n' > 0 {
        quietly merge 1:1 _index using `d', keep(master match) nogen
        quietly count if _del == 1
        di "  `table': " r(N) " records deleted (`act')"
        drop if _del == 1
        drop _del
    }
end

*------------------------------
*CLEAN AND SAVE Weekly Dataset
*------------------------------
use "$DATA_RAW/civ/field_study_yopougon_2025_accounting/accounting_data_2025_07_24-Accounting Data Entry.dta", clear
missings dropvars
drop _id _uuid _submission_time _status _submitted_by __version__ deviceid
bysort maquis_id intervention_week: gen N = _N
tab N
drop N // All N should be 1 if (maquis_id, week_id) is unique


*weekly calculated values are summed over all weeks .. drop and calculate again with detailed daily sales information
drop weekly_revenue weekly_expenses weekly_profit diff_revenue diff_expenses diff_profit weekly_totals_match


rename _index week_id

* reporting week number (used to attach days keyed from the photos)
gen int wk_num = real(regexs(1)) if regexm(intervention_week, "Semaine ([0-9])")

* weeks with photographed sheets but no submission at all (e.g. 102 and 624, week 1):
* create the weekly record so days keyed from the photos (ADD_DAY) have a parent.
* Restaurant-level fields are copied from another week of the same restaurant.
gen byte week_added_from_photo = 0
local nw = 0
preserve
_load_corr
quietly keep if table == "day" & inlist(action, "add_day", "reassign_day")
local nw = _N
if `nw' > 0 {
    _parse_newday
    * days moved to another restaurant (REASSIGN_DAY) need that restaurant's week too
    quietly replace maquis_id = real(regexs(1)) if action == "reassign_day" & regexm(new_value, "maquis=([0-9]+)")
    quietly replace wk_num = floor((date(date, "YMD") - td(12may2025)) / 7) + 1 if action == "reassign_day"
    keep maquis_id wk_num
    quietly duplicates drop
    tempfile needw
    quietly save `needw'
}
restore
if `nw' > 0 {
    quietly merge m:1 maquis_id wk_num using `needw', gen(_mw)
    quietly replace week_added_from_photo = 1 if _mw == 2
    foreach v in enumerator treatment maquis_name contact_name {
        capture confirm variable `v'
        if !_rc bysort maquis_id (week_added_from_photo): replace `v' = `v'[1] if week_added_from_photo == 1
    }
    local w1 "Semaine 1 (12.05 au 18.05)"
    local w2 "Semaine 2 (19.05 au 25.05)"
    local w3 "Semaine 3 (26.05 au 01.06)"
    local w4 "Semaine 4 (02.06 au 08.06)"
    local w5 "Semaine 5 (09.06 au 15.06)"
    local w6 "Semaine 6 (16.06 au 22.06)"
    local w7 "Semaine 7 (23.06 au 29.06)"
    local w8 "Semaine 8 (30.06 au 06.07)"
    forvalues k = 1/8 {
        quietly replace intervention_week = "`w`k''" if week_added_from_photo == 1 & wk_num == `k'
    }
    gen long _c = sum(week_added_from_photo)
    quietly replace week_id = 800000 + _c if week_added_from_photo == 1
    drop _c _mw
    quietly count if week_added_from_photo == 1
    di "  weekly records added for photo-keyed weeks: " r(N)
}

order maquis_id week_id enumerator intervention_week
save "$working_ANALYSIS\processed\weekly_raw_data.dta", replace


*------------------------------
*CLEAN AND SAVE Daily Dataset
*------------------------------
use "$DATA_RAW/civ/field_study_yopougon_2025_accounting/accounting_data_2025_07_24-daily_sales.dta", clear
missings dropvars
drop _parent_table_name _submission__id _submission__uuid _submission__submission_time _submission__status _submission__submitted_by _submission___version__

* day-level corrections: keyed handwritten totals and dates, dropped days
* (duplicates, foreign days, placeholders; formerly hard-coded in 01_6) and days
* keyed from photographed sheets that were never entered. With PHOTO_CORR off
* only the former 01_6 fixes apply (see _load_corr).
_apply_corr day "daily_revenue_reported daily_expenses_reported daily_profit_reported sales_date"
drop _cv_* _cs_*
_delete_corr day drop_day

capture erase "$working_ANALYSIS/processed/added_days_map.dta"
gen byte day_added_from_photo = 0
tempfile cur wk1 addfull addd
quietly save `cur'
* one weekly record per restaurant and reporting week (first by week_id)
use maquis_id wk_num week_id using "$working_ANALYSIS\processed\weekly_raw_data.dta", clear
bysort maquis_id wk_num (week_id): keep if _n == 1
quietly save `wk1'

* move days keyed under the wrong restaurant (REASSIGN_DAY, e.g. 608's week-3
* sheets keyed under 598): attach the day to the target restaurant's week record
tempfile reas
_load_corr
quietly keep if table == "day" & action == "reassign_day"
local nre = _N
if `nre' > 0 {
    gen long _index = real(line_id)
    capture drop maquis_id
    gen long maquis_id = real(regexs(1)) if regexm(new_value, "maquis=([0-9]+)")
    gen int wk_num = floor((date(date, "YMD") - td(12may2025)) / 7) + 1
    quietly merge m:1 maquis_id wk_num using `wk1', keepusing(week_id) keep(master match) nogen
    keep _index week_id
    rename week_id _newparent
    quietly save `reas'
    use `cur', clear
    quietly merge 1:1 _index using `reas', keep(master match) nogen
    quietly count if !missing(_newparent)
    di "  day: " r(N) " of `nre' days moved to another restaurant"
    quietly replace _parent_index = _newparent if !missing(_newparent)
    drop _newparent
    quietly save `cur', replace
}
_load_corr
quietly keep if table == "day" & action == "add_day"
local nad = _N
if `nad' > 0 {
    _parse_newday
    sort _tok
    gen long _index = 700000 + _n
    gen sales_date = date(regexs(1), "YMD") if regexm(new_value, "date=([0-9-]+)")
    format sales_date %td
    foreach t in revenue expenses profit {
        gen double daily_`t'_reported = real(regexs(1)) if regexm(new_value, "`t'=(-?[0-9.]+)")
    }
    quietly merge m:1 maquis_id wk_num using `wk1', keepusing(week_id) keep(master match) gen(_mw)
    quietly count if _mw == 1
    if r(N) > 0 di as error "  WARNING: " r(N) " added days have no weekly record"
    rename week_id _parent_index
    quietly save `addfull'
    keep _tok _index
    rename _index _newday
    quietly save "$working_ANALYSIS/processed/added_days_map.dta", replace
    use `addfull', clear
    keep _index _parent_index sales_date daily_revenue_reported daily_expenses_reported daily_profit_reported
    gen byte day_added_from_photo = 1
    quietly save `addd'
}
use `cur', clear
if `nad' > 0 append using `addd'
di "  day: `nad' days added from photographed sheets"

* marker: day checked against a photo in the review (documentation; unverified days are kept)
gen byte day_photo_verified = 0
capture confirm file "$working_ANALYSIS/data_corrections/photo_review_log_all.csv"
if !_rc & "$PHOTO_CORR" == "on" {
    preserve
    quietly import delimited using "$working_ANALYSIS/data_corrections/photo_review_log_all.csv", clear varnames(1) stringcols(_all) encoding("utf-8")
    quietly keep if !inlist(outcome, "photo_missing", "illegible")
    gen long _index = real(day_id)
    keep _index
    quietly duplicates drop
    drop if missing(_index)
    gen byte _ver = 1
    tempfile ver
    quietly save `ver'
    restore
    quietly merge 1:1 _index using `ver', keep(master match) nogen
    quietly replace day_photo_verified = 1 if _ver == 1 | day_added_from_photo == 1
    drop _ver
}

rename _index day_id
rename _parent_index week_id

*daily calculated values are summed over all days .. drop and calculate again with detailed daily sales information
drop daily_revenue daily_expenses daily_profit diff_daily_revenue diff_daily_expenses diff_daily_profit daily_totals_match

* Derive maquis_id (if not already direct) by merging with weekly_summary
* keep(master match): weeks without any (remaining) day, e.g. after all its days were
* dropped as foreign or copied, must not enter the daily file as rows with missing
* day_id (that broke the m:1 merges below, r(459), 2026-10-15)
merge m:1 week_id using "$working_ANALYSIS\processed\weekly_raw_data.dta",    keepusing(enumerator maquis_id  treatment maquis_name contact_name intervention_week total_days_to_enter) keep(master match)
quietly count if _merge == 1
if r(N) > 0 di as error "  WARNING: " r(N) " days have no weekly record"
drop _merge
isid day_id

order maquis_id week_id day_id enumerator intervention_week

save "$working_ANALYSIS\processed\daily_raw_summary.dta", replace


*--------------------------------------------
*CLEAN AND SAVE Detailed Daily Sales Dataset
*--------------------------------------------
use "$DATA_RAW/civ/field_study_yopougon_2025_accounting/accounting_data_2025_07_24-sales_info.dta", clear
missings dropvars
drop _submission__id _submission__uuid _submission__submission_time _submission__status _submission__submitted_by _submission___version__ _parent_table_name

*recode don't knows and will not say answers
ds, has(type numeric)

foreach v in `r(varlist)' {
	replace `v' = . if `v' == -88 
	replace `v' = . if `v' == -99
}

* photo-verified corrections (lump sums, misreads, missing/duplicate lines, categories)
if "$PHOTO_CORR" == "on" {
    _apply_corr sales "number_sold price_per_dish dish_category calculated_revenue"
    * revenue: the value written on the sheet where given (lump sums), else qty x price
    replace calculated_revenue = number_sold * price_per_dish if (_cs_number_sold == 1 | _cs_price_per_dish == 1) & _cs_calculated_revenue != 1
    replace calculated_revenue = _cv_calculated_revenue if _cs_calculated_revenue == 1
    * category set or confirmed on the photo: keyword recodes below must not override it
    gen byte photo_cat = _cs_dish_category == 1
    drop _cv_* _cs_*
    _delete_corr sales
    * sheet lines that were never keyed
    preserve
    quietly import delimited using "$CORRFILE", clear varnames(1) stringcols(_all) encoding("utf-8")
    quietly keep if table == "sales" & action == "add"
    local nadd = _N
    if `nadd' > 0 {
        gen long _parent_index = real(day_id)
        _map_newday
        gen dish_name = add_name
        gen dish_category = real(add_category)
        gen number_sold = real(add_qty)
        gen price_per_dish = real(add_price)
        gen calculated_revenue = real(add_revenue)
        replace calculated_revenue = number_sold * price_per_dish if missing(calculated_revenue)
        gen long _index = 900000 + _n
        gen byte photo_cat = 1
        keep _index _parent_index dish_name dish_category number_sold price_per_dish calculated_revenue photo_cat
        tempfile adds
        save `adds'
    }
    restore
    if `nadd' > 0 append using `adds'
    di "  sales: `nadd' lines added"
    capture confirm string variable dish_category_other
    if !_rc replace dish_category_other = "" if missing(dish_category_other)
}

*binary bushmeat identifier
gen is_bushmeat = 0
replace is_bushmeat = 1 if dish_category==2
replace is_bushmeat = 1 if dish_category_other=="MANIOC PLUS VIANDE BROUSSE"
replace is_bushmeat = 1 if dish_category_other=="MANIOC PLUS VIANDE DE BROUSSE"
replace is_bushmeat = 1 if dish_category_other=="MANIOC PPLUS VIANDE BROUSSE"

* --- Contract definition of bushmeat (decision 2026-10-12, see decisions.md) ---
* Snails and frogs were mostly keyed as "other" (-66) and some frog dishes as
* bushmeat (2), so the category alone counts them inconsistently. A few clear
* bushmeat dishes were also keyed under another category (farmed, fish, unknown).
* Main definition (Ivo 2026-10-16): "contract_nosnail", i.e. the name-based
* recode but snails and frogs NOT counted as bushmeat, because the contract as
* implemented did not cover them (see decisions.md 2026-10-16).
* Set global BUSHMEAT_DEF to "contract" to count snails and frogs (robustness),
* or to "category" to reproduce the pre-2026-10-12 outcome.
if "$BUSHMEAT_DEF" == "" global BUSHMEAT_DEF "contract_nosnail"
di "Bushmeat definition: $BUSHMEAT_DEF"
gen byte bm_recoded = 0
if inlist("$BUSHMEAT_DEF", "contract", "contract_nosnail") {
    gen _bm_txt = ustrlower(dish_name + " " + dish_category_other)
    local snail_frog "escargot|escargo|escargpt|ecargot|esargot|esacrgot|grenouil"
    local wild "agouti|agouty|biche|brousse|aulacode|porc.?[eé]pic|h[eé]risson|pangolin|gibier|\bvdb\b|antilope|c[eé]phalophe|\brats?\b"
    capture gen byte photo_cat = 0
    replace photo_cat = 0 if missing(photo_cat)
    * snails and frogs always count (contract); wild-meat names only where the
    * category was not set on the photo (e.g. a line keyed "viande de brousse"
    * that the sheet shows as beef, sale 7316)
    replace bm_recoded  = 1 if is_bushmeat == 0 & ustrregexm(_bm_txt, "`snail_frog'")
    replace bm_recoded  = 1 if is_bushmeat == 0 & photo_cat == 0 & ustrregexm(_bm_txt, "`wild'")
    replace is_bushmeat = 1 if bm_recoded == 1
    tab dish_category bm_recoded
    drop _bm_txt
}

* --- Snail/frog indicator (Ivo 2026-10-14) ---
* By name, plus lines whose keyed name hides the snail/frog ("PLACALI", "SOUPE";
* found by the dish-name check against the photos, data_corrections/snail_frog_lines.csv).
gen _sf_txt = ustrlower(dish_name + " " + dish_category_other)
gen byte is_snail_frog = ustrregexm(_sf_txt, "escargot|escargo|escargpt|ecargot|esargot|esacrgot|escago|grenouil")
drop _sf_txt
capture confirm file "$working_ANALYSIS/data_corrections/snail_frog_lines.csv"
if !_rc {
    preserve
    quietly import delimited using "$working_ANALYSIS/data_corrections/snail_frog_lines.csv", clear varnames(1) stringcols(_all) encoding("utf-8")
    gen long _index = real(sale_id)
    keep _index
    duplicates drop
    gen byte _sf_lookup = 1
    tempfile sflines
    save `sflines'
    restore
    quietly merge m:1 _index using `sflines', keep(master match) nogen
    replace is_snail_frog = 1 if _sf_lookup == 1
    drop _sf_lookup
}
label var is_snail_frog "Snail or frog dish (contract bushmeat; robustness: BUSHMEAT_DEF contract_nosnail)"
if "$BUSHMEAT_DEF" == "contract_nosnail" replace is_bushmeat = 0 if is_snail_frog == 1
tab is_snail_frog is_bushmeat
label define bushmeat_lbl 0 "Non-Bushmeat" 1 "Bushmeat", replace
label values is_bushmeat bushmeat_lbl




* --- Recover revenue-in-quantity data-entry errors BEFORE winsorizing ---
* On the paper daily accounting sheets, "Nombre de repas vendus" (quantity sold)
* sits directly next to "Chiffre d'affaires" (revenue = quantity x price). For a
* few entries the data entry keyed the revenue into the quantity field, giving
* physically impossible daily counts. Verified against the scanned sheet for
* maquis 597 (biche, dated 01-06-2025): the sheet shows 80 sold at 1,000 CFA =
* 80,000 revenue, but 80000 was entered as the quantity. A maquis averages ~35
* daily customers, so a single-dish daily count above ~300 is impossible; the
* raw data show a clean gap (largest plausible value 240, next value 500).
* Recovery: where number_sold > 300 AND the dish price is a plausible meal price
* (>= 100 CFA) AND number_sold/price is an essentially-integer count <= 300, set
* number_sold to that recovered count (revenue-in-quantity slip). Entries that
* fail these checks are too corrupted to interpret (e.g. an implausible price
* such as 4 CFA) and are set to missing rather than winsorized to the cap.
gen double _rec = number_sold/price_per_dish if number_sold > 300 & !missing(number_sold)
gen byte _fixed = number_sold > 300 & !missing(number_sold) ///
    & price_per_dish >= 100 & !missing(price_per_dish) ///
    & _rec <= 300 & abs(_rec - round(_rec)) < 0.01
* recovered entries: corrected quantity, and item revenue recomputed from it so
* calculated_revenue stays consistent (else the winsorized revenue keeps the typo)
replace number_sold        = round(_rec)                 if _fixed
replace calculated_revenue = number_sold * price_per_dish if _fixed
* unrecoverable oversized entries (corrupted price / non-integer): set to missing
replace calculated_revenue = . if number_sold > 300 & !missing(number_sold) & !_fixed
replace number_sold        = . if number_sold > 300 & !missing(number_sold) & !_fixed
drop _rec _fixed

*item-level winsorizing: removed 2026-10-13 (decisions.md). Entry errors are now
*corrected at source from the photos, and the item caps cut verified true values
*(e.g. a 75,000 drinks lump capped at 66,000). Day-level winsorizing (1/99 main, decisions.md 2026-10-19)
*stays in 01_6. Set global ITEM_WINSOR "on" to reproduce the previous data.
if "$ITEM_WINSOR" == "on" {
    winsor2 number_sold, replace cuts(1 99)
    winsor2 price_per_dish, replace cuts(1 99)
    winsor2 calculated_revenue, replace cuts(1 99)
}

* Create a variable that only stores bushmeat revenue
gen bushmeat_revenue = calculated_revenue if is_bushmeat == 1
gen bushmeat_qty_sold = number_sold if is_bushmeat == 1
gen snailfrog_revenue = calculated_revenue if is_snail_frog == 1


rename _index sale_id
rename _parent_index day_id
rename calculated_revenue calculated_item_revenue

* Derive maquis_id (if not already direct) by merging with daily_summary
merge m:1 day_id using "$working_ANALYSIS\processed\daily_raw_summary.dta",    keepusing(enumerator maquis_id  week_id treatment maquis_name contact_name intervention_week total_days_to_enter)
* lines whose day was dropped (duplicate / foreign / placeholder days)
quietly count if _merge == 1
di "sales lines of dropped days removed: " r(N)
drop if _merge == 1
drop _merge

order maquis_id week_id day_id sale_id enumerator intervention_week

save "$working_ANALYSIS\processed\daily_raw_sales.dta", replace



*--------------------------------------------
*CLEAN AND SAVE Detailed Daily Expenses Dataset
*--------------------------------------------
use "$DATA_RAW/civ/field_study_yopougon_2025_accounting/accounting_data_2025_07_24-expenses_info.dta", clear
missings dropvars
drop _parent_table_name _submission__id _submission__uuid _submission__submission_time _submission__status _submission__submitted_by _submission___version__

* photo-verified corrections (misread amounts, missing/duplicate lines, categories)
if "$PHOTO_CORR" == "on" {
    _apply_corr expenses "expense_amount expense_category"
    drop _cv_* _cs_*
    _delete_corr expenses
    preserve
    quietly import delimited using "$CORRFILE", clear varnames(1) stringcols(_all) encoding("utf-8")
    quietly keep if table == "expenses" & action == "add"
    local nadd = _N
    if `nadd' > 0 {
        gen long _parent_index = real(day_id)
        _map_newday
        gen expense_name = add_name
        gen expense_category = real(add_category)
        gen expense_amount = real(add_amount)
        gen long _index = 900000 + _n
        keep _index _parent_index expense_name expense_category expense_amount
        tempfile adde
        save `adde'
    }
    restore
    if `nadd' > 0 append using `adde'
    di "  expenses: `nadd' lines added"
}

rename _index expense_id
rename _parent_index day_id

if "$ITEM_WINSOR" == "on" winsor2 expense_amount, replace cuts(1 99)


* Derive maquis_id (if not already direct) by merging with daily_summary
merge m:1 day_id using "$working_ANALYSIS\processed\daily_raw_summary.dta",    keepusing(enumerator maquis_id week_id  treatment maquis_name contact_name intervention_week total_days_to_enter)
* lines whose day was dropped (duplicate / foreign / placeholder days)
quietly count if _merge == 1
di "expense lines of dropped days removed: " r(N)
drop if _merge == 1
drop _merge

order maquis_id week_id day_id expense_id enumerator intervention_week

save "$working_ANALYSIS\processed\daily_raw_expenses.dta", replace



*---------------------------------------------------------------------------
** Validation 1: Daily Transactional -> Daily Summary (Sales and Expenses)
*---------------------------------------------------------------------------
*summed sales
use "$working_ANALYSIS\processed\daily_raw_sales.dta", clear
* Dishes exclude drinks (dish_category 5), decisions.md 2026-11-02: the paper's outcomes are dishes, and drinks are
* recorded very unevenly across restaurants. summed_sales / summed_revenues keep every line (sheet validation, profit,
* total revenue); summed_dishes / summed_dish_revenues are the food-only totals behind the dish outcomes.
gen double _dish_qty = number_sold if dish_category != 5
gen double _dish_rev = calculated_item_revenue if dish_category != 5
collapse (sum) number_sold calculated_item_revenue _dish_qty _dish_rev, by(day_id)
rename number_sold summed_sales
rename calculated_item_revenue summed_revenues
rename _dish_qty summed_dishes
rename _dish_rev summed_dish_revenues

save "$working_ANALYSIS\processed\temp_daily_summed_sales.dta", replace

*summed expenses
use "$working_ANALYSIS\processed\daily_raw_expenses.dta", clear
collapse (sum) expense_amount, by(day_id)

rename expense_amount summed_expenses

save "$working_ANALYSIS\processed\temp_daily_summed_expenses.dta", replace


* Load daily_summary and merge in the calculated sums
use "$working_ANALYSIS\processed\daily_raw_summary.dta", clear

merge 1:1 day_id using "$working_ANALYSIS\processed\temp_daily_summed_sales.dta"
drop _merge

merge 1:1 day_id using "$working_ANALYSIS\processed\temp_daily_summed_expenses.dta"
drop _merge

* Compare reported revenue to summed revenues
gen revenue_discrepancy = daily_revenue_reported - summed_revenues
tab revenue_discrepancy
*75% get it completely right, 90% within 10k CFA!

* Compare self-reported expenses to summed expenes
gen expenses_discrepancy = daily_expenses_reported - summed_expenses
tab expenses_discrepancy
*75% get it completely right --> 92% within 10k CFA!

gen daily_profit = summed_revenues - summed_expenses
gen profit_discrepancy = daily_profit_reported - daily_profit
tab profit_discrepancy
*53% completely right, 82% within 10k CFA!

order maquis_id week_id day_id enumerator intervention_week treatment sales_date summed_sales daily_revenue_reported summed_revenues  revenue_discrepancy   daily_expenses_reported summed_expenses   expenses_discrepancy daily_profit_reported daily_profit  profit_discrepancy   


save "$working_ANALYSIS\processed\daily_sales.dta", replace



*---------------------------------------------------------------------------
** Validation 2: Daily Summary -> Weekly Summary
*---------------------------------------------------------------------------
use "$working_ANALYSIS\processed\daily_sales.dta", clear
collapse (sum) summed_sales summed_revenues summed_expenses daily_profit, by(week_id)
rename summed_revenues sum_weekly_revenue_from_daily
rename summed_expenses sum_weekly_expenses_from_daily
rename daily_profit sum_weekly_profit_from_daily
rename summed_sales sum_weekly_sales_from_daily
save "$working_ANALYSIS\processed\temp_weekly_summary_from_daily.dta", replace


* Load weekly_summary and merge in the calculated sums
use "$working_ANALYSIS\processed\weekly_raw_data.dta", clear

merge 1:1 week_id using "$working_ANALYSIS\processed\temp_weekly_summary_from_daily.dta"
drop _merge

* Compare
gen weekly_revenue_discrepancy = weekly_revenue_reported - sum_weekly_revenue_from_daily
tab weekly_revenue_discrepancy
*still 38% completely correct over the whole week!
gen weekly_expenes_discrepancy = weekly_expenses_reported - sum_weekly_expenses_from_daily
tab weekly_expenes_discrepancy
*still 41% completely correct over the whole week!
gen weekly_profits_discrepancy = weekly_profit_reported - sum_weekly_profit_from_daily
tab weekly_profits_discrepancy 
*still 21% completely correct over the whole week!


* List discrepancies
list week_id maquis_id sum_weekly_sales_from_daily weekly_profits_discrepancy 

order maquis_id week_id  enumerator intervention_week treatment sum_weekly_sales_from_daily weekly_revenue_reported sum_weekly_revenue_from_daily weekly_revenue_discrepancy weekly_expenses_reported sum_weekly_expenses_from_daily weekly_expenes_discrepancy weekly_profit_reported sum_weekly_profit_from_daily weekly_profits_discrepancy

save "$working_ANALYSIS\processed\weekly_data.dta", replace


*---------------------------------------------------
*Get information on bushmeat share to daily data
*---------------------------------------------------
* (1) Get bushmeat sales and revenues from daily raw sales
use "$working_ANALYSIS\processed\daily_raw_sales.dta", replace


* Summarize bushmeat sales per day_id
collapse (sum) bushmeat_revenue bushmeat_qty_sold snailfrog_revenue (max) is_bushmeat is_snail_frog, by(day_id)
rename snailfrog_revenue total_snailfrog_revenue
rename is_snail_frog sold_snailfrog_today
rename bushmeat_revenue total_bushmeat_revenue
rename bushmeat_qty_sold total_bushmeat_sold
rename is_bushmeat sold_bushmeat_today // Now 1 if bushmeat was sold, 0 otherwise
save "$working_ANALYSIS\processed\temp_bushmeat_summary.dta", replace


* (2) Merge bushmeat info into the daily_summary dataset
use "$working_ANALYSIS\processed\daily_sales.dta", clear

merge 1:1 day_id using "$working_ANALYSIS\processed\temp_bushmeat_summary.dta"
drop _merge

* (3) Calculate bushmeat shares of revenue and profits
* shares over dishes (food only, decisions.md 2026-11-02); the _all versions over every line are the SI robustness rows
gen bushmeat_revenue_share = total_bushmeat_revenue / summed_dish_revenues
gen bushmeat_sales_share = total_bushmeat_sold / summed_dishes
gen bushmeat_revenue_share_all = total_bushmeat_revenue / summed_revenues
gen bushmeat_sales_share_all = total_bushmeat_sold / summed_sales
foreach v in bushmeat_revenue_share bushmeat_sales_share bushmeat_revenue_share_all bushmeat_sales_share_all {
    replace `v' = `v'*100
}



* define the intervention phases based on week_number
encode intervention_week, gen(week_number) 
gen intervention_phase = ""
replace intervention_phase = "Pre-treatment" if inrange(week_number, 1, 2)
replace intervention_phase = "Intervention" if inrange(week_number, 3, 6) // Weeks 3,4,5,6
replace intervention_phase = "Post-treatment" if inrange(week_number, 7, 8)

* Sort data by date and treatment for clear plotting
sort treatment sales_date




*treatment identifier
encode treatment, gen(treat)
replace treat = treat-1

*date cleaning
describe sales_date

*drop test observations before may 12th
drop if sales_date < date("2025-05-12", "YMD")


save "$working_ANALYSIS\processed\daily_sales_rdy.dta", replace



**EOF