*! lab_outcome 1.0  2026-12-08  (field_study naming convention; display labels for outcome rows in SI tables)
* lab_outcome <key>: maps an outcome KEY as posted in the estimate CSVs (e.g. "Wild-meat dishes/day") to the
* display label used in the paper, returned in s(lab). Keys stay unchanged because R scripts select rows by them;
* only the .tex writers call this. Unknown keys are returned unchanged. s-class, like lab_period.
program define lab_outcome, sclass
    version 16
    args key
    local k = strtrim(`"`key'"')
    if inlist(`"`k'"', "Any wild-meat sale (pp)", "Any wild meat sale (pp)") {
        sreturn local lab "Any wild meat sale (pp)"
    }
    else if inlist(`"`k'"', "Wild-meat dishes/day", "Wild meat dishes/day", "Wild meat dishes per day") {
        sreturn local lab "Wild meat dishes per day"
    }
    else if inlist(`"`k'"', "Sales share (pp)", "Dish share (pp)", "Wild meat dish share (pp)", "Wild meat share of dishes (pp)") {
        sreturn local lab "Wild meat share of dishes (pp)"
    }
    else if inlist(`"`k'"', "Wild-meat revenue (EUR)", "Wild meat revenue (EUR)") {
        sreturn local lab "Wild meat revenue (EUR)"
    }
    else if inlist(`"`k'"', "Revenue share (pp)", "Wild meat revenue share (pp)", "Wild meat share of revenue (pp)") {
        sreturn local lab "Wild meat share of revenue (pp)"
    }
    else if inlist(`"`k'"', "Non-wild meat dishes/day", "Non-wild meat dishes per day") {
        sreturn local lab "Non-wild meat dishes per day"
    }
    else {
        sreturn local lab `"`k'"'
    }
end
