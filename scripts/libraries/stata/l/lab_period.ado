*! lab_period 1.0  2026-11-02  (field_study naming convention; display labels in scripts/00_labels.do)
* lab_period <key>: maps a period key (Baseline / Contract / Follow-up, or 1/2/3) to its short display label,
* returned in s(lab). s-class, so it leaves r() results of the calling loop intact. An ado file rather than a
* program in 00_labels.do because many scripts start with -clear all-, which drops in-memory programs (run of
* 2 Nov 20:45 failed with r(199) for that reason) but keeps global macros.
program define lab_period, sclass
    version 16
    args key
    if "$LAB_POST_S" == "" {
        do "$working_ANALYSIS/scripts/00_labels.do"
    }
    local k = lower(strtrim(`"`key'"'))
    if inlist("`k'", "baseline", "pre-contract", "1") {
        sreturn local lab "$LAB_PRE_S"
    }
    else if inlist("`k'", "contract", "contract period", "2") {
        sreturn local lab "$LAB_CON_S"
    }
    else if inlist("`k'", "follow-up", "followup", "post-contract", "3") {
        sreturn local lab "$LAB_POST_S"
    }
    else {
        di as error "lab_period: unknown period key [`key']"
        exit 198
    }
end
