*-------------------------------------------------------------------------------------------------------
* OVERVIEW
*-------------------------------------------------------------------------------------------------------
*   This script generates tables and figures created for the BehaviorChange project:
*   "Maquis Survey - Abidjan"
*	Authors: Ivo Steimanis, Philipps University Marburg

*   All experimental data are stored in /data
*   All figures reported in the main manuscript and SOM are outputted to /results/figures
*   All tables areported in the main manuscript and SOM are outputted to /results/tables
* TO PERFORM A CLEAN RUN, DELETE THE FOLLOWING TWO FOLDERS:
*   /processed
*   /results
*-------------------------------------------------------------------------------------------------------


*--------------------------------------------------
* Set global Working Directory
*--------------------------------------------------
* Auto-detect: use the directory containing this script (works from any cwd)
local _running_script `"`c(filename)'"'
if `"`_running_script'"' != "" {
    local _last_sep = max(strrpos(`"`_running_script'"', "/"), strrpos(`"`_running_script'"', "\"))
    if `_last_sep' > 0 {
        global working_ANALYSIS = substr(`"`_running_script'"', 1, `_last_sep' - 1)
    }
    else {
        global working_ANALYSIS "`c(pwd)'"
    }
}
else {
    * Interactive mode: fall back to current directory
    global working_ANALYSIS "`c(pwd)'"
}
* c(filename) can point to a Stata temp file (e.g. when run.do is called inside a
* loop, as in scripts/_dev/run_main_compare.do; 2026-10-15): accept the folder only
* if it holds run.do, otherwise use the current directory, and assert the result.
capture confirm file "$working_ANALYSIS/run.do"
if _rc global working_ANALYSIS "`c(pwd)'"
capture confirm file "$working_ANALYSIS/run.do"
if _rc {
    di as error "Project root looks wrong: $working_ANALYSIS (cd to papers/field_study/analysis)"
    exit 601
}
di "working_ANALYSIS = $working_ANALYSIS"

*--------------------------------------------------
* Set global to project-wide raw data folder
*--------------------------------------------------
* Resolve the relative path ../../.. to an absolute path via cd
local _saved_dir "`c(pwd)'"
quietly cd "$working_ANALYSIS/../../.."
global DATA_RAW "`c(pwd)'/01_data_raw"
quietly cd "`_saved_dir'"
di "DATA_RAW = $DATA_RAW"

* Full run or public replication run (2026-12-10)
* Full run: the identified raw data in 01_data_raw are available; every cleaning script (01_*) runs.
* Public run: only the de-identified data in data/ are available (the replication package). The cleaning
* scripts, the field-team allocation and the GPS map are skipped, and the released cleaned files are copied
* into processed/, where the analysis scripts read them. Set global PUBLIC "1" before running to force it.
capture confirm file "$DATA_RAW/civ/field_study_yopougon_2023_baseline/baseline_maquis.xlsx"
if _rc & "$PUBLIC" != "1" {
    capture confirm file "$working_ANALYSIS/data/fieldexperiment_daily.dta"
    if _rc {
        di as error "Neither raw data ($DATA_RAW) nor public data ($working_ANALYSIS/data) found."
        error 198
    }
    global PUBLIC "1"
}
if "$PUBLIC" != "1" global PUBLIC "0"
di as text "PUBLIC = $PUBLIC"


*--------------------------------------------------
* Monetary reporting unit
*--------------------------------------------------
* All monetary outcomes are analysed and reported in EUR, converted from raw CFA
* at the fixed BCEAO parity. Defined once here and used by every script that
* rescales a monetary variable; do not reintroduce a literal divisor.
* Contract terms as offered to vendors remain in CFA in the manuscript Methods.
global CFA_PER_EUR = 655.957
di "CFA_PER_EUR = $CFA_PER_EUR"

*--------------------------------------------------
* Program Setup
*--------------------------------------------------
* Initialize log and record system parameters
clear
set more off
cap mkdir "$working_ANALYSIS/scripts/logs"
capture log close _all
local datetime : di %tcCCYY.NN.DD!-HH.MM.SS `=clock("$S_DATE $S_TIME", "DMYhms")'
local logfile "$working_ANALYSIS/scripts/logs/`datetime'.log.txt"
log using "`logfile'", text

di "Begin date and time: $S_DATE $S_TIME"
di "Stata version: `c(stata_version)'"
di "Updated as of: `c(born_date)'"
di "Variant:       `=cond( c(MP),"MP",cond(c(SE),"SE",c(flavor)) )'"
di "Processors:    `c(processors)'"
di "OS:            `c(os)' `c(osdtl)'"
di "Machine type:  `c(machine_type)'"

*   Pinned to version 16 (2026-10-12): runs on Stata 16 and newer. Earlier runs used
*   Stata 19 with this line at 19; see decisions.md 2026-10-12.
version 16             // Set Version number for backward compatibility

* No graph windows: they blocked unattended batch runs until closed by hand (IS, 2026-11-25).
set graphics off
* History: tried and reverted on 2026-08-13, when `set graphics off` froze the run for
* 52 minutes on a .tif export in 02_analysis_baseline2023.do (on Windows .tif export
* needs the screen renderer). Those three exports are .png since 2026-11-25, and
* _test_graphics_off.do then ran the three graph-heavy scripts unattended in under two
* minutes with all 23 non-SLOW exports rewritten and no errors. RULE: export Stata graphs
* as .png only. A .tif, .emf, .eps or .pdf export can hang the run again with this setting.

* All required Stata packages are available in the /libraries/stata folder
tokenize `"$S_ADO"', parse(";")
while `"`1'"' != "" {
  if `"`1'"'!="BASE" cap adopath - `"`1'"'
  macro shift
}
adopath ++ "$working_ANALYSIS/scripts/libraries/stata"
mata: mata mlib index
sysdir set PERSONAL "$working_ANALYSIS/scripts/libraries/stata"

* Create directories for output files
cap mkdir "$working_ANALYSIS/processed"
cap mkdir "$working_ANALYSIS/results"
cap mkdir "$working_ANALYSIS/results/intermediate"
cap mkdir "$working_ANALYSIS/results/tables"
cap mkdir "$working_ANALYSIS/results/figures"
* legacy Stata graphs (not used in the paper; all paper figures are R fig_*.png), 2026-10-28
cap mkdir "$working_ANALYSIS/results/_legacy_stata"
* -------------------------------------------------

* Set general graph style
set scheme swift_red //select one scheme as reference scheme to work with
grstyle init 
{


*Background color
grstyle set color white: background plotregion graphregion legend box textbox //

*Main colors (note: swift_red only defines 8 colors. Multiplying the color, that is "xx yy zz*0.5" reduces/increases intensity and "xx yy zz%50" reduces transparency)
grstyle set color 	"100 143 255" "120 94 240" "220 38 127" "254 97 0" "255 176 0" /// 5 main colors
					"100 143 255*0.4" "120 94 240*0.4" "220 38 127*0.4" "254 97 0*0.4" "255 176 0*0.4" ///
					"100 143 255*1.7" "120 94 240*1.7" "220 38 127*1.7" "254 97 0*1.7" "255 176 0*1.7" ///
					: p# p#line p#lineplot p#bar p#area p#arealine p#pie histogram 

*Font size
grstyle set size 10pt: heading //titles
grstyle set size 8pt: subheading axis_title //axis titles
grstyle set size 8pt: p#label p#boxlabel body small_body text_option axis_label tick_label minortick_label key_label //all other text
}


* SLOW = 1 also runs the 6 x 100 mixed-model cluster bootstrap in
* 02_analysis_intervention_accounting.do (~30 min; .rtf output not cited). Default 0.
if "$SLOW" == "" global SLOW "0"
di as text "SLOW = $SLOW"

* PRE_COV: baseline-mean covariate in the treatment-effect models. Default "" =
* pre-registered model (PAP section 5: mixed model, restaurant random intercepts,
* treatment x period, no baseline-mean control; all 54 restaurants that started).
* PRE_COV = "1" adds the restaurant's pre-contract mean of the outcome (53
* restaurants with pre-contract days); used only for the robustness variant
* (scripts/_dev/run_spec_robustness.do). decisions.md 2026-12-07.
if "$PRE_COV" != "1" global PRE_COV ""
di as text "PRE_COV = [$PRE_COV]"

* Public run: put the released cleaned files where the analysis scripts read them
if "$PUBLIC" == "1" {
    cap mkdir "$working_ANALYSIS/processed"
    cap mkdir "$working_ANALYSIS/data_prolific"
    cap mkdir "$working_ANALYSIS/data_consumer"
    local released : dir "$working_ANALYSIS/data" files "*.dta"
    foreach f of local released {
        local dest "processed"
        if "`f'" == "prolific_data_rdy.dta" local dest "data_prolific"
        if inlist("`f'", "yopougon_consumers_2024.dta", "yopougon_appeal_2024.dta") local dest "data_consumer"
        copy "$working_ANALYSIS/data/`f'" "$working_ANALYSIS/`dest'/`f'", replace
    }
    di as text "PUBLIC: copied `: word count `released'' released files into processed/"
}

*--------------------------------------------------
* Quick path: main estimates only (accounting cleaning + phase_effects.csv).
* Set global MAIN_ONLY "1" before running. Used 2026-10-13 to check the effect
* of the photo corrections and the contract bushmeat definition.
*--------------------------------------------------
if "$MAIN_ONLY" == "1" {
    di "MAIN_ONLY: PHOTO_CORR = $PHOTO_CORR | BUSHMEAT_DEF = $BUSHMEAT_DEF"
    do "$working_ANALYSIS/scripts/01_5_clean_accounting_data.do"
    do "$working_ANALYSIS/scripts/01_6_clean_accounting_data2.do"
    do "$working_ANALYSIS/scripts/04_export_estimates_for_R.do"
    di "MAIN_ONLY_DONE"
    capture log close _all
    exit
}

*--------------------------------------------------
* Run processing and analysis scripts
*--------------------------------------------------
* Display labels for all Stata-written tables (00_labels.do, 2026-11-02)
do "$working_ANALYSIS/scripts/00_labels.do"
* Cleaning scripts (01_*) need the restricted raw data; the public run skips them (see PUBLIC above)
di as text "RUN_TIME `c(current_time)' start 01_1_clean_baseline2023.do"
if "$PUBLIC" != "1" do "$working_ANALYSIS/scripts/01_1_clean_baseline2023.do"
di as text "RUN_TIME `c(current_time)' start 01_2_clean_baseline2025.do"
if "$PUBLIC" != "1" do "$working_ANALYSIS/scripts/01_2_clean_baseline2025.do"
di as text "RUN_TIME `c(current_time)' start 01_3_clean_endline2025.do"
if "$PUBLIC" != "1" do "$working_ANALYSIS/scripts/01_3_clean_endline2025.do"
di as text "RUN_TIME `c(current_time)' start 01_4_combine_baseline_endline.do"
if "$PUBLIC" != "1" do "$working_ANALYSIS/scripts/01_4_combine_baseline_endline.do"
di as text "RUN_TIME `c(current_time)' start 01_5_clean_accounting_data.do"
if "$PUBLIC" != "1" do "$working_ANALYSIS/scripts/01_5_clean_accounting_data.do"
di as text "RUN_TIME `c(current_time)' start 01_6_clean_accounting_data2.do"
if "$PUBLIC" != "1" do "$working_ANALYSIS/scripts/01_6_clean_accounting_data2.do"
di as text "RUN_TIME `c(current_time)' start 02_analysis_baseline2023.do"
do "$working_ANALYSIS/scripts/02_analysis_baseline2023.do"
di as text "RUN_TIME `c(current_time)' start 02_analysis_baseline2025.do"
do "$working_ANALYSIS/scripts/02_analysis_baseline2025.do"
di as text "RUN_TIME `c(current_time)' start 02_analysis_intervention_accounting.do"
do "$working_ANALYSIS/scripts/02_analysis_intervention_accounting.do"
di as text "RUN_TIME `c(current_time)' start 04_export_estimates_for_R.do"
do "$working_ANALYSIS/scripts/04_export_estimates_for_R.do"
* Registered 2026-11-02 (stale-output check): weekly_effects.csv / weekly_bin_counts.csv are read by
* r/fig_main_results_v2.R; without this script a clean replication of Figure 1 fails.
* Registered 2026-11-20: DiD p-values for the main text (phase_effects_p.csv) and inspection concordance (SI Table S28)
di as text "RUN_TIME `c(current_time)' start 04c_phase_effects_pvalues.do"
do "$working_ANALYSIS/scripts/04c_phase_effects_pvalues.do"
di as text "RUN_TIME `c(current_time)' start 02_analysis_inspection_concordance.do"
do "$working_ANALYSIS/scripts/02_analysis_inspection_concordance.do"
* Registered 2026-11-25: accounting-record coverage by arm and phase (Methods attrition paragraph, SI)
di as text "RUN_TIME `c(current_time)' start 02_analysis_record_coverage.do"
do "$working_ANALYSIS/scripts/02_analysis_record_coverage.do"
di as text "RUN_TIME `c(current_time)' start 04b_export_weekly_effects.do"
do "$working_ANALYSIS/scripts/04b_export_weekly_effects.do"
di as text "RUN_TIME `c(current_time)' start 02_analysis_intervention_survey.do"
do "$working_ANALYSIS/scripts/02_analysis_intervention_survey.do"
di as text "RUN_TIME `c(current_time)' start 02_analysis_intervention_accounting2.do"
do "$working_ANALYSIS/scripts/02_analysis_intervention_accounting2.do"
di as text "RUN_TIME `c(current_time)' start 03_study_site_map.do"
* Legacy Stata map (output only in results/_legacy_stata; the paper's map is fig_map.R).
* geoframe needs Stata 16.1+; on 16.0 the run stopped here with r(9) (2026-11-25), so skip it.
* Needs restricted coordinates, so the public run skips it as well.
if c(stata_version) >= 16.1 & "$PUBLIC" != "1" {
    do "$working_ANALYSIS/scripts/03_study_site_map.do"
}
else di as text "SKIPPED 03_study_site_map.do: needs Stata 16.1+ and restricted coordinates"

* Follow-up 2026
di as text "RUN_TIME `c(current_time)' start 01_7_clean_followup2026.do"
if "$PUBLIC" != "1" do "$working_ANALYSIS/scripts/01_7_clean_followup2026.do"
* Allocation of the follow-up contracts (locked lottery, field ids hard-coded; no result in the paper):
* skipped in the public run.
di as text "RUN_TIME `c(current_time)' start 03_followup_wta_allocation.do"
if "$PUBLIC" != "1" do "$working_ANALYSIS/scripts/03_followup_wta_allocation.do"
di as text "RUN_TIME `c(current_time)' start 02_analysis_followup_persistence.do"
do "$working_ANALYSIS/scripts/02_analysis_followup_persistence.do"
* Registered 2026-11-02 (stale-output check): their CSVs feed main Figure 3 (wta_participation.csv via
* r/fig_demand_curve.R; also read by 02_robustness_wta_reliance.do below) and SI Table S20
* (followup_change.csv); followup_attrition.csv documents selective response at the follow-up.
di as text "RUN_TIME `c(current_time)' start 02_analysis_wta_participation.do"
do "$working_ANALYSIS/scripts/02_analysis_wta_participation.do"
di as text "RUN_TIME `c(current_time)' start 02_analysis_followup_change.do"
do "$working_ANALYSIS/scripts/02_analysis_followup_change.do"
di as text "RUN_TIME `c(current_time)' start 02_analysis_followup_attrition.do"
do "$working_ANALYSIS/scripts/02_analysis_followup_attrition.do"

* Descriptive analyses added 2026-07-28 (conference comments; exploratory)
di as text "RUN_TIME `c(current_time)' start 02_analysis_customer_reactions.do"
do "$working_ANALYSIS/scripts/02_analysis_customer_reactions.do"
di as text "RUN_TIME `c(current_time)' start 02_analysis_poster_persistence.do"
do "$working_ANALYSIS/scripts/02_analysis_poster_persistence.do"
di as text "RUN_TIME `c(current_time)' start 02_analysis_openness_trajectory.do"
do "$working_ANALYSIS/scripts/02_analysis_openness_trajectory.do"

* Descriptive analyses added 2026-08-12 (IS read-through comments 41/42 and 60).
* Both are descriptive and neither is pre-registered; the SI says so. The menu
* check exists because "replaced" was a claim the decomposition could not
* support on its own, see scripts/02_analysis_menu_composition.do.
di as text "RUN_TIME `c(current_time)' start 02_analysis_zero_sellers.do"
do "$working_ANALYSIS/scripts/02_analysis_zero_sellers.do"
di as text "RUN_TIME `c(current_time)' start 02_analysis_menu_composition.do"
do "$working_ANALYSIS/scripts/02_analysis_menu_composition.do"
* Added 2026-10-16 (decisions.md): descriptive decomposition of the any-sale
* drop into maquis that stopped, reduced or returned (persistence paragraph).
di as text "RUN_TIME `c(current_time)' start 02_analysis_persistence_decomposition.do"
do "$working_ANALYSIS/scripts/02_analysis_persistence_decomposition.do"

* SI price-stability and profit-distribution inputs (fig_price_stability_SI.R,
* fig_profit_distribution_SI.R, main-text fig_merged_6panel.R). Written in
* September but never registered here; added 2026-10-12 (verification step 1).
di as text "RUN_TIME `c(current_time)' start 02_analysis_prices_and_distribution.do"
do "$working_ANALYSIS/scripts/02_analysis_prices_and_distribution.do"
di as text "RUN_TIME `c(current_time)' start 02_analysis_profit_distribution.do"
do "$working_ANALYSIS/scripts/02_analysis_profit_distribution.do"

* Robustness analyses (workstream C)
di as text "RUN_TIME `c(current_time)' start 02_robustness_selection.do"
do "$working_ANALYSIS/scripts/02_robustness_selection.do"
di as text "RUN_TIME `c(current_time)' start 02_robustness_attrition_bounds.do"
do "$working_ANALYSIS/scripts/02_robustness_attrition_bounds.do"
* Lee bounds for differential contract take-up (SI Table S26; added 2026-10-28)
di as text "RUN_TIME `c(current_time)' start 02_robustness_takeup_bounds.do"
do "$working_ANALYSIS/scripts/02_robustness_takeup_bounds.do"
di as text "RUN_TIME `c(current_time)' start 02_robustness_revenue_decomposition.do"
do "$working_ANALYSIS/scripts/02_robustness_revenue_decomposition.do"
* H4 spillovers to poster restaurants, before-after with restaurant FE (SI Table S10; was not registered here
* until 2026-11-02, its CSV dated from a manual run on 2026-10-22; the .tex is written by r/tbl_pap_robustness.R)
di as text "RUN_TIME `c(current_time)' start 02_robustness_spillover_h4.do"
do "$working_ANALYSIS/scripts/02_robustness_spillover_h4.do"
* PAP robustness checks and H4 spatial spillovers (SI Tables S9 and S11; written to .tex by
* r/tbl_pap_robustness.R). Registered 2026-11-02: it was missing here, so its CSVs dated from a manual
* run on 2026-10-22 and still carried the non-wild meat outcomes with drinks.
di as text "RUN_TIME `c(current_time)' start 02_robustness_pap_checks.do"
do "$working_ANALYSIS/scripts/02_robustness_pap_checks.do"
* Registered 2026-11-20: as-paid contract payments, input to the cost-effectiveness script
di as text "RUN_TIME `c(current_time)' start 01_8_contract_payments.do"
if "$PUBLIC" != "1" do "$working_ANALYSIS/scripts/01_8_contract_payments.do"
di as text "RUN_TIME `c(current_time)' start 02_robustness_ce_sensitivity.do"
do "$working_ANALYSIS/scripts/02_robustness_ce_sensitivity.do"
di as text "RUN_TIME `c(current_time)' start 02_robustness_small_sample.do"
do "$working_ANALYSIS/scripts/02_robustness_small_sample.do"
di as text "RUN_TIME `c(current_time)' start 02_robustness_wcb.do"
do "$working_ANALYSIS/scripts/02_robustness_wcb.do"
di as text "RUN_TIME `c(current_time)' start 02_robustness_wta_reliance.do"
do "$working_ANALYSIS/scripts/02_robustness_wta_reliance.do"
* Added 2026-10-16 (decisions.md): main spec among maquis with recorded
* baseline wild meat sales (SI, exploratory; additionality discussion).
di as text "RUN_TIME `c(current_time)' start 02_robustness_baseline_sellers.do"
do "$working_ANALYSIS/scripts/02_robustness_baseline_sellers.do"

* Added 2026-10-16 (working-notes/2026-10-16_pipeline_issues.md): numbers that
* were previously computed outside the pipeline. ITT bounds over the offer,
* outcome collinearity, and ex-post power inputs/MDES (read by
* r/fig_power_simulation.R).
di as text "RUN_TIME `c(current_time)' start 02_robustness_itt_bounds.do"
do "$working_ANALYSIS/scripts/02_robustness_itt_bounds.do"
* 02_robustness_itt_imputed.do REMOVED 2026-12-09 (audit B8, decisions.md): its "imputed ITT" equals the
* take-up share times the starters' difference and adds no information. 02_robustness_itt_bounds.do
* (worst-case bounds over all 68, rewritten the same day) and 02_robustness_takeup_bounds.do replace it.
di as text "RUN_TIME `c(current_time)' start 02_robustness_collinearity.do"
do "$working_ANALYSIS/scripts/02_robustness_collinearity.do"
di as text "RUN_TIME `c(current_time)' start 02_power_expost.do"
do "$working_ANALYSIS/scripts/02_power_expost.do"

* Phase 3, registered 2026-07-31. Both are descriptive and neither is
* pre-registered; the SI notes say so. See the script headers for why the
* persistence cross-tab is not a mechanism test and why the donor beliefs are
* associations rather than effects.
di as text "RUN_TIME `c(current_time)' start 02_analysis_persistence_mechanism.do"
do "$working_ANALYSIS/scripts/02_analysis_persistence_mechanism.do"
di as text "RUN_TIME `c(current_time)' start 02_analysis_donor_motives.do"
do "$working_ANALYSIS/scripts/02_analysis_donor_motives.do"

* Sample-size waterfall (registered 2026-07-29; sourced the manuscript's
* 444 -> 427 -> 172 -> 68 -> 56 -> 53 chain, which a clean run did not
* previously reproduce). Runs last because it counts the estimation samples
* built by the scripts above.
di as text "RUN_TIME `c(current_time)' start _audit_waterfall.do"
do "$working_ANALYSIS/scripts/_audit_waterfall.do"

* End log
di as text "RUN_TIME `c(current_time)' end"
di "End date and time: $S_DATE $S_TIME"
capture log close
 
 
 
** EOF