# run_all_figures.R — render all R figures for the field study paper.
# Run from any directory; paths are auto-detected via maquis_analysis_root().
#
# Usage: Rscript run_all_figures.R
#   or from R: source("run_all_figures.R")

cat("=== Rendering all R figures ===\n")

ofile <- tryCatch(sys.frame(1)$ofile, error = function(e) NULL)
script_dir <- if (!is.null(ofile)) dirname(ofile) else getwd()
setwd(script_dir)

source("theme_maquis.R")

scripts <- c(
  # Added 2026-10-21: raw-data quality and consistency checks, run before any figure;
  # stops the run if a hard check fails (decisions.md 2026-10-21).
  "check_raw_data_quality.R",
  "fig_selection.R",
  "fig_contract_effects.R",
  "fig_followup_effects.R",
  "fig_treatment_effects.R",
  "fig_endline_survey.R",
  "fig_persistence.R",
  "fig_profits_substitution.R",   # raincloud version (writes _raincloud.png, kept as backup)
  # ADOPTED 2026-09-04 (IS): daily treatment-effect ribbons are Figure 2.
  # Overwrites fig_profits_substitution.png, which the manuscript references.
  "fig_profits_substitution_daily.R",
  "fig_ate.R",                    # single-panel profits (superseded in main text; kept for slides)
  "fig_ate_phases.R",
  "fig_demand_curve.R",
  "fig_cost_effectiveness.R",
  "fig_donations_pooled.R",
  # SI figures (ported from Stata to the Okabe-Ito house style)
  "fig_profits_revenue_daily_SI.R",
  "fig_map.R",
  # "fig_power_simulation.R",  # dropped 2026-12-08 (IS): MDE now from the fitted model, see decisions.md
  "fig_wta_bins.R",
  "fig_bushmeat_time.R",
  "fig_sales_by_maquis.R",
  # Registered 2026-10-12: cited in the manuscript but previously not rendered by
  # this master (verification step 1). The 6-panel is a main-text figure and reads
  # profit_distribution_maquis.csv, so it runs after the scripts above.
  "fig_price_stability_SI.R",
  "fig_profit_distribution_SI.R",
  "fig_merged_6panel.R",
  # Diagnostic, not used in the manuscript, but registered so a full render
  # leaves no figure behind at a stale resolution.
  "fig_wta_reliance.R",
  # Added 2026-10-16 (decisions.md): descriptive per-maquis heterogeneity, SI.
  "fig_maquis_volume_scatter.R",
  # Added 2026-10-16: stopped / reduced / same by arm and period (persistence).
  "fig_persistence_groups.R",
  # Added 2026-10-16: maquis x day grid of recorded wild meat sales (draft).
  "fig_daily_grid.R",
  # Added 2026-12-09 (audit B2): writer of main-text Figure 1 (fig_daily_grid_main.png); it was outside
  # this master, so Figure 1 in the draft was a 19 Nov render with 53 rows.
  "fig_daily_grid_main.R",
  # Added 2026-10-21: PAP-outcome Figure 1 (daily + weekly overlay) and the SI table of the
  # Figure 1 outcomes under the three winsorizing variants (decisions.md 2026-10-21).
  "fig_main_results_v2.R",
  # Registered 2026-11-02: SI figure of the restaurants with the largest profit declines; it was
  # cited in the SI but not rendered by this master.
  "fig_profit_outliers_SI.R",
  "tbl_profit_gap_sensitivity.R",   # 2026-11-02: writer of profit_outlier_sensitivity.csv (SI profit section)
  "tbl_winsor_robustness.R",
  # "tbl_definition_robustness.R",   # removed 2026-12-09 (IS): snail/frog variant not reported; run on referee request
  # PAP robustness checks and H4 spatial table (02_robustness_pap_checks.do)
  "tbl_pap_robustness.R",
  # Added 2026-10-22: SI tables of the twelve-month follow-up (02_analysis_followup_change.do)
  # and of openness in the balanced endline/12-month panel (02_analysis_openness_trajectory.do).
  "tbl_followup_change.R",
  "tbl_openness_trajectory.R",
  # Added 2026-10-23: SI Table S24 (wild meat dish price premium, from dish-level accounting data) and the
  # Yopougon consumption share from the 2024 consumer survey (drivers_consumption/data_processed).
  "tbl_price_premium.R",
  "est_yopougon_consumption.R",
  # Added 2026-12-10: within-arm change in dishes (main-text sentence on replaced wild meat dishes).
  "est_within_arm_dishes.R",
  "tbl_yopougon_appeal.R"
)

# Public replication run (2026-12-10): without the restricted raw data (01_data_raw three levels above the
# analysis root), the scripts that need it are skipped: the map (coordinates, shapefiles). Its output is
# listed as restricted in the README.
PUBLIC <- !dir.exists(file.path(maquis_analysis_root(), "..", "..", "..", "01_data_raw"))
restricted <- c("fig_map.R")
for (s in scripts) {
  if (PUBLIC && s %in% restricted) {
    cat(sprintf("  SKIPPED %s (needs restricted data)\n", s))
    next
  }
  cat(sprintf("  Running %s...\n", s))
  source(s)
}

# Python figures (registered 2026-11-02; both were cited but not rendered by any master):
# main-text Figure 5 (study design timeline, moved from presentations/) and the SI participant
# flow (TikZ, needs pdflatex and pdftoppm on PATH).
for (py in c("fig_study_design.py", "fig_participant_flow.py")) {
  cat(sprintf("  Running %s...\n", py))
  rc <- system2("python", file.path("..", py))
  if (rc != 0) stop(py, " failed (exit ", rc, ")")
}

cat("=== All R figures rendered ===\n")
