# Replication package: Temporary voluntary compensation contracts reduce wild meat sales in a zoonotic disease hotspot

Ivo Steimanis, Natalie Struwe, Julian Benda, Cyrille Doho, Esther Blanco, Björn Vollan

This package reproduces the tables and figures of the paper and its Supplementary Information (SI) from
de-identified data. It also contains the data. Please cite it with the Zenodo concept DOI
[10.5281/zenodo.23734932](https://doi.org/10.5281/zenodo.23734932), which always points to the latest version.

## How to reproduce the results

1. **Stata** (version 16 or newer). Open Stata in this folder and run `do run.do`. It detects that the
   restricted raw data are absent, copies the released files from `data/` into `processed/`, and runs every
   analysis script in order. Estimates go to `results/estimates/` (CSV), tables to `results/tables/` (LaTeX).
   All Stata packages are bundled in `scripts/libraries/stata/`; no internet connection is needed.
2. **R** (4.3 or newer). In `scripts/r/`, run `Rscript run_all_figures.R`. It draws the figures from the
   Stata estimates into `results/figures/` and writes the R-made tables. It also calls two Python scripts.
3. Runtime: about 25 minutes (Stata 21 min, R and Python 2 min) on a desktop PC (AMD Ryzen 7 3700X, 8 cores, 32 GB RAM, Windows 11) with Stata 16 MP running on 2 cores.

The table below names, for every exhibit, the script that writes it and the file it produces. Exhibits marked
*restricted* need data that cannot be shared; their scripts are included so the code can be read.

## Exhibits

| Exhibit | What it shows | Script | Output file | Public data |
|---|---|---|---|---|
| Figure 1 | Daily wild meat sales of each restaurant. | `scripts/r/fig_daily_grid_main.R` | `results/figures/fig_daily_grid_main.png` | yes |
| Figure 2 | Effects of compensation on wild meat sales, substitution and profits. | `scripts/r/fig_main_results_v2.R` | `results/figures/fig_main_results_v2.png` | yes |
| Figure 3 | Endline survey evidence by group (about two weeks post-contract). | `scripts/r/fig_endline_survey.R` | `results/figures/fig_endline_survey.png` | yes |
| Figure 4 | Demand for compensation contracts among wild meat sellers in the one-year follow-up survey. | `scripts/r/fig_cost_effectiveness.R` | `results/figures/fig_cost_effectiveness.png` | yes |
| Figure 5 | Seven in ten European participants donated part of their study payment to fund the compensation contracts. | `scripts/r/fig_donations_pooled.R` | `results/figures/fig_donations_pooled.png` | yes |
| Figure 6 | Study design and implementation timeline. | `scripts/fig_study_design.py` | `results/figures/fig_study_design.png` | yes |
| Figure 7 | Study site and restaurant locations in Yopougon, Abidjan. | `scripts/r/fig_map.R` | `results/figures/fig_map.png` | *restricted* |
| Table S1 | Baseline characteristics of restaurants that do and do not sell wild meat | `scripts/02_analysis_intervention_survey.do` | `results/tables/difference_bushmeat_non_bushmeat_maquis.tex` | yes |
| Table S2 | Selective participation among wild meat sellers | `scripts/02_analysis_intervention_survey.do` | `results/tables/participation_selection1.tex` | yes |
| Table S3 | Accounting data balance check: pre-contract period | `scripts/02_analysis_intervention_accounting.do` | `results/tables/pre_intervention_balance.tex` | yes |
| Figure S1 | Contract take-up and selection into the experiment. | `scripts/r/fig_selection.R` | `results/figures/fig_selection.png` | yes |
| Table S4 | Contract take-up by offer and selection into participation | `scripts/02_robustness_selection.do` | `results/tables/selection_models.tex` | yes |
| Figure S2 | Willingness to accept a contract and a poster at baseline. | `scripts/r/fig_wta_bins.R` | `results/figures/fig_wta_bins.png` | yes |
| Table S5 | Concerns with intervention components | `scripts/02_analysis_intervention_survey.do` | `results/tables/concerns_intervention.tex` | yes |
| Figure S3 | Daily accounting outcomes by group across the three periods. | `scripts/r/fig_bushmeat_time.R` | `results/figures/fig_bushmeat_time.png` | yes |
| Table S6 | Difference-in-differences estimates for the six accounting outcomes | `scripts/02_analysis_intervention_accounting.do` | `results/tables/main_did_accounting.tex` | yes |
| Table S7 | Decomposition of dishes and revenue into wild meat and non-wild meat | `scripts/02_robustness_revenue_decomposition.do` | `results/tables/revenue_decomposition.tex` | yes |
| Figure S4 | Cost composition and cost-effectiveness of the compensation program. | `scripts/r/fig_cost_effectiveness.R` | `results/figures/fig_cost_composition_SI.png` | yes |
| Table S8 | Figure 2 outcomes under alternative treatments of extreme values | `scripts/r/tbl_winsor_robustness.R` | `results/tables/winsor_robustness.tex` | yes |
| Table S9 | Robustness checks pre-specified in the pre-analysis plan | `scripts/r/tbl_pap_robustness.R` | `results/tables/pap_robustness.tex` | yes |
| Table S10 (a) | Spillovers to poster restaurants | `scripts/r/tbl_pap_robustness.R` | `results/tables/spillover_h4_fe.tex` | yes |
| Table S10 (b) |  | `scripts/r/tbl_pap_robustness.R` | `results/tables/spatial_spillover.tex` | yes |
| Table S11 (a) | Robustness check: weekly and period-level aggregation | `scripts/02_analysis_intervention_accounting.do` | `results/tables/did_collapse_weeks.tex` | yes |
| Table S11 (b) |  | `scripts/02_analysis_intervention_accounting.do` | `results/tables/did_collapse_phases.tex` | yes |
| Table S12 (a) | Robustness check: wild cluster bootstrap and randomization inference | `scripts/02_robustness_wcb.do` | `results/tables/wcb_robustness.tex` | yes |
| Table S12 (b) |  | `scripts/02_robustness_small_sample.do` | `results/tables/ri_robustness.tex` | yes |
| Table S13 (a) | Robustness to differential attrition and contract take-up | `scripts/02_robustness_attrition_bounds.do` | `results/tables/attrition_bounds.tex` | yes |
| Table S13 (b) |  | `scripts/02_robustness_takeup_bounds.do` | `results/tables/takeup_bounds.tex` | yes |
| Table S13 (c) |  | `scripts/02_robustness_itt_bounds.do` | `results/tables/itt_bounds.tex` | yes |
| Figure S5 | Sensitivity of the pooled demand curve to the sample definition. | `scripts/r/fig_demand_curve.R` | `results/figures/fig_demand_sensitivity.png` | yes |
| Table S14 | Cost-effectiveness under alternative assumptions | `scripts/02_robustness_ce_sensitivity.do` | `results/tables/ce_sensitivity.tex` | yes |
| Figure S6 | Profit changes at the restaurant level. | `scripts/r/fig_main_results_v2.R` | `results/figures/fig_profit_changes_SI.png` | yes |
| Figure S7 | Restaurants with the largest profit declines. | `scripts/r/fig_profit_outliers_SI.R` | `results/figures/fig_profit_outliers_SI.png` | yes |
| Figure S8 | Average dish prices remained stable across the three periods. | `scripts/r/fig_price_stability_SI.R` | `results/figures/fig_price_stability.png` | yes |
| Table S15 | New main dishes and their share of main-dish sales | `scripts/02_analysis_menu_composition.do` | `results/tables/menu_composition.tex` | yes |
| Table S16 | Owner-reported customer reactions to the withdrawal of wild meat | `scripts/02_analysis_customer_reactions.do` | `results/tables/customer_reactions.tex` | yes |
| Table S17 | Wild meat sales one year later compared with before the contracts | `scripts/r/tbl_followup_change.R` | `results/tables/followup_change.tex` | yes |
| Table S18 | Openness to change in the endline and one-year follow-up surveys, balanced panel | `scripts/r/tbl_openness_trajectory.R` | `results/tables/openness_trajectory.tex` | yes |
| Table S19 | Donations, beliefs about program effectiveness, and trust in delivery | `scripts/02_analysis_donor_motives.do` | `results/tables/donor_motives.tex` | yes |
| Table S20 (a) | Wild meat dish prices and residents' views on wild meat | `scripts/r/tbl_price_premium.R` | `results/tables/price_premium.tex` | yes |
| Table S20 (b) |  | `scripts/r/tbl_yopougon_appeal.R` | `results/tables/yopougon_appeal.tex` | yes |
| Figure S9 | Information poster, French version as deployed in Abidjan. | static image (no script) | `results/figures/poster_final_french.png` | yes |
| Figure S10 | Information poster, English translation. | static image (no script) | `results/figures/poster_final_english.png` | yes |
| Figure S11 | Participant flow. | `scripts/fig_participant_flow.py` | `results/figures/fig_participant_flow.png` | yes |

Numbers cited in the text that do not appear in an exhibit are written to `results/estimates/` (CSV) by the
scripts that `run.do` and `run_all_figures.R` run.

## Data

All files are Stata `.dta` with variable and value labels. Each has a codebook in `data/codebooks/` (variable
name, type, label, value label). Monetary values are in CFA francs (1 EUR = 655.957 CFA, fixed parity).

| File | Content | Rows | Variables |
|---|---|---|---|
| `data/2025_baseline_rdy.dta` | Baseline survey 2025: one row per restaurant approached | 444 | 160 |
| `data/2025_endline_rdy.dta` | Endline survey 2025, about two weeks after the contracts ended | 102 | 142 |
| `data/2025_field_study_surveys.dta` | Baseline and endline surveys 2025 stacked: one row per restaurant and survey | 546 | 213 |
| `data/2025_field_study_surveys_anon.dta` | Same surveys, the version read by the take-up and selection scripts | 546 | 213 |
| `data/2026_followup_rdy.dta` | One-year follow-up survey 2026, including the price list for a new contract | 161 | 158 |
| `data/baseline_rdy.dta` | Survey of restaurants in Yopougon 2023 (menus and motives) | 246 | 90 |
| `data/contract_payments_aspaid.dta` | Contract payments as paid, per restaurant (cost-effectiveness) | 33 | 6 |
| `data/control_distances.dta` | Distance from each poster restaurant to the poster and compensation restaurants (no coordinates) | 22 | 4 |
| `data/daily_raw_sales.dta` | Accounting records: one row per dish line per restaurant and day | 13,542 | 20 |
| `data/daily_raw_summary.dta` | Accounting records: daily totals per restaurant | 2,100 | 12 |
| `data/fieldexperiment_daily.dta` | Analysis panel: one row per restaurant and recorded day | 2,087 | 54 |
| `data/inspections.dta` | Inspection visits at restaurants under contract: date and whether wild meat was sold | 99 | 3 |
| `data/prolific_data_rdy.dta` | Online donation experiment with European participants (Prolific) | 2,131 | 51 |
| `data/yopougon_appeal_2024.dta` | Consumer survey 2024, Yopougon respondents: agreement (1-5) with nine statements on wild meat | 153 | 9 |
| `data/yopougon_consumers_2024.dta` | Consumer survey 2024, Yopougon respondents: site and whether they ate wild meat in the past 30 days | 153 | 2 |

`maquis_id` identifies a restaurant across all files. In this release it is a release id: restaurants are
numbered 1 to N in the order of the project's internal ids, so every sort and random draw in the code gives
the same result as on the original data. The key to the internal ids is not released.

## De-identification

`scripts/replication/deidentification_rules.csv` lists every variable of every released file with what was
done to it and why. In short:

- Removed: names (owners, restaurants, contacts), phone and mobile-money details, GPS coordinates, poster
  numbers, device and platform identifiers, survey timestamps, and every free-text answer.
- Replaced: restaurant ids by release ids (above); enumerators by numeric codes; the survey start time by a
  0/1 indicator that the interview took place.
- Derived instead of raw: distances between restaurants (`control_distances`) replace the coordinates.
- Kept: dish names as recorded in the accounting books, because the menu analyses classify dishes from them.

`scripts/99_export_public_data.do` applies these rules to the cleaned data and stops if a file contains a
variable without a rule.

## What cannot be reproduced from the public data

- **Data cleaning.** The cleaning scripts (`scripts/01_*.do`) are included so every cleaning step can be read,
  but they read the identified raw survey and accounting data, which cannot be shared. The released files in
  `data/` are their output, after the de-identification described above.
- **Map of the study site** (`fig_map.R`): needs restaurant coordinates.
- **The two consumer-survey extracts** (`yopougon_*_2024`) come from the 2024 consumer survey of a companion
  paper; the extraction scripts (`scripts/r/extract_yopougon_*.R`) read that survey and are included for reference.

Without these data, `run.do` and `run_all_figures.R` skip the affected scripts and say so in the log.

## Software

- Stata 16 or newer (tested on Stata 16 MP); packages bundled.
- R 4.3 or newer (tested on R 4.3.1), with packages listed at the top of each script in `scripts/r/`
  (mainly `haven`, `dplyr`, `tidyr`, `ggplot2`, `patchwork`, `scales`).
- Python 3.9 or newer with `matplotlib` and `numpy`; `pdflatex` and `pdftoppm` for the participant flow figure.

## Pre-registration and ethics

The pre-analysis plan was registered on the Open Science Framework on 25 April 2025 (https://osf.io/4fw26;
project page https://osf.io/yzqng).
The research protocol received ethical approval from the Board for Ethical Questions in Science of the
University of Innsbruck (Certificate 125/2024) and the Ethics Committee of the School of Business and
Economics of Marburg University.

## License and funding

Data: CC BY 4.0 (`LICENSE`). Code: MIT (`LICENSE-CODE`); the bundled third-party Stata packages keep their
own licenses. Funding: Volkswagen Foundation (Ref. 9C 446) and the Austrian Science
Fund (FWF, Grant DOI 10.55776/F63).
