# tbl_profit_gap_sensitivity.R  (2026-11-02)
# EXPLORATORY (not in the PAP). SI section "Profit changes of individual restaurants": the Wilcoxon rank-sum
# comparison of restaurant-level profit changes (contract minus pre-contract mean, EUR/day; poster vs poster +
# compensation, with and without the compensation payment) under post hoc data-quality exclusions.
# Moved from scripts/_dev/profit_outlier_diagnostic.R (2026-10-20), which also wrote a free-text notes file
# for IS and was not registered in any master; this script keeps only the test and writes aggregates only.
# Inputs:  processed/fieldexperiment_daily.dta (has_baseline, phase, dates, counts only)
#          results/estimates/profit_distribution_maquis.csv (Stata, 02_analysis_profit_distribution.do)
# Output:  results/estimates/profit_outlier_sensitivity.csv
source("theme_maquis.R")
suppressMessages({library(haven); library(dplyr)})
ROOT <- maquis_analysis_root()
EUR <- 655.957
CONTRACT_END <- as.Date("2025-06-22")
COMP <- 50000 / 7 / EUR                     # daily compensation payment, EUR 10.89

d <- read_dta(file.path(ROOT, "processed", "fieldexperiment_daily.dta"),
              col_select = c("maquis_id", "treat", "phase_num", "sales_date", "has_baseline")) %>%
  filter(has_baseline == 1) %>% mutate(date = as.Date(sales_date))

pdm <- read.csv(file.path(ROOT, "results", "estimates", "profit_distribution_maquis.csv"), stringsAsFactors = FALSE)
pdm <- pdm[period_code(pdm$phase_num) == 2, c("maquis_id", "mean_vs_baseline")]

s <- d %>% group_by(maquis_id, treat) %>% summarise(
  n_base = sum(phase_num == 1),
  # longest run of consecutive unrecorded days up to the end of the contract period
  max_gap = {x <- sort(unique(date[date <= CONTRACT_END])); if (length(x) > 1) max(as.numeric(diff(x)) - 1) else NA_real_},
  .groups = "drop") %>%
  left_join(pdm, by = "maquis_id")
stopifnot(sum(!is.na(s$mean_vs_baseline)) == nrow(s))   # every estimation-sample restaurant has a change

run <- function(keep, label) {
  k <- s[keep, ]
  vp <- k$mean_vs_baseline[k$treat == 0]
  vr <- k$mean_vs_baseline[k$treat == 1]
  vn <- vr + COMP
  data.frame(sample = label, n_excluded = sum(!keep), n_poster = length(vp), n_pc = length(vr),
             mean_poster = mean(vp), mean_pc_excl = mean(vr), mean_pc_incl = mean(vn),
             p_wilcox_incl = wilcox.test(vp, vn)$p.value,     # R default, as in the SI text and figure
             p_wilcox_excl = wilcox.test(vp, vr)$p.value)
}
excl_base <- s$n_base < 5
excl_gap  <- !is.na(s$max_gap) & s$max_gap > 3
res <- rbind(run(rep(TRUE, nrow(s)), "all (main)"),
             run(!excl_base, "excl. < 5 pre-contract days"),
             run(!excl_gap, "excl. gaps > 3 days"),
             run(!excl_base & !excl_gap, "excl. both"))
write.csv(res, file.path(ROOT, "results", "estimates", "profit_outlier_sensitivity.csv"), row.names = FALSE)
cat("Saved profit_outlier_sensitivity.csv\n")
