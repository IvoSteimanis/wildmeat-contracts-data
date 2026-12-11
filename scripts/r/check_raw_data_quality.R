# check_raw_data_quality.R  (2026-10-21; from scripts/_dev/raw_distribution_check.R)
# Data quality and consistency checks on the raw (not winsorized) daily accounting data in the
# estimation sample, run before any figure. Complements the photo verification (CLEANING.md),
# which checks one sheet at a time and cannot see errors repeated across days or restaurants.
#
# HARD checks stop the pipeline if any restaurant-day fails them:
#   wild meat dishes > all dishes; wild meat revenue > all revenue; wild-meat sale indicator
#   disagrees with the dish count; revenue without dishes or dishes without revenue;
#   profit != revenue - expenses (1 CFA tolerance); duplicate restaurant-days.
# SOFT flags are listed for review and do not stop the run (thresholds relative to each
#   restaurant's own median, so restaurant size does not drive them; REL = 5):
#   line sums vs the owner's own daily total (> 20% apart), revenue / dishes / expenses /
#   price per wild dish / price per other dish beyond REL x or below 1/REL x the own median.
#   Result of the first review (2026-10-21, decisions.md): all soft flags left as keyed; the
#   high wild-meat prices of 609, 610, 618 are shared plates, checked on the sheets.
#
# Outputs (no names, no free text):
#   results/estimates/data_quality_checks.csv           counts per check (aggregate)
#   processed/data_audit/data_quality_flags.csv         one row per soft-flagged restaurant-day
#   results/figures/diagnostics/diag_raw_distributions.png
#   results/figures/diagnostics/diag_raw_by_maquis.png
suppressMessages({library(haven); library(dplyr); library(ggplot2); library(tidyr)})
if (!exists("maquis_analysis_root")) source("theme_maquis.R")
ROOT <- maquis_analysis_root()
EUR <- 655.957
REL <- 5

d <- read_dta(file.path(ROOT, "processed", "fieldexperiment_daily.dta")) %>% filter(est_sample == 1) %>%
  mutate(date = as.Date(sales_date), arm = ifelse(treat == 1, "P+C", "Poster"),
         phase = c("Baseline", "Contract", "Follow-up")[phase_num],
         nonwild_sold = summed_sales - total_bushmeat_sold,
         nonwild_rev = summed_revenues - total_bushmeat_revenue,
         p_wild = ifelse(total_bushmeat_sold > 0, total_bushmeat_revenue / total_bushmeat_sold, NA),
         p_nonwild = ifelse(nonwild_sold > 0, nonwild_rev / nonwild_sold, NA)) %>%
  group_by(maquis_id) %>%
  mutate(med_rev = median(summed_revenues[summed_revenues > 0], na.rm = TRUE),
         med_sales = median(summed_sales[summed_sales > 0], na.rm = TRUE),
         med_exp = median(summed_expenses[summed_expenses > 0], na.rm = TRUE),
         med_pw = median(p_wild, na.rm = TRUE), med_pn = median(p_nonwild, na.rm = TRUE)) %>% ungroup()

rel_out <- function(x, m) !is.na(x) & !is.na(m) & x > 0 & (x > REL * m | x < m / REL)
dup <- duplicated(d[, c("maquis_id", "date")]) | duplicated(d[, c("maquis_id", "date")], fromLast = TRUE)
hard <- with(d, data.frame(
  wild_dishes_gt_total = total_bushmeat_sold > summed_sales,
  wild_rev_gt_total    = total_bushmeat_revenue > summed_revenues,
  sale_flag_mismatch   = (sold_bushmeat_today > 0) != (total_bushmeat_sold > 0),
  rev_without_dishes   = (summed_revenues > 0) != (summed_sales > 0),
  profit_identity      = abs(daily_profit - (summed_revenues - summed_expenses)) > 1,
  duplicate_day        = dup))
soft <- with(d, data.frame(
  revenue_vs_owner_total  = !is.na(daily_revenue_reported) & daily_revenue_reported > 0 &
                              abs(summed_revenues - daily_revenue_reported) > 0.2 * daily_revenue_reported,
  expenses_vs_owner_total = !is.na(daily_expenses_reported) & daily_expenses_reported > 0 &
                              abs(summed_expenses - daily_expenses_reported) > 0.2 * daily_expenses_reported,
  revenue_rel_own   = rel_out(summed_revenues, med_rev),
  dishes_rel_own    = rel_out(summed_sales, med_sales),
  expenses_rel_own  = rel_out(summed_expenses, med_exp),
  wild_price_rel_own    = rel_out(p_wild, med_pw),
  nonwild_price_rel_own = rel_out(p_nonwild, med_pn)))
hard[is.na(hard)] <- FALSE; soft[is.na(soft)] <- FALSE

# not named count(): this script is sourced first by run_all_figures.R, and a global count() masks dplyr::count in
# every later script (2026-11-02)
flag_count <- function(F, type) data.frame(check = names(F), type = type,
  restaurant_days = sapply(F, sum), restaurants = sapply(F, function(x) n_distinct(d$maquis_id[x])), row.names = NULL)
summ <- rbind(flag_count(hard, "hard (stops the run)"), flag_count(soft, "soft (review)"))
summ <- rbind(summ, data.frame(check = "restaurant-days checked", type = "info", restaurant_days = nrow(d),
                               restaurants = n_distinct(d$maquis_id)))
write.csv(summ, file.path(ROOT, "results", "estimates", "data_quality_checks.csv"), row.names = FALSE)
print(summ, row.names = FALSE)

flags <- bind_cols(d %>% select(maquis_id, date, arm, phase, summed_sales, total_bushmeat_sold, summed_revenues,
                                total_bushmeat_revenue, summed_expenses, daily_profit, daily_revenue_reported,
                                daily_expenses_reported, p_wild, p_nonwild, med_rev, med_pw, med_pn,
                                day_photo_verified), soft) %>%
  mutate(n_flags = rowSums(soft)) %>% filter(n_flags > 0) %>% arrange(desc(n_flags), maquis_id, date)
dir.create(file.path(ROOT, "processed", "data_audit"), showWarnings = FALSE)
write.csv(flags, file.path(ROOT, "processed", "data_audit", "data_quality_flags.csv"), row.names = FALSE)

# ---- figures -------------------------------------------------------------------
fig_dir <- file.path(ROOT, "results", "figures", "diagnostics")
dir.create(fig_dir, showWarnings = FALSE, recursive = TRUE)
long <- d %>% transmute(arm,
  `Dishes/day` = summed_sales, `Wild meat dishes/day` = total_bushmeat_sold,
  `Revenue (EUR/day)` = summed_revenues / EUR, `Wild meat revenue (EUR/day)` = total_bushmeat_revenue / EUR,
  `Expenses (EUR/day)` = summed_expenses / EUR, `Profit (EUR/day)` = daily_profit / EUR,
  `Price per wild meat dish (EUR)` = p_wild / EUR, `Price per other dish (EUR)` = p_nonwild / EUR,
  `Revenue: line sum minus owner total (EUR)` = (summed_revenues - daily_revenue_reported) / EUR) %>%
  pivot_longer(-arm, names_to = "var", values_to = "v") %>% filter(!is.na(v)) %>%
  mutate(var = factor(var, levels = unique(var)))
cuts <- long %>% group_by(var) %>% summarise(p01 = quantile(v, 0.01), p99 = quantile(v, 0.99), .groups = "drop")
p1 <- ggplot(long, aes(v, fill = arm)) +
  geom_histogram(bins = 60, alpha = 0.6, position = "identity") +
  geom_vline(data = cuts, aes(xintercept = p01), linetype = "dashed", colour = "grey30", linewidth = 0.3) +
  geom_vline(data = cuts, aes(xintercept = p99), linetype = "dashed", colour = "grey30", linewidth = 0.3) +
  facet_wrap(~var, scales = "free", ncol = 3) +
  scale_y_sqrt() + scale_fill_manual(values = c(Poster = col_control, `P+C` = col_treatment), name = NULL) +
  labs(x = "raw value (dashed: 1st and 99th percentile, the winsorizing cut-offs)",
       y = "restaurant-days (square-root scale)") +
  theme_minimal(base_size = 8) + theme(legend.position = "bottom")
ggsave(file.path(fig_dir, "diag_raw_distributions.png"), p1, width = 9, height = 8, dpi = 200, bg = "white")

rr <- d %>% filter(summed_revenues > 0) %>% mutate(ratio = summed_revenues / med_rev, out = ratio > REL | ratio < 1 / REL)
ord <- rr %>% group_by(maquis_id) %>% summarise(m = first(med_rev), .groups = "drop") %>% arrange(m)
rr$mq <- factor(rr$maquis_id, levels = ord$maquis_id)
p2 <- ggplot(rr, aes(ratio, mq)) +
  geom_vline(xintercept = c(1 / REL, REL), linetype = "dashed", colour = "grey50", linewidth = 0.3) +
  geom_vline(xintercept = 1, colour = "grey50", linewidth = 0.3) +
  geom_jitter(aes(colour = out), height = 0.15, width = 0, size = 0.5, alpha = 0.6) +
  scale_x_log10() + scale_colour_manual(values = c(`FALSE` = "grey40", `TRUE` = "red"), guide = "none") +
  facet_grid(~phase) +
  labs(x = sprintf("daily revenue / restaurant's own median (log scale; dashed: %dx and 1/%dx)", REL, REL),
       y = "restaurant (sorted by median revenue)") +
  theme_minimal(base_size = 7) + theme(axis.text.y = element_text(size = 4.5))
ggsave(file.path(fig_dir, "diag_raw_by_maquis.png"), p2, width = 9, height = 9, dpi = 200, bg = "white")

# hard checks last, so the summary and figures exist even when the run stops
if (any(colSums(hard) > 0)) {
  bad <- names(hard)[colSums(hard) > 0]
  stop("Data quality HARD check failed: ", paste(bad, collapse = ", "),
       ". See results/estimates/data_quality_checks.csv. The data are frozen (2026-10-19); ",
       "any change is a logged deviation in decisions.md.")
}
cat(sprintf("Data quality checks passed: %d restaurant-days; %d soft-flagged for review\n", nrow(d), nrow(flags)))
