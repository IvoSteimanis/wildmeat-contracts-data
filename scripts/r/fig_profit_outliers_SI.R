# fig_profit_outliers_SI.R  (2026-10-20)
# Supplementary figure: the six restaurants whose contract-vs-baseline profit change was below
# EUR -50/day (excl. payment; 4 poster+compensation, 2 poster). Weekly means of wild meat revenue,
# other revenue and profit (EUR/day), weeks relative to contract start (week midpoints, as Fig. 1c/d).
# Restaurants are anonymised (arm + rank by baseline wild meat revenue share). Selection rule and
# values: scripts/_dev/profit_outlier_diagnostic.R, decisions.md 2026-10-20.
source("theme_maquis.R")
suppressMessages({library(ggplot2); library(haven); library(dplyr)})

EUR <- 655.957
CONTRACT_START <- as.Date("2025-05-26")
THRESH <- -50

d <- read_dta(file.path("..", "..", "processed", "fieldexperiment_daily.dta")) %>% filter(has_baseline == 1) %>%
  mutate(arm = ifelse(treat == 1, "Poster+Compensation", "Poster"),
         rev = summed_revenues_w / EUR, wrev = total_bushmeat_revenue_w / EUR, nrev = summed_dish_revenues_w / EUR - wrev,
         prof = daily_profit_w / EUR,
         week_rel = floor(as.numeric(as.Date(sales_date) - CONTRACT_START) / 7))

pdm <- read.csv(file.path("..", "..", "results", "estimates", "profit_distribution_maquis.csv"), stringsAsFactors = FALSE)
sel <- pdm$maquis_id[period_code(pdm$phase_num) == 2 & pdm$mean_vs_baseline < THRESH]

info <- d %>% filter(maquis_id %in% sel) %>% group_by(maquis_id, arm) %>%
  summarise(share = 100 * sum(wrev[phase_num == 1], na.rm = TRUE) / sum(rev[phase_num == 1], na.rm = TRUE),
            .groups = "drop") %>%
  arrange(desc(arm == "Poster+Compensation"), desc(share)) %>%
  group_by(arm) %>% mutate(k = row_number()) %>% ungroup() %>%
  mutate(lab = sprintf("%s %d (wild meat %.0f%% of pre-contract revenue)",
                       ifelse(arm == "Poster", "Poster", "P+C"), k, share))

wk <- d %>% filter(maquis_id %in% sel) %>% group_by(maquis_id, week_rel) %>%
  summarise(`Wild meat revenue` = mean(wrev, na.rm = TRUE), `Other revenue` = mean(nrev, na.rm = TRUE),
            Profit = mean(prof, na.rm = TRUE), .groups = "drop") %>%
  tidyr::pivot_longer(-c(maquis_id, week_rel), names_to = "series", values_to = "eur") %>%
  left_join(info[, c("maquis_id", "lab")], by = "maquis_id") %>%
  mutate(lab = factor(lab, levels = info$lab),
         series = factor(series, levels = c("Wild meat revenue", "Other revenue", "Profit")),
         x = week_rel + 0.5)

p <- ggplot(wk, aes(x, eur, colour = series)) +
  annotate("rect", xmin = 0, xmax = 4, ymin = -Inf, ymax = Inf, fill = col_contract, alpha = 0.06) +
  geom_vline(xintercept = c(0, 4), linetype = "dashed", linewidth = 0.3, colour = "grey45") +
  geom_hline(yintercept = 0, linewidth = 0.35) +
  geom_line(linewidth = 0.6) + geom_point(size = 1.3) +
  facet_wrap(~lab, ncol = 2) +
  scale_colour_manual(values = c(`Wild meat revenue` = col_treatment, `Other revenue` = col_control,
                                 Profit = "grey20"), name = NULL) +
  scale_x_continuous(breaks = -2:6, labels = function(x) ifelse(x > 0, paste0("+", x), x), limits = c(-2, 6.5)) +
  labs(x = "Weeks from contract start", y = "EUR per day (weekly mean)") +
  theme_maquis() +
  theme(legend.position = "bottom", panel.grid.minor = element_blank(), panel.grid.major.x = element_blank(),
        strip.text = element_text(size = PT_ANNOT, hjust = 0))
ggsave(file.path("..", "..", "results", "figures", "fig_profit_outliers_SI.png"), p,
       width = 6.5, height = 6.5, dpi = 600, bg = "white")
cat("Saved fig_profit_outliers_SI.png\n")
