# fig_profit_distribution_SI.R
# SI figure: daily profit distribution relative to own baseline mean
# Panel a: density during contract — poster, poster+comp (raw), poster+comp (net of compensation)
# Panel b: share of days at or above baseline, by phase and arm, with net-of-compensation bar

library(dplyr)
library(ggplot2)

if (!exists("maquis_analysis_root")) source("theme_maquis.R")
source("theme_ivo.R")                                    # vendored copy (2026-12-10: no user paths)
data_root <- maquis_analysis_root()

d <- read.csv(file.path(data_root, "results/estimates/profit_distribution_daily.csv"))

# Daily compensation: 50,000 CFA/week / 7 days / 655.957 CFA/EUR
daily_comp_eur <- 50000 / 7 / 655.957

d <- d %>%
  filter(!is.na(profit_vs_baseline), phase_num != "") %>%
  mutate(
    arm = factor(ifelse(treat == "Control", "Poster", "Poster+Compensation"),
                 levels = c("Poster", "Poster+Compensation")),
    phase = factor(phase_num,
                   levels = c("Baseline", "Contract period", "Follow-up"),
                   labels = c("Baseline", "Contract", "Post-contract")),
    # Net of compensation: add daily payment to treatment group's profit
    profit_net = ifelse(treat != "Control" & phase == "Contract",
                        profit_vs_baseline + daily_comp_eur,
                        profit_vs_baseline)
  )

cols <- pal_group(2)
col_net <- "#009E73"  # Okabe-Ito teal for the net-of-compensation

# --- Panel a: densities during contract period only ---
# Three curves: poster (blue), poster+comp raw (orange), poster+comp net (green)
d_contract <- d %>% filter(phase == "Contract")

d_density <- bind_rows(
  d_contract %>%
    filter(arm == "Poster") %>%
    mutate(group = "Poster", x = profit_vs_baseline),
  d_contract %>%
    filter(arm == "Poster+Compensation") %>%
    mutate(group = "Poster+Comp (raw)", x = profit_vs_baseline),
  d_contract %>%
    filter(arm == "Poster+Compensation") %>%
    mutate(group = "Poster+Comp (net of compensation)", x = profit_net)
) %>%
  mutate(group = factor(group, levels = c("Poster", "Poster+Comp (raw)",
                                           "Poster+Comp (net of compensation)")))

p1 <- ggplot(d_density, aes(x = x, fill = group, color = group)) +
  geom_density(alpha = 0.2, linewidth = 0.7) +
  geom_vline(xintercept = 0, linetype = "dashed", color = "grey40") +
  scale_fill_manual(values = c(cols[1], cols[2], col_net)) +
  scale_color_manual(values = c(cols[1], cols[2], col_net)) +
  coord_cartesian(xlim = c(-150, 150)) +
  labs(
    x = "Daily profit relative to own baseline mean (EUR)",
    y = "Density",
    fill = NULL, color = NULL,
    title = "Contract period"
  ) +
  theme_ivo() +
  theme(legend.position = "bottom",
        legend.text = element_text(size = 8))

# --- Panel b: share of days above baseline, all phases ---
# For the treatment group during contract, add a "net" bar
day_shares <- d %>%
  group_by(arm, phase) %>%
  summarise(
    n = n(),
    pct_above = 100 * sum(profit_vs_baseline >= 0) / n,
    .groups = "drop"
  ) %>%
  mutate(type = "Raw")

# Net-of-compensation for treatment during contract
net_share <- d %>%
  filter(arm == "Poster+Compensation", phase == "Contract") %>%
  summarise(
    n = n(),
    pct_above = 100 * sum(profit_net >= 0) / n,
    .groups = "drop"
  ) %>%
  mutate(arm = factor("Poster+Compensation",
                      levels = c("Poster", "Poster+Compensation")),
         phase = factor("Contract",
                        levels = c("Baseline", "Contract", "Post-contract")),
         type = "Net of compensation")

bar_data <- bind_rows(day_shares, net_share) %>%
  mutate(bar_label = ifelse(type == "Net of compensation",
                            paste0("+ comp.\n", round(pct_above), "%"),
                            paste0(round(pct_above), "%")),
         bar_group = ifelse(type == "Net of compensation",
                            "Poster+Comp\n(net)", as.character(arm)))

# Simple approach: dodge all bars, highlight the net bar
bar_data2 <- day_shares %>%
  bind_rows(net_share)

bar_data2$fill_col <- case_when(
  bar_data2$arm == "Poster" ~ cols[1],
  bar_data2$type == "Net of compensation" ~ col_net,
  TRUE ~ cols[2]
)

bar_data2$label <- paste0(round(bar_data2$pct_above), "%")
bar_data2$dodge_group <- ifelse(bar_data2$type == "Net of compensation",
                                 "net", as.character(bar_data2$arm))

p2 <- ggplot(bar_data2, aes(x = phase, y = pct_above, fill = fill_col,
                             group = dodge_group)) +
  geom_col(position = position_dodge(0.75), width = 0.65) +
  geom_hline(yintercept = 50, linetype = "dashed", color = "grey40") +
  geom_text(aes(label = label),
            position = position_dodge(0.75), vjust = -0.5, size = 2.8) +
  scale_fill_identity(
    guide = guide_legend(),
    labels = c(setNames(c("Poster", "Poster+Compensation", "Poster+Comp (net of compensation)"),
                         c(cols[1], cols[2], col_net))),
    breaks = c(cols[1], cols[2], col_net)
  ) +
  scale_y_continuous(limits = c(0, 70), breaks = seq(0, 60, 20)) +
  labs(
    x = NULL,
    y = "Days at or above own baseline (%)",
    fill = NULL
  ) +
  theme_ivo() +
  theme(legend.position = "bottom",
        legend.text = element_text(size = 8))

library(patchwork)
p_combined <- p1 / p2 +
  plot_annotation(tag_levels = "a") +
  plot_layout(heights = c(2, 1.5))

ggsave_ivo(
  file.path(data_root, "results/figures/fig_profit_distribution.png"),
  p_combined, width = "double"
)

# --- Tests and shares for the Fig. S14 caption (ported 2026-10-16 from
# exploratory/fig_profit_cdf.R, which wrote a .txt outside the pipeline) ------
# Contract period only. Share = restaurant-days with profit at or above the
# maquis's own baseline mean; KS = two-sample Kolmogorov-Smirnov, two-sided.
poster_vals <- d_contract$profit_vs_baseline[d_contract$arm == "Poster"]
treat_raw   <- d_contract$profit_vs_baseline[d_contract$arm == "Poster+Compensation"]
treat_net   <- d_contract$profit_net[d_contract$arm == "Poster+Compensation"]
ks_raw <- suppressWarnings(ks.test(poster_vals, treat_raw))
ks_net <- suppressWarnings(ks.test(poster_vals, treat_net))
n_maquis_c <- length(unique(d_contract$maquis_id))
tests_out <- data.frame(
  quantity = c("share_at_or_above_baseline", "share_at_or_above_baseline",
               "share_at_or_above_baseline", "ks_test", "ks_test"),
  group = c("Poster", "Poster+Comp raw", "Poster+Comp net of compensation",
            "Poster vs Poster+Comp raw", "Poster vs Poster+Comp net"),
  n_days = c(length(poster_vals), length(treat_raw), length(treat_net),
             length(poster_vals) + length(treat_raw),
             length(poster_vals) + length(treat_net)),
  n_at_or_above = c(sum(poster_vals >= 0), sum(treat_raw >= 0), sum(treat_net >= 0), NA, NA),
  pct = c(100 * mean(poster_vals >= 0), 100 * mean(treat_raw >= 0),
          100 * mean(treat_net >= 0), NA, NA),
  ks_D = c(NA, NA, NA, unname(ks_raw$statistic), unname(ks_net$statistic)),
  ks_p = c(NA, NA, NA, ks_raw$p.value, ks_net$p.value),
  n_maquis = n_maquis_c,
  daily_compensation_eur = daily_comp_eur,
  phase = "Contract",
  stringsAsFactors = FALSE
)
write.csv(tests_out,
          file.path(data_root, "results/estimates/profit_distribution_tests.csv"),
          row.names = FALSE)
print(tests_out)

# Print the key number
net_pct <- net_share$pct_above
cat(sprintf("Net of compensation: %.1f%% of treatment days above baseline (vs 32%% raw)\n", net_pct))
cat("Saved fig_profit_distribution.png\n")
