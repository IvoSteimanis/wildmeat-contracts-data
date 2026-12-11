# fig_price_stability_SI.R
# SI figure: average dish prices across study phases
# Shows non-wild meat prices are stable in both groups
# Wild meat prices shown for poster group only (treatment stopped selling)

library(haven)
library(dplyr)
library(ggplot2)
if (!exists("theme_maquis")) source("theme_maquis.R")   # display-label lookup

source("theme_ivo.R")                                    # vendored copy (2026-12-10: no user paths)
data_root <- maquis_analysis_root()

sales <- read_dta(file.path(data_root, "processed/daily_raw_sales.dta"))
daily <- read_dta(file.path(data_root, "processed/daily_raw_summary.dta")) %>%
  select(day_id, sales_date)

# Estimation sample only (2026-10-16): maquis without baseline days (279) have
# no baseline price, so they are dropped (flag from fieldexperiment_daily.dta).
est_flag <- read_dta(file.path(data_root, "processed/fieldexperiment_daily.dta")) %>%
  distinct(maquis_id, has_baseline)

d <- sales %>%
  left_join(daily, by = "day_id") %>%
  inner_join(est_flag %>% filter(has_baseline == 1) %>% select(maquis_id), by = "maquis_id") %>%
  filter(!is.na(price_per_dish), price_per_dish > 0) %>%
  mutate(
    phase = case_when(
      sales_date >= as.Date("2025-05-12") & sales_date <= as.Date("2025-05-25") ~ PERIOD_LAB[["1"]],
      sales_date >= as.Date("2025-05-26") & sales_date <= as.Date("2025-06-22") ~ PERIOD_LAB[["2"]],
      sales_date >= as.Date("2025-06-23") & sales_date <= as.Date("2025-07-06") ~ PERIOD_LAB[["3"]],
      TRUE ~ NA_character_
    ),
    phase = factor(phase, levels = unname(PERIOD_LAB)),
    type = ifelse(is_bushmeat == 1, "Wild meat", "Non-wild meat"),
    arm = ifelse(grepl("Affiche", treatment), ARM_LAB[["control"]], ARM_LAB[["treatment"]])
  ) %>%
  filter(!is.na(phase))

cfa_per_eur <- 655.957

# --- Non-wild meat: both groups, all phases ---
nonwm <- d %>%
  filter(type == "Non-wild meat", dish_category != 5) %>%  # dish prices: drinks excluded (decisions.md 2026-11-02)
  group_by(maquis_id, arm, phase) %>%
  summarise(mean_price = mean(price_per_dish, na.rm = TRUE), .groups = "drop") %>%
  group_by(arm, phase) %>%
  summarise(
    y = mean(mean_price) / cfa_per_eur,
    se = sd(mean_price) / sqrt(n()) / cfa_per_eur,
    n = n(), .groups = "drop"
  )

# Force y-axis to start near 0 so scale is honest
cat(sprintf("PRICE_N restaurants %d | non-wild meat dish records (drinks excluded) %d | wild meat dish records, poster %d\n",
            n_distinct(d$maquis_id),
            nrow(filter(d, type == "Non-wild meat", dish_category != 5)),
            nrow(filter(d, type == "Wild meat", arm == "Poster"))))
p_nonwm <- ggplot(nonwm, aes(x = phase, y = y, color = arm, group = arm)) +
  geom_pointrange(aes(ymin = y - 1.96 * se, ymax = y + 1.96 * se),
                  position = position_dodge(0.3), size = 0.5) +
  geom_line(position = position_dodge(0.3), linewidth = 0.6) +
  scale_color_manual(values = pal_group(2)) +
  scale_y_continuous(limits = c(0, NA), expand = expansion(mult = c(0, 0.1))) +
  labs(x = NULL, y = "Average dish price (EUR)", color = NULL,
       subtitle = "Non-wild meat dishes") +
  theme_ivo() +
  theme(legend.position = "none")

# --- Wild meat: poster group only ---
wm <- d %>%
  filter(type == "Wild meat", arm == "Poster") %>%
  group_by(maquis_id, phase) %>%
  summarise(mean_price = mean(price_per_dish, na.rm = TRUE), .groups = "drop") %>%
  group_by(phase) %>%
  summarise(
    y = mean(mean_price) / cfa_per_eur,
    se = sd(mean_price) / sqrt(n()) / cfa_per_eur,
    n = n(), .groups = "drop"
  ) %>%
  mutate(arm = "Poster")

p_wm <- ggplot(wm, aes(x = phase, y = y, group = 1)) +
  geom_pointrange(aes(ymin = y - 1.96 * se, ymax = y + 1.96 * se),
                  color = pal_group(2)[1], size = 0.5) +
  geom_line(color = pal_group(2)[1], linewidth = 0.6) +
  scale_y_continuous(limits = c(0, NA), expand = expansion(mult = c(0, 0.1))) +
  labs(x = NULL, y = "Average dish price (EUR)",
       subtitle = "Wild meat dishes (poster group only)") +
  theme_ivo()

library(patchwork)
p <- p_nonwm + p_wm +
  plot_layout(widths = c(1, 1)) +
  plot_annotation(tag_levels = "a") &
  theme(legend.position = "bottom")

# Put shared legend from the non-wm panel
p <- p_nonwm + p_wm +
  plot_layout(widths = c(1, 1), guides = "collect") &
  theme(legend.position = "bottom")

ggsave_ivo(
  file.path(data_root, "results/figures/fig_price_stability.png"),
  p, width = "double"
)
cat("Saved fig_price_stability.png\n")
