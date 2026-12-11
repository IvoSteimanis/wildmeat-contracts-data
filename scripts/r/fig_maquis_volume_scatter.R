# fig_maquis_volume_scatter.R -- SI figure (added 2026-10-16; decisions.md same date).
# DESCRIPTIVE, not pre-registered. One point per maquis (estimation sample):
# baseline mean wild meat dishes per day (x) against the contract-period mean
# (left panel) and the follow-up mean (right panel). Diagonal = no change;
# y = 0 = no wild meat sold. Replaces the first draft (fig_maquis_dumbbell.R),
# which was hard to read.
# Maquis at exactly (0, 0) get a small fixed jitter so none is hidden; treated
# maquis without follow-up records are marked below the axis (attrition).
# Reads processed/fieldexperiment_daily.dta (maquis_id/treat/phase/outcomes only;
# identifier columns are never touched). No maquis IDs in the figure.
# Writes results/estimates/contract_slippage.csv (treated maquis with >= 1
# contract-period wild meat sale day; aggregate, no IDs).

if (!exists("theme_maquis")) source("theme_maquis.R")
suppressPackageStartupMessages({
  library(haven)
  library(dplyr)
  library(tidyr)
})

d <- as.data.frame(read_dta(file.path(maquis_analysis_root(), "processed",
                                      "fieldexperiment_daily.dta"),
                            col_select = c(maquis_id, treat, phase_num, has_baseline,
                                           total_bushmeat_sold_w, sold_bushmeat_today)))
d <- d[d$has_baseline == 1 & is.finite(d$total_bushmeat_sold_w), ]

m <- d |>
  group_by(maquis_id, treat, phase_num) |>
  summarise(dishes = mean(total_bushmeat_sold_w),
            sale_days = mean(sold_bushmeat_today), n_days = n(), .groups = "drop")

w <- m |>
  select(maquis_id, treat, phase_num, dishes) |>
  pivot_wider(names_from = phase_num, values_from = dishes, names_prefix = "p") |>
  rename(base = p1, contract = p2, follow = p3)

# slippage: treated maquis with any contract-period sale day
base_rank <- w |> filter(treat == 1) |> mutate(rank = rank(base, ties.method = "first"))
slip <- m |> filter(treat == 1, phase_num == 2, sale_days > 0) |>
  inner_join(base_rank |> select(maquis_id, base, rank), by = "maquis_id") |>
  transmute(baseline_dishes = base, baseline_rank_in_arm = rank,
            contract_sale_day_share = sale_days, contract_dishes = dishes,
            contract_days = n_days) |>
  arrange(desc(baseline_dishes))
cat(sprintf("Treated maquis with >= 1 contract sale day: %d of %d\n",
            nrow(slip), nrow(base_rank)))
write.csv(slip, file.path(maquis_analysis_root(), "results", "estimates",
                          "contract_slippage.csv"), row.names = FALSE)

pts <- w |>
  pivot_longer(c(contract, follow), names_to = "period", values_to = "y") |>
  filter(!is.na(y), !is.na(base)) |>
  mutate(period = factor(period, levels = c("contract", "follow"),
                         labels = c("Contract period", "Follow-up")),
         arm = factor(ifelse(treat == 1, "Poster+compensation", "Poster"),
                      levels = c("Poster+compensation", "Poster")))

cat("Maquis per panel and arm:\n")
print(as.data.frame(dplyr::count(pts, period, arm)))
# One point per maquis. Only maquis at exactly (0, 0) are tied; they get a
# small fixed jitter (seeded, at most 1.5 dishes) so each one stays visible.
set.seed(20261016)
pts <- pts |>
  mutate(origin = base == 0 & y == 0,
         px = ifelse(origin, runif(n(), -1.5, 1.5), base),
         py = ifelse(origin, runif(n(), -1.5, 1.5), y))
cat("Maquis at (0, 0):\n")
print(as.data.frame(dplyr::count(dplyr::filter(pts, origin), period, arm)))

# Treated maquis with a baseline but no follow-up records (attrition): shown in
# the follow-up panel as crosses below the axis at their baseline volume.
gone <- w |>
  filter(treat == 1, !is.na(base), is.na(follow)) |>
  transmute(period = factor("Follow-up", levels = levels(pts$period)),
            px = base, py = -5)
cat("Treated maquis without follow-up records, baseline dishes/day:",
    round(gone$px, 1), "\n")

p <- ggplot(pts, aes(px, py)) +
  geom_abline(slope = 1, intercept = 0, colour = "grey60", linetype = "dashed",
              linewidth = 0.4) +
  geom_point(aes(fill = arm), shape = 21, size = 2.2, colour = "white",
             stroke = 0.35, alpha = 0.9) +
  geom_point(data = gone, shape = 4, size = 2, stroke = 0.7, colour = col_treatment) +
  geom_text(data = gone[1, ], aes(x = min(gone$px) - 1.5, y = -5),
            label = "no follow-up records", hjust = 1, size = pt_to_size(7),
            colour = "grey35") +
  facet_wrap(~period) +
  scale_fill_manual(values = c(`Poster+compensation` = col_treatment,
                               Poster = col_control), name = NULL) +
  scale_x_continuous(limits = c(-2, 62), breaks = seq(0, 60, 20)) +
  scale_y_continuous(limits = c(-7, 62), breaks = seq(0, 60, 20)) +
  coord_equal() +
  labs(x = "Baseline: wild meat dishes per day",
       y = "Wild meat dishes per day") +
  guides(fill = guide_legend(override.aes = list(size = 3))) +
  theme_maquis() +
  theme(legend.position = "bottom")

save_fig(p, "maquis_volume_scatter", width = "double", height = 3.9)
