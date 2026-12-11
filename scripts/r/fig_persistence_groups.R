# fig_persistence_groups.R -- descriptive figure (added 2026-10-16; decisions.md same date).
# DESCRIPTIVE, not pre-registered. Number of maquis per arm and period, by the
# share of their recorded days with any wild meat sale: none, 1-25%, 26-75%,
# over 75%. Three bars per arm (baseline, contract, follow-up), so the shift of
# the whole distribution is visible without classifying maquis against their
# own baseline (Ivo, 2026-10-16: relative classes such as "reduced" hid that
# most treated lapses were one or two days). "None" means no sale on the
# recorded days of that period, not a permanent stop.
# Reads processed/fieldexperiment_daily.dta (maquis_id/treat/phase/outcome only;
# identifier columns are never touched). Estimation sample (53 maquis).
# Output: results/figures/fig_persistence_groups.png
#         results/estimates/persistence_bands.csv (counts behind the figure)

if (!exists("theme_maquis")) source("theme_maquis.R")
suppressPackageStartupMessages({
  library(haven)
  library(dplyr)
})

d <- as.data.frame(read_dta(file.path(maquis_analysis_root(), "processed",
                                      "fieldexperiment_daily.dta"),
                            col_select = c(maquis_id, treat, phase_num, has_baseline,
                                           sold_bushmeat_today)))
d <- d[d$has_baseline == 1, ]

m <- d |>
  group_by(maquis_id, treat, phase_num) |>
  summarise(share = 100 * mean(sold_bushmeat_today), .groups = "drop")

band_lab <- c("No recorded sale", "1-25% of days", "26-75% of days", "Over 75% of days",
              "No accounting records")
band <- function(x) cut(x, c(-Inf, 0, 25, 75, Inf), labels = band_lab[1:4])

ph_lab <- c("Baseline\n(2 weeks)", "Contract\n(4 weeks)", "Follow-up\n(2 weeks)")
arms <- c("Poster+compensation", "Poster")

# all maquis x all phases, so maquis without records in a period are shown
grid <- expand.grid(maquis_id = unique(m$maquis_id), phase_num = 1:3)
grid$treat <- m$treat[match(grid$maquis_id, m$maquis_id)]
g <- grid |>
  left_join(m |> select(maquis_id, phase_num, share), by = c("maquis_id", "phase_num")) |>
  mutate(b = ifelse(is.na(share), "No accounting records", as.character(band(share))),
         b = factor(b, levels = rev(band_lab)),
         phase = factor(ph_lab[phase_num], levels = ph_lab),
         arm = factor(ifelse(treat == 1, arms[1], arms[2]), levels = arms))

cnt <- g |> count(arm, phase, b, .drop = FALSE) |> filter(n > 0)
print(as.data.frame(cnt))
tot <- cnt |> group_by(arm, phase) |> summarise(n = sum(n), .groups = "drop")
stopifnot(all(tot$n[tot$arm == arms[1]] == 31), all(tot$n[tot$arm == arms[2]] == 22))
write.csv(cnt |> mutate(phase = sub("\n", " ", phase)),
          file.path(maquis_analysis_root(), "results", "estimates", "persistence_bands.csv"),
          row.names = FALSE)

# "no recorded sale" in Okabe-Ito teal; selling intensity as a yellow-orange-brown
# ramp (darker = more days with a wild meat sale). Avoids the arm colours
# (vermilion / sky blue) used elsewhere in the paper. Grey ramp was hard to read.
band_col <- c(`No recorded sale` = unname(okabe_ito[["teal"]]), `1-25% of days` = "#FEE391",
              `26-75% of days` = "#F39C2C", `Over 75% of days` = "#8C3A0E",
              `No accounting records` = "#FFFFFF")
txt_col <- c(`No recorded sale` = "white", `1-25% of days` = "black",
             `26-75% of days` = "black", `Over 75% of days` = "white",
             `No accounting records` = "black")

p <- ggplot(cnt, aes(phase, n, fill = b)) +
  geom_col(width = 0.72, colour = "grey35", linewidth = 0.25) +
  # counts printed on segments with >= 2 maquis (thin 1-maquis segments overlap;
  # exact counts in persistence_bands.csv)
  geom_text(aes(label = ifelse(n >= 2, n, ""), colour = b), position = position_stack(vjust = 0.5),
            size = pt_to_size(8), show.legend = FALSE) +
  facet_wrap(~arm, scales = "free_x") +
  scale_fill_manual(values = band_col, breaks = band_lab,
                    name = "Share of recorded days with a wild meat sale") +
  scale_colour_manual(values = txt_col, guide = "none") +
  scale_y_continuous(expand = expansion(mult = c(0, 0.02)), breaks = seq(0, 30, 10)) +
  labs(x = NULL, y = "Number of maquis") +
  guides(fill = guide_legend(nrow = 2, byrow = TRUE, title.position = "top")) +
  theme_maquis() +
  theme(legend.position = "bottom", panel.grid.major.x = element_blank())

save_fig(p, "persistence_groups", width = "double", height = 4.0)
