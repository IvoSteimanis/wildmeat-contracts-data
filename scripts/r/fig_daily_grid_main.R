# fig_daily_grid.R -- descriptive figure, DRAFT (added 2026-10-16; decisions.md same date).
# DESCRIPTIVE. One row per maquis (estimation sample), one column per calendar
# day: filled if any wild meat sale was recorded that day, light if a day was
# recorded without one, blank if no record. Rows sorted within arm by the share
# of baseline days with a sale, then by the contract-period share. Dashed lines
# mark the start and end of the contract period. Shows timing that the period
# aggregates hide: when lapses occur, whether selling returns at once after
# payments end, entry and exit of individual maquis.
# Reads processed/fieldexperiment_daily.dta (maquis_id/treat/date/phase/outcome
# only; identifier columns are never touched). Row labels = study maquis IDs if
# SHOW_IDS (no names). Cell colour = wild meat dishes sold that day, binned.

if (!exists("theme_maquis")) source("theme_maquis.R")

# Maquis IDs on the rows: TRUE for internal / team use (Ivo, 2026-10-16),
# FALSE for the publication version (IDs carry no meaning for a reader).
SHOW_IDS <- FALSE
suppressPackageStartupMessages({
  library(haven)
  library(dplyr)
})

d <- as.data.frame(read_dta(file.path(maquis_analysis_root(), "processed",
                                      "fieldexperiment_daily.dta"),
                            col_select = c(maquis_id, treat, sales_date, phase_num,
                                           est_sample, sold_bushmeat_today,
                                           total_bushmeat_sold_w)))
d <- d[d$est_sample == 1, ]
d$date <- stata_date(d$sales_date)
# one cell per maquis-day (guard against duplicate day records)
d <- d |> group_by(maquis_id, treat, date, phase_num) |>
  summarise(sold = max(sold_bushmeat_today), dishes = max(total_bushmeat_sold_w),
            .groups = "drop")
# check: a day with a recorded sale has at least one dish and vice versa
cat("Sale days with 0 dishes:", sum(d$sold == 1 & d$dishes <= 0, na.rm = TRUE),
    "| no-sale days with dishes > 0:", sum(d$sold == 0 & d$dishes > 0, na.rm = TRUE), "\n")
print(summary(d$dishes[d$sold == 1]))

ord <- d |> group_by(maquis_id, treat) |>
  summarise(b = mean(sold[phase_num == 1]), c = mean(sold[phase_num == 2]), .groups = "drop") |>
  arrange(treat, b, c, maquis_id) |>
  group_by(treat) |> mutate(row = row_number()) |> ungroup()
d <- d |> left_join(ord |> select(maquis_id, row), by = "maquis_id") |>
  mutate(arm = factor(ifelse(treat == 1, "Poster + compensation", "Poster"),
                      levels = c("Poster + compensation", "Poster")),
         # intensity bins (Ivo, 2026-10-16): wild meat dishes sold that day
         # (total_bushmeat_sold_w, the analysis variable); binned because the
         # distribution is very skewed
         cell = ifelse(sold == 0, "None",
                       as.character(cut(dishes, c(0, 5, 10, 20, 40, Inf),
                                        labels = c("1-5", "6-10", "11-20", "21-40", "Over 40")))),
         cell = factor(cell, levels = c("None", "1-5", "6-10", "11-20", "21-40", "Over 40")))
stopifnot(!anyNA(d$cell))
print(table(d$cell))
cat("Maquis per arm:\n"); print(table(ord$treat))
cat("Maquis-days:", nrow(d), "\n")

# rows as a factor of maquis IDs in sort order: each arm's panel shows only its
# own maquis, so labels cannot be paired with the other arm's rows
d$ylab <- factor(d$maquis_id, levels = ord$maquis_id)

# Continuous colour bar (Ivo, 2026-10-16) on a square-root scale from 1 to the
# maximum (the day-level winsorizing cap), so low volumes stay distinguishable.
# Days recorded without a wild meat sale are drawn grey, outside the colour bar.
dmax <- max(d$dishes, na.rm = TRUE)

# Period boundaries BETWEEN days (Ivo, 2026-10-19: lines through a day's cells
# were misleading): midpoint between the last day of one phase and the first day
# of the next, taken from the data.
mid <- function(a, b) as.Date((as.numeric(a) + as.numeric(b)) / 2, origin = "1970-01-01")
bnd <- c(mid(max(d$date[d$phase_num == 1]), min(d$date[d$phase_num == 2])),
         mid(max(d$date[d$phase_num == 2]), min(d$date[d$phase_num == 3])))
cat("Last baseline / first contract day:", format(max(d$date[d$phase_num == 1])),
    format(min(d$date[d$phase_num == 2])), "\n")
cat("Last contract / first follow-up day:", format(max(d$date[d$phase_num == 2])),
    format(min(d$date[d$phase_num == 3])), "\n")

# second legend for the non-selling cells (grey = recorded day without a wild
# meat sale; white = no record), drawn with an invisible point layer
# anchored on an existing treated maquis-day, so the invisible layer adds no row
anchor <- d[d$arm == "Poster + compensation", ][1, ]
key <- data.frame(date = anchor$date, ylab = anchor$ylab, arm = anchor$arm,
                  k = factor(c("Recorded, no wild meat sale", "No record that day"),
                             levels = c("Recorded, no wild meat sale", "No record that day")))

p <- ggplot(d, aes(date, ylab)) +
  geom_tile(data = d[d$sold == 0, ], fill = "#E6E6E6", height = 0.85, width = 0.9) +
  geom_tile(data = d[d$sold == 1, ], aes(fill = dishes), height = 0.85, width = 0.9) +
  geom_point(data = key, aes(shape = k), alpha = 0) +
  scale_shape_manual(values = c(22, 22), name = NULL,
                     guide = guide_legend(order = 2, override.aes = list(
                       alpha = 1, size = 3, fill = c("#E6E6E6", "white"), colour = "grey60"),
                       nrow = 1)) +
  geom_vline(xintercept = bnd, linetype = "dashed", colour = "grey30", linewidth = 0.35) +
  facet_grid(arm ~ ., scales = "free_y", space = "free_y") +
  # ColorBrewer "Reds" (steps 3-9, lightest near-white steps dropped so a 1-dish
  # day is not confused with the grey no-sale days); a two-colour gradient
  # blended through brown (Ivo, 2026-10-16)
  scale_fill_gradientn(colours = c("#FCBBA1", "#FC9272", "#FB6A4A", "#EF3B2C",
                                   "#CB181D", "#A50F15", "#67000D"), trans = "sqrt",
                      limits = c(1, dmax), breaks = c(1, 5, 10, 20, 40, dmax),
                      name = "Wild meat dishes sold per day",
                      guide = guide_colourbar(order = 1, title.position = "top",
                                              barwidth = unit(5, "cm"),
                                              barheight = unit(0.3, "cm"))) +
  scale_x_date(date_labels = "%d %b", date_breaks = "1 week", expand = c(0.005, 0)) +
  scale_y_discrete(expand = c(0.01, 0)) +
  labs(x = NULL, y = "Restaurants (sorted by pre-contract selling frequency)") +
  theme_maquis() +
  # both legends below the grid, side by side (Ivo, 2026-10-19)
  theme(legend.position = "bottom", legend.box = "horizontal",
        legend.title = element_text(size = 8), legend.text = element_text(size = 7),
        legend.box.spacing = unit(0.2, "cm"),
        panel.grid = element_blank(),
        strip.text.y = element_text(angle = 270),
        axis.text.x = element_text(size = 7),
        axis.text.y = if (SHOW_IDS) element_text(size = 5) else element_blank(),
        axis.ticks.y = element_blank())

save_fig(p, "daily_grid_main", width = "double", height = 5.2)
