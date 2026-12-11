# fig_endline_survey.R -- #fig-endline-survey (three panels, Nature-style tags).
# Replaces the Stata cibar placeholder (TODO_endline_survey.png).
# Panel a: share reporting any wild meat sales in the past two weeks
#          (group means + 95% CI from HC3 LPM margins).
# Panels b/c: openness / intentions indices as distributions (violin +
#          respondent points) with group mean + 95% CI overlaid and pairwise
#          comparisons labeled (T vs NP, T vs C).
# Inputs (exported by 02_analysis_intervention_survey.do):
#   results/estimates/endline_survey.csv        respondent-level, no IDs
#   results/estimates/endline_survey_tests.csv  means/CIs + pairwise p-values
# NOTE: violin instead of ggdist raincloud (ggdist broken under ggplot2 4.x).

if (!exists("theme_maquis")) source("theme_maquis.R")
set.seed(20261102)  # the respondent points are jittered horizontally (runif below); fixed so the figure is reproducible

raw <- read_estimates("endline_survey.csv")
tst <- read_estimates("endline_survey_tests.csv")

grp_levels <- c("Non-participants", "Poster", "Poster+Compensation")
grp_cols <- c(`Non-participants` = "grey55",
              Poster   = col_control,
              `Poster+Compensation` = col_treatment)

# Remap from data labels (Control/Treatment) to display labels (Poster/Poster+Compensation)
remap <- c("Non-participants" = "Non-participants",
           "Control" = "Poster",
           "Treatment" = "Poster+Compensation")

if (is.numeric(raw$participation)) {
  raw$group <- factor(grp_levels[raw$participation + 1], levels = grp_levels)
} else {
  raw$group <- factor(remap[as.character(raw$participation)], levels = grp_levels)
}
stopifnot(!any(is.na(raw$group)))

tst$group_display <- remap[as.character(tst$group)]
means <- tst[!is.na(tst$group_display), ]
means$group <- factor(means$group_display, levels = grp_levels)

pval_of <- function(outc, comp) tst$pvalue[tst$outcome == outc & tst$group == comp]
# same thresholds as Figure 1 (fig_main_results_v2.R); no mark below p < 0.05, the paper's significance
# threshold (IS 2026-10-22, replaces the dagger for p < 0.10 of 2026-10-21)
fmt_p <- function(p) ifelse(p < 0.001, "***", ifelse(p < 0.01, "**", ifelse(p < 0.05, "*", "n.s.")))

# bracket helper: horizontal bar with ticks and a p-value label
bracket <- function(x1, x2, y, lab, tick = 0.035 * y) {
  list(
    annotate("segment", x = x1, xend = x2, y = y, yend = y,
             linewidth = 0.3, colour = "grey30"),
    annotate("segment", x = c(x1, x2), xend = c(x1, x2),
             y = y, yend = y - tick, linewidth = 0.3, colour = "grey30"),
    annotate("text", x = (x1 + x2) / 2, y = y + tick * 1.4, label = lab,
             size = 2.2, colour = "grey20")
  )
}

## ---- Panel a: share selling (binary) ---------------------------------------
ma <- means[means$outcome == "Share selling wild meat", ]

pA <- ggplot(ma, aes(x = group, y = estimate * 100, colour = group)) +
  geom_pointrange(aes(ymin = conf_low * 100, ymax = conf_high * 100),
                  size = 0.5, linewidth = 0.8, show.legend = FALSE) +
  geom_text(aes(label = sprintf("%.0f%%", estimate * 100)),
            hjust = -0.55, size = 2.5, show.legend = FALSE) +
  bracket(1, 3, 118, fmt_p(pval_of("Share selling wild meat", "T vs NP")), 3) +
  bracket(2, 3, 106, fmt_p(pval_of("Share selling wild meat", "T vs C")), 3) +
  scale_colour_manual(values = grp_cols) +
  scale_y_continuous(limits = c(0, 126), breaks = seq(0, 100, 25),
                     labels = function(x) paste0(x, "%")) +
  scale_x_discrete(labels = c("Non-\nparticipants", "Poster", "Poster +\ncompensation")) +
  labs(title = "a  Any wild meat sale",
       x = NULL, y = "Share of restaurants") +
  theme_maquis() +
  theme(plot.title = element_text(size = 9, face = "bold", lineheight = 1),
        panel.grid.major.x = element_blank())

## ---- Panels b/c: index distributions (half-raincloud) ----------------------
index_panel <- function(var, outc_lab, tag_title) {
  mi <- means[means$outcome == outc_lab, ]
  di <- raw[!is.na(raw[[var]]), ]

  # Build half-violins and rain dots per group
  polys <- list(); dots <- list()
  for (g in grp_levels) {
    sub <- di[di$group == g, ]
    if (nrow(sub) < 3) next
    gx <- match(g, grp_levels)
    pv <- half_violin(sub[[var]], gx, wscale = 0.35)
    if (nrow(pv) > 0) {
      pv$group <- g; pv$grp <- g
      polys[[length(polys) + 1]] <- pv
    }
    dots[[length(dots) + 1]] <- data.frame(
      x = gx - 0.15 + runif(nrow(sub), -0.05, 0.05),
      y = sub[[var]], group = g)
  }
  polys_df <- do.call(rbind, polys)
  dots_df  <- do.call(rbind, dots)

  ggplot() +
    geom_polygon(data = polys_df, aes(x = x, y = y, fill = group, group = grp),
                 alpha = 0.25, colour = NA, show.legend = FALSE) +
    geom_point(data = dots_df, aes(x = x, y = y, colour = group),
               size = 0.5, alpha = 0.45, show.legend = FALSE) +
    geom_pointrange(data = mi,
                    aes(x = as.numeric(group), y = estimate,
                        ymin = conf_low, ymax = conf_high, colour = group),
                    size = 0.45, linewidth = 0.8, show.legend = FALSE) +
    bracket(1, 3, 5.75, fmt_p(pval_of(outc_lab, "T vs NP")), 0.13) +
    bracket(2, 3, 5.25, fmt_p(pval_of(outc_lab, "T vs C")), 0.13) +
    scale_colour_manual(values = grp_cols) +
    scale_fill_manual(values = grp_cols) +
    scale_y_continuous(limits = c(0.9, 6.1), breaks = 1:5) +
    scale_x_continuous(breaks = 1:3,
                       labels = c("Non-\nparticipants", "Poster", "Poster +\ncompensation")) +
    labs(title = tag_title, x = NULL, y = "Score (1-5)") +
    theme_maquis() +
    theme(plot.title = element_text(size = 9, face = "bold", lineheight = 1),
          panel.grid.major.x = element_blank())
}

pB <- index_panel("openness_index", "Openness index",
                  "b  Openness to reducing\n    wild meat")
pC <- index_panel("intention_index", "Intention index",
                  "c  Intentions to reduce\n    wild meat")

p <- pA + pB + pC + patchwork::plot_layout(nrow = 1)

fig_dir <- file.path(maquis_analysis_root(), "results", "figures")
ggsave(file.path(fig_dir, "fig_endline_survey.png"), p,
       width = 6.5, height = 3.0, units = "in", dpi = 600, bg = "white")
message("wrote ", file.path(fig_dir, "fig_endline_survey.png"))
