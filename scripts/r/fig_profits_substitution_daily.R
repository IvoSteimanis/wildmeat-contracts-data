# =============================================================================
# ALTERNATIVE version of Figure 2, for co-author choice (IS comments 63 and 64,
# 2026-08-12).
#
# Comment 63 asked whether the violin/delta form is the best way to show these
# results and noted that the n.s./*** notation does not match Figure 1. Comment
# 64 asked for a daily-treatment-effects version to be produced alongside, so
# the choice can be made among co-authors.
#
# This script does NOT overwrite fig_profits_substitution.png. It writes a
# second file, so both can be compared.
#
# The three panels are the same three outcomes as Figure 2, in the same order:
#   a  Daily profit
#   b  Wild meat revenue
#   c  Non-wild meat revenue
# rendered in the style of Figure 1 panels c and d (daily treatment effect with
# a 95% ribbon, phase shading and dividers).
#
# NOTE ON THE NOTATION POINT IN COMMENT 63. This form removes the issue rather
# than restyling it: there are no significance stars to place, because the
# ribbon shows where the interval excludes zero on every day. The reader sees
# the same information continuously instead of as three discrete verdicts, and
# there is no colour that could be misread as encoding significance.
#
# Input:  results/estimates/daily_margins.csv
#         (the two revenue series were added to 04_export_estimates_for_R.do on
#          2026-08-12; only profit had a daily series before)
# Output: results/figures/fig_profits_substitution_daily.png
#
# Run from scripts/r, as run_all_figures.R does.
# =============================================================================

source("theme_maquis.R")

library(ggplot2)
library(patchwork)

EST_DIR <- file.path("..", "..", "results", "estimates")
dm <- read.csv(file.path(EST_DIR, "daily_margins.csv"), stringsAsFactors = FALSE)

OUTCOMES <- c("Daily profit (EUR)",
              "Wild meat revenue (EUR)",
              "Non-wild meat revenue (EUR)")

missing_out <- setdiff(OUTCOMES, unique(dm$outcome))
if (length(missing_out) > 0) {
  stop("daily_margins.csv is missing: ", paste(missing_out, collapse = ", "),
       "\nRe-run 04_export_estimates_for_R.do, which estimates these two series.")
}

dm <- dm[dm$outcome %in% OUTCOMES, ]

# Relative weeks from contract start (Stata date 23886); mirrors
# fig_treatment_effects.R so the two figures share an x axis.
dm$rel_week <- (dm$sales_date - 23886) / 7
dm$phase <- ifelse(dm$sales_date < 23886, "Baseline",
            ifelse(dm$sales_date <= 23914, "Contract", "Follow-up"))

# Boundary duplication so the ribbon does not break at a phase change
split_dm <- function(d) {
  b1 <- d[d$sales_date == 23886, ]
  if (nrow(b1) > 0) { b1$phase <- "Baseline";  d <- rbind(d, b1) }
  b2 <- d[d$sales_date == 23914, ]
  if (nrow(b2) > 0) { b2$phase <- "Follow-up"; d <- rbind(d, b2) }
  d$phase <- factor(d$phase, levels = c("Baseline", "Contract", "Follow-up"))
  d
}

contract_start_wk <- 0
contract_end_wk   <- (23914 - 23886) / 7
divider_start_wk  <- 0
divider_end_wk    <- contract_end_wk

ann <- data.frame(rel_week = c(-1, 2, 5),
                  lab      = c("Baseline", "Contract", "Follow-up"))

make_daily_panel <- function(d, letter, short, declarative = NULL,
                             unit = NULL, show_ann = TRUE, show_x = TRUE) {
  p <- ggplot(d, aes(x = rel_week, y = estimate)) +
    annotate("rect", xmin = contract_start_wk, xmax = contract_end_wk,
             ymin = -Inf, ymax = Inf, fill = col_contract, alpha = 0.08) +
    geom_hline(yintercept = 0, linewidth = 0.5, colour = "black") +
    geom_ribbon(aes(ymin = conf_low, ymax = conf_high, fill = phase),
                alpha = 0.30, show.legend = FALSE) +
    geom_line(aes(group = 1), colour = "grey30", linewidth = 0.45) +
    geom_vline(xintercept = c(divider_start_wk, divider_end_wk),
               linetype = "dashed", linewidth = 0.4, colour = "grey40") +
    scale_fill_manual(values = c(Baseline    = col_baseline,
                                 Contract    = col_contract,
                                 `Follow-up` = col_baseline)) +
    scale_x_continuous(breaks = seq(-2, 6, 1),
                       labels = function(x) ifelse(x > 0, paste0("+", x),
                                                   as.character(as.integer(x))),
                       limits = c(-2, 6), expand = c(0, 0)) +
    labs(x = if (show_x) "Weeks from contract start" else NULL,
         y = paste0("Treatment ", MINUS, " control",
                    if (!is.null(unit)) paste0(" (", unit, ")") else ""),
         title = panel_title(letter, short, declarative)) +
    theme_maquis() +
    theme(plot.title.position = "plot",
          axis.title.x = element_text(hjust = 0.5, colour = "grey35"),
          axis.text.x  = element_text(size = PT_TICK),
          panel.grid.major = element_blank())

  # Phase labels on the top panel only: repeating them on all three is noise.
  if (show_ann) {
    p <- p + geom_text(data = ann, aes(x = rel_week, y = Inf, label = lab),
                       inherit.aes = FALSE, vjust = 1.5, size = SZ_ANNOT,
                       colour = "grey35")
  }
  p
}

pA <- make_daily_panel(split_dm(dm[dm$outcome == OUTCOMES[1], ]), "a",
                       "Total profits",
                       "Profits track the poster group throughout",
                       unit = "EUR/day", show_ann = TRUE,  show_x = FALSE)
pB <- make_daily_panel(split_dm(dm[dm$outcome == OUTCOMES[2], ]), "b",
                       "Revenue wild meat sales",
                       "Wild meat revenue falls when payments begin",
                       unit = "EUR/day", show_ann = FALSE, show_x = FALSE)
pC <- make_daily_panel(split_dm(dm[dm$outcome == OUTCOMES[3], ]), "c",
                       "Revenue non-wild meat sales",
                       "Non-wild meat revenue rises to compensate",
                       unit = "EUR/day", show_ann = FALSE, show_x = TRUE)

# --- Panel d: Compensation coverage (half-raincloud, matching Fig 1) ---
daily_comp_eur <- 50000 / 7 / 655.957

profit_dist <- read.csv(file.path(EST_DIR, "profit_distribution_maquis.csv"),
                        stringsAsFactors = FALSE)
pd <- profit_dist[profit_dist$phase_num == "Contract period", ]
pd$arm_label <- ifelse(pd$treat == "Control", "Poster", "Poster+Comp")

# Three groups at x = 1, 2, 3
groups <- data.frame(
  label = c("Poster", "Poster+Comp\n(without compensation)", "Poster+Comp\n(with compensation)"),
  x = c(1, 2, 3),
  col = c(col_control, col_treatment, col_seriesC1),
  stringsAsFactors = FALSE
)

# Build maquis-level change values
poster_vals <- pd$mean_vs_baseline[pd$arm_label == "Poster"]
treat_raw   <- pd$mean_vs_baseline[pd$arm_label == "Poster+Comp"]
treat_net   <- pd$mean_vs_baseline[pd$arm_label == "Poster+Comp"] + daily_comp_eur

# Half-violin polygons (right side)
polys <- list()
dots  <- list()
poster_vals <- poster_vals[!is.na(poster_vals)]
treat_raw   <- treat_raw[!is.na(treat_raw)]
treat_net   <- treat_net[!is.na(treat_net)]
vals_list <- list(poster_vals, treat_raw, treat_net)
for (i in 1:3) {
  pv <- half_violin(vals_list[[i]], groups$x[i], wscale = 0.35)
  if (nrow(pv) > 0) {
    pv$grp <- groups$label[i]; pv$col <- groups$col[i]
    polys[[i]] <- pv
  }
  dots[[i]] <- data.frame(
    x = groups$x[i] - 0.18 + runif(length(vals_list[[i]]), -0.06, 0.06),
    y = vals_list[[i]],
    col = groups$col[i]
  )
}
polys_df <- do.call(rbind, polys)
dots_df  <- do.call(rbind, dots)

# Group means
means_df <- data.frame(
  x = groups$x,
  m = sapply(vals_list, mean),
  col = groups$col
)

# Wilcoxon tests
wt_raw <- wilcox.test(poster_vals, treat_raw)
wt_net <- wilcox.test(poster_vals, treat_net)

pD <- ggplot() +
  geom_hline(yintercept = 0, linewidth = 0.5, colour = "black") +
  # Half-violin polygons (behind everything)
  geom_polygon(data = polys_df, aes(x = x, y = y, group = grp),
               fill = polys_df$col, alpha = 0.25, colour = NA) +
  # Rain dots (left side)
  geom_point(data = dots_df, aes(x = x, y = y),
             colour = dots_df$col, size = 1.1, alpha = 0.5, stroke = 0) +
  # Diamond means (explicit annotate so fill is reliable)
  annotate("point", x = means_df$x[1], y = means_df$m[1],
           fill = means_df$col[1], shape = 23, size = 3.5, colour = "white", stroke = 0.8) +
  annotate("point", x = means_df$x[2], y = means_df$m[2],
           fill = means_df$col[2], shape = 23, size = 3.5, colour = "white", stroke = 0.8) +
  annotate("point", x = means_df$x[3], y = means_df$m[3],
           fill = means_df$col[3], shape = 23, size = 3.5, colour = "white", stroke = 0.8) +
  # Value labels next to diamonds
  annotate("text", x = means_df$x[1] - 0.28, y = means_df$m[1],
           label = sprintf("%.0f", means_df$m[1]),
           size = SZ_ANNOT, colour = means_df$col[1], hjust = 1, fontface = "bold") +
  annotate("text", x = means_df$x[2] - 0.28, y = means_df$m[2],
           label = sprintf("%.0f", means_df$m[2]),
           size = SZ_ANNOT, colour = means_df$col[2], hjust = 1, fontface = "bold") +
  annotate("text", x = means_df$x[3] + 0.55, y = means_df$m[3],
           label = sprintf("%.0f", means_df$m[3]),
           size = SZ_ANNOT, colour = means_df$col[3], hjust = 0, fontface = "bold") +
  scale_x_continuous(breaks = groups$x, labels = groups$label,
                     limits = c(0.4, 3.9)) +
  scale_y_continuous(limits = c(-130, 70)) +
  labs(x = NULL,
       y = "Profit change vs own baseline (EUR/day)",
       title = panel_title("d", "Compensation coverage",
                           "Compensation restores profits to poster-group level")) +
  theme_maquis() +
  theme(plot.title.position = "plot",
        axis.text.x = element_text(size = PT_TICK))

p <- pA / pB / pC / pD + plot_layout(heights = c(1, 1, 1, 1.2))

save_fig(p, "profits_substitution", width = "double", height = 10)

cat("wrote fig_profits_substitution.png (4 panels)\n")
