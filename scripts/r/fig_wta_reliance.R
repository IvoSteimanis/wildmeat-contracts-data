# fig_wta_reliance.R -----------------------------------------------------------
# EXPLORATORY (SI): is 12-month willingness-to-accept (WTA) a contract related to
# BASELINE wild-meat reliance among current sellers? Tests the adverse-selection
# concern for scaling (do cheap-to-enroll vendors deliver little avoided supply?).
# Panel A: survey reliance (baseline sales share) vs WTA, all current sellers.
# Panel B: accounting pre-intervention wild-meat share vs WTA, experimental subset.
# Spearman rho / p are read from wta_reliance_corr.csv so figure == analysis.
# Inputs : results/estimates/wta_reliance_points.csv (de-identified pairs)
#          results/estimates/wta_reliance_corr.csv   (rho/p table)
# Output : results/figures/fig_wta_reliance.png
# ------------------------------------------------------------------------------
source("theme_maquis.R")
library(ggplot2)
library(patchwork)

pts  <- read_estimates("wta_reliance_points.csv")
corr <- read_estimates("wta_reliance_corr.csv")

pts$prior_group <- factor(pts$prior_group,
                          levels = c("Treatment", "Control", "Non-participant"))
pts$censored <- as.logical(pts$censored)

# annotation helper: pull rho/p for a given arm+var+sample, format a label
rho_lab <- function(arm, var, samp) {
  r <- corr[corr$arm == arm & corr$reliance_var == var & corr$sample == samp, ]
  if (nrow(r) == 0 || is.na(r$spearman_rho[1])) return("insufficient n")
  sprintf("Spearman rho = %.2f\np = %.2f  (n = %d)",
          r$spearman_rho[1], r$spearman_p[1], r$n[1])
}

# WTA on the y-axis in EUR; censored (>65,000 CFA) plotted just above the
# top price with a marker. This is a diagnostic figure, not in the manuscript.
y_breaks <- c(10, 20, 30, 40, 50, 60, 70)
y_labs   <- c("10", "20", "30", "40", "50", "60", ">65")

base_scatter <- function(d, xvar, xlab, ann) {
  ggplot(d[!is.na(d[[xvar]]), ],
         aes(x = .data[[xvar]], y = wta_rank / CFA_PER_EUR)) +
    geom_hline(yintercept = 50, linetype = "dashed",
               colour = "grey55", linewidth = 0.3) +           # study price
    geom_smooth(method = "lm", se = FALSE, colour = col_pooled,
                linewidth = 0.4, formula = y ~ x) +
    geom_point(aes(colour = prior_group, shape = censored),
               size = 1.7, alpha = 0.85,
               position = position_jitter(width = 0, height = 1.2, seed = 1)) +
    scale_colour_manual(values = group_palette, name = NULL, drop = FALSE) +
    scale_shape_manual(values = c(`FALSE` = 16, `TRUE` = 1),
                       labels = c(`FALSE` = "WTA <= 65k",
                                  `TRUE`  = "WTA > 65k (censored)"),
                       name = NULL) +
    scale_y_continuous(breaks = y_breaks, labels = y_labs,
                       limits = c(8, 74)) +
    labs(x = xlab, y = "Willingness-to-accept (EUR/week)") +
    annotate("text", x = -Inf, y = 73, hjust = -0.08, vjust = 1,
             label = ann, size = 2.5, lineheight = 0.9, colour = "grey20") +
    theme_maquis()
}

pA <- base_scatter(pts, "bl_share_bushmeat1",
                   "Baseline wild-meat sales share (survey, 2025)",
                   rho_lab("survey", "bl_share_bushmeat1", "all_sellers")) +
  ggtitle("a  Survey reliance, all current sellers")

pB <- base_scatter(pts[!is.na(pts$bl_acct_bushmeat_share), ],
                   "bl_acct_bushmeat_share",
                   "Baseline wild-meat sales share (accounting, pre-intervention)",
                   rho_lab("accounting", "bl_acct_bushmeat_share", "experimental")) +
  ggtitle("b  Accounting reliance, experimental subset") +
  guides(colour = "none", shape = "none")   # single shared legend comes from panel a

pA <- pA + guides(colour = guide_legend(order = 1, nrow = 1),
                  shape  = guide_legend(order = 2, nrow = 1))

p <- pA + pB +
  plot_layout(guides = "collect") &
  theme(legend.position = "bottom",
        legend.box = "horizontal",
        plot.title = element_text(size = 8, face = "plain"))

save_fig(p, "wta_reliance", width = "double", height = 3.4)
