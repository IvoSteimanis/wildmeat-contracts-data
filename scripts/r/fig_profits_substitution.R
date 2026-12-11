# fig_profits_substitution.R -- #fig-profits-substitution
#
# One-row, three-panel raincloud figure. The profit null on its own is the
# weakest result in the paper; the revenue decomposition is what makes it
# interpretable, so the three belong together:
#
#   a  Daily profits           (net result: unchanged)
#   b  Wild meat revenue       (collapses under the contract)
#   c  Non-wild meat revenue   (substitution margin: rises)
#
# Panels b and c report PRE-REGISTERED outcomes: the PAP's main-outcome list
# names "Daily accounting data: Bushmeat/non-bushmeat sales, revenues,
# expenses profits". They are not exploratory.
#
# Visual grammar copies the TOP panels of fig_treatment_effects.R exactly:
# phase positions 0.6/2.4/4.2 on a 0..4.8 x-range with expand = 0, shaded
# contract window between dashed dividers at 1.2/3.6 (25%/75% of panel width),
# half-violin + rain dots + arm-coloured diamond mean + 95% CI over per-maquis
# phase means, and vertical significance brackets carrying ONLY stars.
#
# Inputs:  processed/phase_collapsed.dta, processed/fieldexperiment_daily.dta,
#          results/estimates/coef_terms.csv,
#          results/estimates/revenue_decomposition.csv
# Output:  results/figures/fig_profits_substitution.png

if (!exists("theme_maquis")) source("theme_maquis.R")
suppressPackageStartupMessages({
  library(haven)
  library(ggplot2)
})

set.seed(20260729)   # rain-dot jitter must be reproducible

# --- Shared grammar (adapted from fig_treatment_effects.R top panels) --------
# Fig 2's 0-4.8 range exists only so its dividers align with the time panels
# below it; this figure has no bottom row, so the phases sit compactly and the
# clusters fill the panel instead of floating in dead space.
phase_x  <- c(Baseline = 0.95, Contract = 2.3, `Follow-up` = 3.65)
top_xlim <- c(0.3, 4.3)
top_div  <- c(1.625, 2.975)   # contract start / end dividers (midpoints)
arm_off  <- c(Control = -0.25, Treatment = 0.25)
arm_cols <- c(Control = col_control, Treatment = col_treatment)

sig_stars <- function(lo, hi) if ((lo > 0) | (hi < 0)) "***" else "n.s."

# --- Significance sources ----------------------------------------------------
# Panel a: DiD interaction terms for daily profit
ct <- read_estimates("coef_terms.csv")
ct <- ct[ct$outcome == "Daily profit (1000 CFA)" & ct$term == "Interaction", ]

# Panels b, c: revenue decomposition DiD estimates
dec <- read_estimates("revenue_decomposition.csv")

stars_profit <- function(ph) {
  r <- ct[ct$phase == ph, ]
  if (nrow(r) == 0) return("")
  sig_stars(r$conf_low, r$conf_high)
}
stars_dec <- function(outc) function(ph) {
  r <- dec[dec$outcome == outc & dec$phase == ph, ]
  if (nrow(r) == 0) return("")
  sig_stars(r$ci_low, r$ci_high)
}

# --- Per-maquis phase means from the daily accounting panel ------------------
daily <- as.data.frame(read_dta(file.path(maquis_analysis_root(),
                       "processed", "fieldexperiment_daily.dta")))
# Estimation sample only (2026-10-16): drop maquis without baseline days (279)
# so raw means describe the same 53 maquis as the model estimates.
daily <- daily[daily$est_sample == 1, ]
daily$wild_eur    <- daily$total_bushmeat_revenue_w / CFA_PER_EUR
daily$nonwild_eur <- (daily$summed_dish_revenues_w - daily$total_bushmeat_revenue_w) / CFA_PER_EUR

collapse_maquis <- function(var) {
  f  <- as.formula(paste(var, "~ maquis_id + treat + phase_num"))
  ag <- aggregate(f, data = daily, FUN = mean, na.rm = TRUE)
  names(ag)[names(ag) == var] <- "val"
  prep_phase(ag)
}

prep_phase <- function(d) {
  d$phase <- factor(c(`1` = "Baseline", `2` = "Contract", `3` = "Follow-up")[
                      as.character(d$phase_num)],
                    levels = names(phase_x))
  d$arm <- factor(ifelse(d$treat == 1, "Treatment", "Control"),
                  levels = c("Control", "Treatment"))
  d <- d[is.finite(d$val), ]
  d$xc <- phase_x[as.character(d$phase)] + arm_off[as.character(d$arm)]
  d
}

# Panel a: daily profits from the phase-collapsed file (per-maquis phase means)
pc <- as.data.frame(read_dta(file.path(maquis_analysis_root(),
                                       "processed", "phase_collapsed.dta")))
pc$val   <- pc$daily_profit_eur
ag_prof  <- prep_phase(pc)

ag_wild    <- collapse_maquis("wild_eur")
ag_nonwild <- collapse_maquis("nonwild_eur")

# --- Raincloud building blocks ----------------------------------------------
summarise_arm <- function(ag) {
  do.call(rbind, lapply(split(ag, list(ag$phase, ag$arm), drop = TRUE), function(s) {
    n <- nrow(s); m <- mean(s$val)
    ci <- if (n > 1) qt(0.975, n - 1) * sd(s$val) / sqrt(n) else NA
    data.frame(phase = s$phase[1], arm = s$arm[1], x = s$xc[1],
               m = m, lo = m - ci, hi = m + ci)
  }))
}

# Three panels share one 6.5 in row, so the half-violins are slightly narrower
# than in fig_treatment_effects.R (wscale 0.26 vs 0.30) to keep the Control
# cloud clear of the Treatment rain dots.
rain_layers <- function(ag, summ, wscale = 0.26) {
  polys <- list(); dots <- list()
  for (i in seq_len(nrow(summ))) {
    s   <- summ[i, ]
    sub <- ag[ag$phase == s$phase & ag$arm == s$arm, ]
    pv  <- half_violin(sub$val, s$x, wscale = wscale)
    if (nrow(pv) > 0) {
      pv$arm <- s$arm; pv$grp <- paste(s$phase, s$arm)
      polys[[length(polys) + 1]] <- pv
    }
    dots[[length(dots) + 1]] <- data.frame(
      x = s$x - 0.16 + runif(nrow(sub), -0.05, 0.05),
      y = sub$val, arm = s$arm)
  }
  list(polys = do.call(rbind, polys), dots = do.call(rbind, dots))
}

# Significance marks: centred stars ABOVE each phase cluster, no brackets.
# At one third of a 6.5 in row the half-violins extend to phase_x + 0.51, so a
# bracket at +0.42 lands inside the treatment violin whatever its height; the
# 2026-08-06 render showed stars colliding with dots and diamonds in every
# panel. Centred-above is collision-free because the y-expansion reserves the
# headroom, and it is the placement this figure used before the rebuild.
# Baseline significance is the raw T-C difference with a normal-approximation
# CI (balance check, not DiD).
make_sig_marks <- function(ag, summ, stars_fun) {
  out <- list()
  for (ph in names(phase_x)) {
    sc <- summ[summ$phase == ph & summ$arm == "Control", ]
    st <- summ[summ$phase == ph & summ$arm == "Treatment", ]
    if (nrow(sc) == 0 || nrow(st) == 0) next
    if (ph == "Baseline") {
      dff   <- st$m - sc$m
      se0   <- sqrt(((st$hi - st$m) / 1.96)^2 + ((sc$hi - sc$m) / 1.96)^2)
      stars <- sig_stars(dff - 1.96 * se0, dff + 1.96 * se0)
      bcol  <- "grey50"
    } else {
      stars <- stars_fun(ph)
      bcol  <- if (ph == "Contract") col_contract else "grey50"
    }
    ph_max <- max(ag$val[ag$phase == ph], na.rm = TRUE)
    out[[length(out) + 1]] <- data.frame(
      x = phase_x[ph], y = ph_max, lab = stars, col = bcol,
      stringsAsFactors = FALSE)
  }
  res <- do.call(rbind, out)
  # One shared height per panel so the three marks read as a row
  res$y <- max(res$y) * 1.08
  res
}

# --- Panel builder -----------------------------------------------------------
build_panel <- function(ag, stars_fun, letter, short, declarative,
                        ylab, breakeven = FALSE) {
  summ <- summarise_arm(ag)
  rl   <- rain_layers(ag, summ)
  sig  <- make_sig_marks(ag, summ, stars_fun)

  p <- ggplot()
  # Treatment period shading (behind everything)
  p <- p +
    annotate("rect", xmin = top_div[1], xmax = top_div[2], ymin = -Inf, ymax = Inf,
             fill = col_contract, alpha = 0.06) +
    # Dashed phase dividers (consistent: grey40, linewidth 0.4)
    geom_vline(xintercept = top_div, linetype = "dashed",
               linewidth = 0.4, colour = "grey40")
  if (breakeven) {
    # Zero line only; "break-even" is stated in the caption. At one third of a
    # 6.5 in row the label spans ~1 x-unit and collides with the baseline rain
    # dots wherever it is placed along the line.
    p <- p +
      geom_hline(yintercept = 0, linewidth = 0.4, colour = "grey70",
                 linetype = "dashed")
  }
  p +
    # Half-violin
    geom_polygon(data = rl$polys, aes(x = x, y = y, fill = arm, group = grp),
                 alpha = 0.30, colour = NA, show.legend = FALSE) +
    # Rain dots
    geom_point(data = rl$dots, aes(x = x, y = y, colour = arm),
               size = 1.1, alpha = 0.5, stroke = 0) +
    # 95% CI over per-maquis phase means
    geom_linerange(data = summ, aes(x = x, ymin = lo, ymax = hi, colour = arm),
                   linewidth = 0.8, show.legend = FALSE) +
    # Diamond mean markers
    geom_point(data = summ, aes(x = x, y = m, fill = arm), shape = 23,
               size = 2.6, colour = "white", stroke = 0.7, show.legend = FALSE) +
    # Significance marks centred above each phase cluster
    geom_text(data = sig, aes(x = x, y = y, label = lab),
              size = SZ_ANNOT, colour = sig$col, fontface = "bold") +
    scale_colour_manual(values = arm_cols, name = NULL) +
    scale_fill_manual(values = arm_cols, name = NULL, guide = "none") +
    guides(colour = guide_legend(override.aes = list(size = 2.6, alpha = 1))) +
    scale_x_continuous(breaks = phase_x, labels = names(phase_x),
                       expand = c(0, 0)) +
    scale_y_continuous(expand = expansion(mult = c(0.12, 0.15))) +
    coord_cartesian(xlim = top_xlim, clip = "off") +
    labs(x = NULL, y = ylab,
         title = panel_title(letter, short, declarative)) +
    theme_maquis() +
    theme(plot.title = element_text(size = header_pt(), face = "bold",
                                    margin = margin(b = 4)),
          plot.title.position = "plot",
          panel.grid.major   = element_blank())
}

pA <- build_panel(ag_prof, stars_profit,
                  "a", "Daily profits", "Profits unchanged",
                  ylab = "EUR",
                  breakeven = TRUE)

pB <- build_panel(ag_wild, stars_dec("rev_wild"),
                  "b", "Wild meat revenue", "Wild meat revenue collapses",
                  ylab = "EUR")

pC <- build_panel(ag_nonwild, stars_dec("rev_nonwild"),
                  "c", "Non-wild meat revenue", "Other-dish revenue rises",
                  ylab = "EUR")

# --- Assembly: vertical stack for legibility ----------------------------------
# One panel per row at double-column width gives each raincloud the full 6.5 in
# instead of 2.1 in, so dots and distributions no longer compete.
p <- pA + pB + pC +
  patchwork::plot_layout(ncol = 1, guides = "collect") &
  theme(legend.position = "bottom", legend.box.margin = margin(t = -4))

save_fig(p, "profits_substitution_raincloud", width = "double", height = 6.5)
