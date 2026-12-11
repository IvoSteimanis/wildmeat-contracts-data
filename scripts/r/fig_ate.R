# fig_ate.R -- #fig-ate  Treatment effects on daily profits.
# Same visual language as fig_treatment_effects.R panel a: half-violin over
# PER-MAQUIS phase means + rain dots + diamond mean + 95% CI + Δ bracket.
# Single outcome (daily profit, EUR), three phases.
# Reads processed/phase_collapsed.dta (already collapsed to maquis × phase).

if (!exists("theme_maquis")) source("theme_maquis.R")
suppressPackageStartupMessages(library(haven))

pc <- as.data.frame(read_dta(file.path(maquis_analysis_root(),
                                       "processed", "phase_collapsed.dta")))
pc$phase <- factor(c(`1` = "Baseline", `2` = "Contract", `3` = "Follow-up")[as.character(pc$phase_num)],
                   levels = c("Baseline", "Contract", "Follow-up"))
pc$arm <- factor(ifelse(pc$treat == 1, "Treatment", "Control"),
                 levels = c("Control", "Treatment"))
pc$val <- pc$daily_profit_eur
pc <- pc[is.finite(pc$val), ]

phase_x  <- c(Baseline = 1, Contract = 2.2, `Follow-up` = 3.4)
arm_off  <- c(Control = -0.25, Treatment = 0.25)
arm_cols <- c(Control = col_control, Treatment = col_treatment)
phase_col <- c(Baseline = col_baseline, Contract = col_contract, `Follow-up` = col_followup)
pc$xc <- phase_x[as.character(pc$phase)] + arm_off[as.character(pc$arm)]

# Group means (of the per-maquis values) + 95% CI
summ <- do.call(rbind, lapply(split(pc, list(pc$phase, pc$arm), drop = TRUE), function(s) {
  n <- nrow(s); m <- mean(s$val); ci <- if (n > 1) qt(0.975, n - 1) * sd(s$val) / sqrt(n) else NA
  data.frame(phase = s$phase[1], arm = s$arm[1], x = s$xc[1], m = m, lo = m - ci, hi = m + ci)
}))

# DiD Δ (Interaction term) for Contract and Follow-up
ct <- read_estimates("coef_terms.csv")
ct <- ct[ct$outcome == "Daily profit (EUR)" & ct$term == "Interaction", ]
delta_lab <- function(ph) {
  r <- ct[ct$phase == ph, ]
  if (nrow(r) == 0) return(NA_character_)
  sprintf("Δ=%.1f [%.0f, %.0f]", r$estimate, r$conf_low, r$conf_high)
}

# half-violin polygons + rain dots
polys <- list(); dots <- list()
for (i in seq_len(nrow(summ))) {
  s   <- summ[i, ]
  sub <- pc[pc$phase == s$phase & pc$arm == s$arm, ]
  pv  <- half_violin(sub$val, s$x)
  if (nrow(pv) > 0) { pv$arm <- s$arm; pv$grp <- paste(s$phase, s$arm)
                      polys[[length(polys) + 1]] <- pv }
  dots[[length(dots) + 1]] <- data.frame(
    x = s$x - 0.16 + runif(nrow(sub), -0.05, 0.05), y = sub$val, arm = s$arm)
}
polys_df <- do.call(rbind, polys); dots_df <- do.call(rbind, dots)

# Δ brackets anchored to each phase's OWN cluster max (a single baseline outlier
# otherwise pushes the Contract/Follow-up brackets far above their data).
yr <- diff(range(pc$val, na.rm = TRUE))
brk <- list()
for (ph in c("Baseline", "Contract", "Follow-up")) {
  sc <- summ[summ$phase == ph & summ$arm == "Control", ]
  st <- summ[summ$phase == ph & summ$arm == "Treatment", ]
  if (ph == "Baseline") {
    # raw treatment-control difference at baseline (balance check, not DiD)
    dff <- st$m - sc$m
    se0 <- sqrt(((st$hi - st$m) / 1.96)^2 + ((sc$hi - sc$m) / 1.96)^2)
    lab <- sprintf("Δ=%.1f [%.1f, %.1f]", dff, dff - 1.96 * se0, dff + 1.96 * se0)
  } else {
    lab <- delta_lab(ph); if (is.na(lab)) next
  }
  ph_max <- max(pc$val[pc$phase == ph], na.rm = TRUE)
  brk[[length(brk) + 1]] <- data.frame(
    x1 = sc$x, x2 = st$x, y = ph_max + 0.06 * yr, tick = 0.02 * yr,
    lab_x = (sc$x + st$x) / 2, lab = lab, col = phase_col[ph])
}
brk_df <- do.call(rbind, brk)

p <- ggplot() +
  geom_hline(yintercept = 0, linewidth = 0.4, colour = "grey70", linetype = "dashed") +
  geom_polygon(data = polys_df, aes(x = x, y = y, fill = arm, group = grp),
               alpha = 0.30, colour = NA, show.legend = FALSE) +
  geom_point(data = dots_df, aes(x = x, y = y, colour = arm),
             size = 1.1, alpha = 0.5, stroke = 0) +
  geom_linerange(data = summ, aes(x = x, ymin = lo, ymax = hi, colour = arm),
                 linewidth = 0.8, show.legend = FALSE) +
  geom_point(data = summ, aes(x = x, y = m), shape = 23, size = 2.4,
             fill = "white", colour = "grey10", stroke = 0.55) +
  geom_segment(data = brk_df, aes(x = x1, xend = x2, y = y, yend = y),
               linewidth = 0.35, colour = brk_df$col) +
  geom_segment(data = brk_df, aes(x = x1, xend = x1, y = y, yend = y - tick),
               linewidth = 0.35, colour = brk_df$col) +
  geom_segment(data = brk_df, aes(x = x2, xend = x2, y = y, yend = y - tick),
               linewidth = 0.35, colour = brk_df$col) +
  geom_text(data = brk_df, aes(x = lab_x, y = y, label = lab),
            vjust = -0.4, size = 1.9, colour = brk_df$col, fontface = "bold") +
  scale_colour_manual(values = arm_cols, name = NULL) +
  scale_fill_manual(values = arm_cols, name = NULL, guide = "none") +
  scale_x_continuous(breaks = phase_x, labels = names(phase_x), limits = c(0.35, 4.1)) +
  scale_y_continuous(expand = expansion(mult = c(0.03, 0.12))) +
  labs(x = NULL, y = "Daily profit (EUR), maquis mean") +
  theme_maquis() +
  theme(legend.position = "bottom",
        panel.grid.major.x = element_blank())

save_fig(p, "ate", width = "single", height = 3.8)
