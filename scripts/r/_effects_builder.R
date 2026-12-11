# _effects_builder.R -- shared builder for the two-panel contract / follow-up
# treatment-effect figures (#fig-contract-effects, #fig-followup-effects).
# Panel A: 3-term coefficient plot (Treatment, Period, DiD interaction) per
#          outcome, from coef_terms.csv.
# Panel B: daily treatment effect (dydx treat) ribbon per outcome over calendar
#          dates, from daily_margins.csv, with contract-period dividers.
#
# The three behavioural outcomes shown (matching the Stata coefplot: bushmeat0/1/4)
# are any wild-meat sale, wild-meat dishes/day, and wild-meat revenue share.

if (!exists("theme_maquis")) source("theme_maquis.R")

.behav_outcomes <- c("Any wild-meat sale (pp)", "Wild-meat dishes/day", "Revenue share (pp)")

# display relabel: manuscript terminology is "wild meat" (no hyphen)
.outcome_display <- c(
  "Any wild-meat sale (pp)" = "Any wild meat sale (pp)",
  "Wild-meat dishes/day"    = "Wild meat dishes/day",
  "Revenue share (pp)"      = "Wild meat revenue share (pp)"
)

# phase        : "Contract" or "Follow-up"
# period_label : display label of the comparison phase in Panel A
# inter_label  : (kept for API compatibility; no longer displayed as a row)
# date_max     : last Stata date to show in Panel B
# ribbon_col   : colour for the Panel B ribbon/line
build_effects_figure <- function(phase, period_label, inter_label,
                                  date_max, ribbon_col) {

  ## ---- Panel A: raw maquis-level distributions + DiD annotation -----------
  # maquis x phase means from the accounting collapse (same input as Table S7)
  suppressPackageStartupMessages(library(haven))
  pc <- as.data.frame(read_dta(file.path(maquis_analysis_root(),
                                         "processed", "phase_collapsed.dta")))
  ph_num <- if (phase == "Contract") 2L else 3L
  pc <- pc[pc$phase_num %in% c(1L, ph_num), ]
  pc$phase_lab <- factor(ifelse(pc$phase_num == 1, "Baseline", period_label),
                         levels = c("Baseline", period_label))
  pc$arm <- factor(ifelse(pc$treat == 1, "Treatment", "Control"),
                   levels = c("Control", "Treatment"))

  vars <- c(`Any wild meat sale (pp)`      = "sold_bushmeat_today100",
            `Wild meat dishes/day`         = "total_bushmeat_sold_w",
            `Wild meat revenue share (pp)` = "bushmeat_revenue_share_w")
  long <- do.call(rbind, lapply(names(vars), function(lb) {
    data.frame(outcome = lb, phase_lab = pc$phase_lab, arm = pc$arm,
               val = pc[[vars[lb]]])
  }))
  long$outcome <- factor(long$outcome, levels = names(vars))
  long <- long[!is.na(long$val), ]

  # group mean + 95% CI (descriptive; the model estimate is the annotation)
  agg <- aggregate(val ~ outcome + phase_lab + arm, data = long,
                   function(x) c(m = mean(x), se = sd(x) / sqrt(length(x))))
  agg <- cbind(agg[1:3], as.data.frame(agg$val))
  agg$lo <- agg$m - 1.96 * agg$se
  agg$hi <- agg$m + 1.96 * agg$se

  # DiD annotation from the mixed model (coef_terms.csv, Stata)
  ct <- read_estimates("coef_terms.csv")
  ct <- ct[ct$phase == phase & ct$term == "Interaction" &
             ct$outcome %in% .behav_outcomes, ]
  ct$outcome <- factor(.outcome_display[ct$outcome], levels = names(vars))
  ct$lab <- sprintf("DiD: %.1f [%.1f, %.1f]",
                    ct$estimate, ct$conf_low, ct$conf_high)

  pos <- position_dodge(width = 0.65)
  pA <- ggplot(long, aes(x = phase_lab, y = val, colour = arm, fill = arm)) +
    geom_violin(position = pos, colour = NA, alpha = 0.22, width = 0.62,
                show.legend = FALSE) +
    geom_point(position = position_jitterdodge(jitter.width = 0.10,
                                               dodge.width = 0.65),
               size = 0.45, alpha = 0.4, show.legend = FALSE) +
    geom_pointrange(data = agg,
                    aes(x = phase_lab, y = m, ymin = lo, ymax = hi,
                        colour = arm),
                    position = pos, size = 0.35, linewidth = 0.7,
                    inherit.aes = FALSE) +
    geom_text(data = ct, aes(x = 1.5, y = Inf, label = lab),
              inherit.aes = FALSE, vjust = 1.4, size = SZ_MIN,
              colour = ribbon_col, fontface = "bold") +
    facet_wrap(~ outcome, scales = "free_y", nrow = 1) +
    scale_colour_manual(values = c(Control = col_control,
                                   Treatment = col_treatment), name = NULL) +
    scale_fill_manual(values = c(Control = col_control,
                                 Treatment = col_treatment), name = NULL) +
    scale_y_continuous(expand = expansion(mult = c(0.03, 0.14))) +
    labs(x = NULL, y = "Maquis-level phase mean",
         title = "a  Wild meat outcomes by phase and group") +
    theme_maquis() +
    theme(strip.text = element_text(size = 7.2, hjust = 0.5),
          plot.title = element_text(size = 10, face = "bold"),
          legend.position = "bottom",
          legend.margin = margin(t = -4))

  ## ---- Panel B: daily ribbon ------------------------------------------------
  dm <- read_estimates("daily_margins.csv")
  dm <- dm[dm$outcome %in% .behav_outcomes & dm$sales_date <= date_max, ]
  dm$outcome <- factor(.outcome_display[dm$outcome],
                       levels = unname(.outcome_display))
  dm$date <- stata_date(dm$sales_date)

  # phase labels at the top of each facet (follow-up only if window shows it)
  ann <- data.frame(
    date = stata_date(c(23879, 23900)),
    lab  = c("Baseline", "Contract")
  )
  if (date_max >= 23920) {
    ann <- rbind(ann, data.frame(date = stata_date(23922), lab = "Follow-up"))
  }

  pB <- ggplot(dm, aes(x = date, y = estimate)) +
    geom_hline(yintercept = 0, linewidth = 0.5, colour = "black") +
    geom_vline(xintercept = as.numeric(c(divider_contract, divider_endcont)),
               linetype = "dashed", linewidth = 0.4, colour = "black") +
    geom_text(data = ann, aes(x = date, y = Inf, label = lab),
              inherit.aes = FALSE, vjust = 1.5, size = SZ_MIN, colour = "grey35") +
    geom_ribbon(aes(ymin = conf_low, ymax = conf_high), fill = ribbon_col, alpha = 0.35) +
    geom_line(colour = ribbon_col, linewidth = 0.5) +
    facet_wrap(~ outcome, scales = "free_y", nrow = 1) +
    scale_x_date(date_labels = "%d %b") +
    labs(x = NULL, y = "Difference (treatment - control)",
         title = "b  Daily treatment effects") +
    theme_maquis() +
    theme(strip.text = element_text(size = 7.2, hjust = 0.5),
          plot.title = element_text(size = 10, face = "bold"),
          axis.text.x = element_text(size = 7))

  pA / pB + patchwork::plot_layout(heights = c(1.2, 1))
}
