# fig_persistence.R -- #fig-persistence (three trajectory panels)
#   a  Wild meat sales      baseline -> endline -> 12 months (randomized arms)
#   b  Poster displayed     endline -> 12 months (balanced panel, n = 37)
#   c  Openness to change   endline -> 12 months (balanced panel, n = 41)
#
# Ordered by directness of the outcome: behaviour, then implementation
# fidelity, then attitudes. Every panel is a within-restaurant trajectory, so
# movement cannot be sample composition.
#
# Restructured 2026-07-29. The former endline cross-section panel duplicated
# the endline point of the trajectory panel exactly (control 86%, treatment
# 56% appeared in both) and moved to the SI as fig-endline-survey, which also
# carries the non-participant comparison, the response distributions, and the
# intentions index.
#
# Redesigned 2026-08-03 (IS). Four changes, in order of how much space they buy:
#
#   1. DIRECT LABELLING replaces all three legends. The legends occupied roughly
#      a fifth of the canvas and the Control/Treatment one was drawn twice. This
#      also retires the failure documented in the old layout comment: patchwork's
#      `guides = "collect"` laid the three legends out left-to-right and parked
#      the POSTER legend under the openness panel, so a reader saw panel c's line
#      as "Any poster present". With no legends there is nothing to collect and
#      the bug cannot recur.
#   2. UNEQUAL PANEL WIDTHS (2.05 : 1.15 : 1.15). Panel a carries three
#      timepoints and was previously squeezed into the same width as the
#      two-timepoint panels.
#   3. REDUNDANT ENCODING. Control is dashed, treatment solid, on top of the
#      colour and shape difference, so the arms separate in greyscale too.
#   4. CONSISTENT WAVE LABELS across panels (see the note below).
#
# WAVE NAMING. The old panel a read "Follow-up (~1 yr)" while panels b and c read
# "12 months" for the same wave. Worse, "Follow-up" already means the ~2 weeks
# after payments stopped in Figures 2 and 3, so the word carried two different
# periods across the paper. Figure 4 therefore avoids it entirely and uses
# Baseline / Endline (~2 weeks) / 12 months everywhere, matching the Methods
# phrasing "baseline, endline (about two weeks post-contract) and the
# twelve-month follow-up".
#
# Inputs:
#   results/estimates/endline_survey_tests.csv
#   results/estimates/followup_persistence.csv
#   results/estimates/poster_decay.csv
#   results/estimates/openness_trajectory.csv
#
# Every plotted value is read from those CSVs. Nothing here is typed in by hand.

if (!exists("theme_maquis")) source("theme_maquis.R")

tst  <- read_estimates("endline_survey_tests.csv")
pers <- read_estimates("followup_persistence.csv")

grp_levels <- c("Non-participants", "Control", "Treatment")
means <- tst[tst$group %in% grp_levels, ]

# Wave labels, defined once so the three panels cannot drift apart again.
W_BASE <- "Baseline"
# Plain "Endline" in every panel. Panel a carried "Endline\n(~2 weeks)" while b
# and c said "Endline", so the same wave was labelled two ways inside one figure
# and panel a's axis sat a line lower than the others. The "about two weeks after
# the contract ended" gloss belongs in the caption, which now carries it.
W_END  <- "Endline"
W_12   <- "12 months"

# --- shared helpers ----------------------------------------------------------

# Direct labels sit to the right of the final point. Where two series end close
# together the labels would overlap, so push them apart symmetrically about
# their midpoint. Returns y positions in the same order as the input.
separate <- function(v, min_gap) {
  o <- order(v)
  s <- v[o]
  if (diff(s) < min_gap) {
    mid <- mean(s)
    s <- c(mid - min_gap / 2, mid + min_gap / 2)
  }
  out <- numeric(2)
  out[o] <- s
  out
}

# One theme for all three panels. Titles are three lines everywhere so the plot
# areas align; a two-line title on one panel would sit its axis lower than the
# others. Keep that invariant when editing the titles below.
theme_panel <- function() {
  theme_maquis() +
    theme(plot.title = element_text(size = 8.5, face = "bold", lineheight = 1.15,
                                    hjust = 0, margin = margin(b = 6)),
          legend.position = "none",
          panel.grid.major.x = element_blank(),
          axis.title.y = element_text(size = 8.5),
          plot.margin = margin(t = 2, r = 2, b = 2, l = 2))
}

LAB_SIZE <- 2.5   # direct series labels (~7.1 pt)
ANN_SIZE <- 2.5   # grey annotations (n, tests, deltas), at the 7 pt floor

# Typographic minus (U+2212), not a hyphen. Applied to every negative number
# printed on the figure. `plus = TRUE` also shows an explicit + on positives,
# which is what a signed gap wants and a bare magnitude does not.
fmt_signed <- function(x, digits = 0, plus = FALSE) {
  s <- formatC(abs(x), format = "f", digits = digits)
  ifelse(x < 0, paste0("−", s), if (plus) paste0("+", s) else s)
}

## ---- Panel a: 12-month persistence trajectory -------------------------------
# Treatment vs control only (the two randomized arms). Non-participants are
# deliberately excluded: they are non-randomized and, being re-surveyed only
# among those who stayed in the panel, their 12-month rate is subject to
# selection into follow-up. That number is reported in the text, not plotted.
sel <- function(g, col) means[[col]][means$outcome == "Share selling wild meat" &
                                       means$group == g]
end_t <- sel("Treatment", "estimate"); end_c <- sel("Control", "estimate")
end_t_lo <- sel("Treatment", "conf_low"); end_t_hi <- sel("Treatment", "conf_high")
end_c_lo <- sel("Control", "conf_low");   end_c_hi <- sel("Control", "conf_high")

fu <- pers[pers$outcome == "still_selling", ]
fu_t <- fu$mean_treat; fu_c <- fu$mean_control
fu_t_se <- sqrt(fu_t * (1 - fu_t) / fu$n_treat)
fu_c_se <- sqrt(fu_c * (1 - fu_c) / fu$n_control)

# Both arms anchor at 100% at baseline BY CONSTRUCTION: only current sellers
# were enrolled. The annotation on the panel says so, because a reader who
# misses it reads the baseline point as an estimate.
traj <- data.frame(
  timepoint = rep(c(W_BASE, W_END, W_12), each = 2),
  group = rep(c("Control", "Treatment"), 3),
  share = c(1.0, 1.0, end_c, end_t, fu_c, fu_t) * 100,
  lo = c(NA, NA, end_c_lo, end_t_lo,
         fu_c - 1.96 * fu_c_se, fu_t - 1.96 * fu_t_se) * 100,
  hi = c(NA, NA, end_c_hi, end_t_hi,
         fu_c + 1.96 * fu_c_se, fu_t + 1.96 * fu_t_se) * 100
)
traj$timepoint <- factor(traj$timepoint, levels = c(W_BASE, W_END, W_12))
traj$group <- factor(traj$group, levels = c("Control", "Treatment"))

# 12-month T vs C CI from the persistence regression (diff +/- 1.96 se).
delta_fu_lab <- sprintf("12-month gap\n%s pp [%s, %s]",
                        fmt_signed(fu$diff * 100),
                        fmt_signed((fu$diff - 1.96 * fu$se_diff) * 100),
                        fmt_signed((fu$diff + 1.96 * fu$se_diff) * 100))

a_end <- c(Control = fu_c * 100, Treatment = fu_t * 100)
a_lab_y <- separate(a_end, min_gap = 13)

pA <- ggplot(traj, aes(x = timepoint, y = share, colour = group,
                       group = group, shape = group, linetype = group)) +
  geom_line(linewidth = 0.7) +
  geom_pointrange(aes(ymin = lo, ymax = hi), size = 0.45, linewidth = 0.7) +
  annotate("text", x = 3.14, y = a_lab_y,
           label = names(a_end), colour = c(col_control, col_treatment),
           size = LAB_SIZE, fontface = "bold", hjust = 0) +
  # The "both arms 100% at enrollment by design" note was removed 2026-08-03
  # (IS). The point is stated in the caption, and in-plot it competed with the
  # data for the headroom above the series.
  annotate("text", x = 3.0, y = 20, label = delta_fu_lab,
           size = ANN_SIZE, colour = "grey40", hjust = 0.5, fontface = "italic",
           lineheight = 1.05) +
  scale_colour_manual(values = c(Control = col_control,
                                 Treatment = col_treatment)) +
  scale_shape_manual(values = c(Control = 15, Treatment = 16)) +
  scale_linetype_manual(values = c(Control = "22", Treatment = "solid")) +
  scale_y_continuous(limits = c(0, 108), breaks = seq(0, 100, 25),
                     labels = function(x) paste0(x, "%")) +
  scale_x_discrete(expand = expansion(add = c(0.42, 0.92))) +
  labs(title = "a  Sales fall in both arms;\nthe endline treatment gap\ncloses by 12 months",
       x = NULL, y = "Share selling wild meat") +
  theme_panel()

## ---- Panel b: poster display decay ------------------------------------------
# Enumerator-observed poster display (intervention_audit) at both waves,
# restricted to the 37 maquis observed at BOTH, so this is a balanced panel
# rather than two cross-sections. Wilson intervals: endline display sits close
# to 1, where normal-approximation intervals misbehave.
#
# Colours changed 2026-08-03. This panel previously used col_contract (purple)
# and col_followup (orange), which theme_maquis reserves for study PHASES. The
# x axis here is already time, so a reader arriving from Figures 2 and 3 could
# read the orange line as "the follow-up period". Teal and black are not
# otherwise used for a group or a phase in this paper.
col_prominent <- unname(okabe_ito["teal"])
col_anyposter <- unname(okabe_ito["black"])

dec <- read_estimates("poster_decay.csv")
dec$wave <- factor(ifelse(dec$wave == "Endline", "Endline", W_12),
                   levels = c("Endline", W_12))
dec$measure <- factor(dec$measure, levels = c("Prominent", "Any"),
                      labels = c("Prominent", "Any poster"))
mcp <- dec$mcnemar_p[1]
mc_lab <- if (mcp < 0.001) "McNemar p < 0.001" else sprintf("McNemar p = %.3f", mcp)
n_poster <- dec$n[1]

b_end <- c(Prominent  = dec$share[dec$wave == W_12 & dec$measure == "Prominent"] * 100,
           `Any poster` = dec$share[dec$wave == W_12 & dec$measure == "Any poster"] * 100)
b_lab_y <- separate(b_end, min_gap = 13)

pB <- ggplot(dec, aes(x = wave, y = share * 100, colour = measure,
                      group = measure, linetype = measure)) +
  geom_line(linewidth = 0.7) +
  geom_pointrange(aes(ymin = conf_low * 100, ymax = conf_high * 100),
                  size = 0.4, linewidth = 0.7, shape = 16) +
  # Labels moved from x = 2.14 to 2.06 so they fit within the narrow panel
  # without collapsing the tick labels (see the expansion revert above).
  annotate("text", x = 2.06, y = b_lab_y,
           label = c("Prominent", "Any\nposter"),
           colour = c(col_prominent, col_anyposter),
           size = LAB_SIZE, fontface = "bold", hjust = 0, lineheight = 0.95) +
  # Left-aligned at the panel edge, not centred on x = 1.5. Centring pushed the
  # leading "n =" outside the panel and ggplot clipped it silently.
  annotate("text", x = 0.70, y = 8, hjust = 0,
           label = sprintf("n = %d · %s", n_poster, mc_lab),
           size = ANN_SIZE, colour = "grey40") +
  scale_colour_manual(values = c(Prominent = col_prominent,
                                 `Any poster` = col_anyposter)) +
  scale_linetype_manual(values = c(Prominent = "22", `Any poster` = "solid")) +
  # Same y range and breaks as panel a, so the two percentage panels are
  # directly comparable by eye.
  scale_y_continuous(limits = c(0, 108), breaks = seq(0, 100, 25),
                     labels = function(x) paste0(x, "%")) +
  scale_x_discrete(expand = expansion(add = c(0.42, 0.92))) +
  # The title names no unit of observation on purpose. Panel a and c say
  # "maquis" on their axes, and the maquis/restaurants split is being
  # normalised across all eight figures separately; the title should not
  # pre-empt that here. It also now states the prominence caveat: "half" is
  # the ANY-poster series (49%), while prominent display falls to 30%, which
  # is the number the Results text leads with.
  # Lines shortened to prevent clipping in the narrow panel (reviewer:
  # "Prominent in b cut-off").
  labs(title = "b  Half still show the\nposter; fewer of them\nprominently",
       x = NULL, y = "Share of maquis") +
  theme_panel()

## ---- Panel c: openness trajectory (balanced panel) --------------------------
# Openness was NOT measured at baseline, so this panel has two timepoints, not
# three. Restricted to the 41 maquis scored at BOTH waves, so it is a balanced
# panel like the poster panel rather than two cross-sections; see
# 02_analysis_openness_trajectory.do.
#
# The panel carries a faint fill because its y axis is an index on 1-5 while a
# and b are both percentages. Without the cue the three panels read as one
# scale.
op <- read_estimates("openness_trajectory.csv")
op$wave <- factor(ifelse(op$wave == "Endline", "Endline", W_12),
                  levels = c("Endline", W_12))
op$arm  <- factor(op$arm,  levels = c("Control", "Treatment"))
n_open <- sum(op$n[op$wave == "Endline"])

# The interpretable quantity is the treatment-control gap at each wave, not the
# within-arm change over time (both arms may drift for unrelated reasons).
op_gap <- sapply(levels(op$wave), function(w) {
  s <- op[op$wave == w, ]
  s$mean[s$arm == "Treatment"] - s$mean[s$arm == "Control"]
})

c_end <- c(Control   = op$mean[op$wave == W_12 & op$arm == "Control"],
           Treatment = op$mean[op$wave == W_12 & op$arm == "Treatment"])
c_lab_y <- separate(c_end, min_gap = 0.52)

pC <- ggplot(op, aes(x = wave, y = mean, colour = arm, group = arm,
                     shape = arm, linetype = arm)) +
  geom_line(linewidth = 0.7) +
  geom_pointrange(aes(ymin = conf_low, ymax = conf_high),
                  size = 0.45, linewidth = 0.7) +
  # Labels moved from x = 2.14 to 2.06 to prevent clipping in the narrow
  # panel (reviewer: "title in c cut off on the right").
  annotate("text", x = 2.06, y = c_lab_y, label = names(c_end),
           colour = c(col_control, col_treatment),
           size = LAB_SIZE, fontface = "bold", hjust = 0) +
  annotate("text", x = seq_along(op_gap) - 0.28, y = 1.20, hjust = 0,
           label = sprintf("Δ = %s", fmt_signed(op_gap, 2, plus = TRUE)),
           size = ANN_SIZE, colour = "grey40", fontface = "italic") +
  annotate("text", x = 0.68, y = 4.85, label = sprintf("n = %d", n_open),
           size = ANN_SIZE, colour = "grey40", hjust = 0) +
  scale_colour_manual(values = c(Control = col_control,
                                 Treatment = col_treatment)) +
  scale_shape_manual(values = c(Control = 15, Treatment = 16)) +
  scale_linetype_manual(values = c(Control = "22", Treatment = "solid")) +
  scale_y_continuous(limits = c(1, 5), breaks = 1:5) +
  scale_x_discrete(expand = expansion(add = c(0.42, 0.92))) +
  # Title shortened (reviewer: "title in c cut off on the right") and outcome
  # named explicitly (reviewer: "unclear what outcome it shows").
  labs(title = "c  Openness to change\nholds steady; the gap\nnarrows",
       x = NULL, y = "Openness-to-change index (1-5)") +
  theme_panel() +
  theme(panel.background = element_rect(fill = "#F5F4F1", colour = NA))

## ---- Combine ----------------------------------------------------------------
# Panel a is wider because it carries three timepoints, not two. The two-point
# panels were first given 1.15 against a's 2.05; at 6.5 in that left them ~1.7 in
# each and the "Endline" and "12 months" tick labels collided into one string.
# Widening them to 1.28 and narrowing a to 1.75 separates the ticks without
# crowding a's three points.
# Panels b and c widened from 1.20 to 1.30 so the direct end-of-series
# labels ("Prominent", "Treatment") are not clipped at the panel right edge.
# Panel a narrowed from 2.10 to 1.90 to compensate.
p <- (pA | pB | pC) + patchwork::plot_layout(widths = c(1.90, 1.30, 1.30))

save_fig(p, "persistence", width = "double", height = 3.7)
