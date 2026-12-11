# fig_selection.R -- #fig-selection (two panels, Nature-style tags).
# Panel a: recruitment funnel and contract take-up by arm.
# Panel b: selection into the workshop — standardized mean differences
#   (workshop attendees minus other wild meat vendors) for baseline
#   characteristics.
#
# Computes contrasts directly from 2025_baseline_rdy.dta to ensure
# consistent N across variables (fixes the N=119 pipeline artifact for
# avg_daily_busmeat_sales by recomputing from raw inputs).

if (!exists("theme_maquis")) source("theme_maquis.R")
suppressPackageStartupMessages(library(haven))

wf  <- read_estimates("sample_waterfall_counts.csv")

# --- Load baseline and compute selection variables ---------------------------
root <- maquis_analysis_root()
b <- as.data.frame(read_dta(file.path(root, "processed", "2025_baseline_rdy.dta")))
wm <- b[b$bushmeat_maquis == 1 & !is.na(b$bushmeat_maquis), ]

# Participation indicator: attended the accounting workshop.
#
# Uses `participation > 0` (0 = non-participant, 1 = control, 2 = treatment), the
# same definition as 02_robustness_selection.do, so this figure and SI Table S11
# cannot drift apart. Aligned 2026-08-03; the two were verified equivalent first,
# so no estimate in this figure changed. Among the 172 wild meat sellers,
# `participate_ft == 1` and `participation > 0` both select the same 68 maquis
# with zero disagreements. `participation` is preferred because it is never
# missing, whereas `participate_ft` is missing for the 104 non-attendees and so
# relies on treating missing as non-attendance.
wm$participants <- ifelse(!is.na(wm$participation) & wm$participation > 0, 1L, 0L)

# Recompute derived variables from raw inputs (fixes N=119 artifact)
wm$avg_daily_customers <- rowMeans(wm[, c("customers_weekday", "customers_weekend")], na.rm = TRUE)
wm$avg_daily_busmeat_sales <- wm$avg_daily_customers * (wm$share_bushmeat1 / 10)
wm$workers <- wm$workers_paid + wm$workers_unpaid

cat("Participants:", sum(wm$participants == 1), "  Non-participants:", sum(wm$participants == 0), "\n")

# --- Define selection variables -----------------------------------------------
# Updated set: all N >= 143, covers business scale, dependence, risk perception
sel_specs <- list(
  list(var = "avg_daily_busmeat_sales", lab = "Wild meat dishes per day"),
  list(var = "avg_daily_customers",      lab = "Daily customers"),
  list(var = "importance_bushmeat",     lab = "Importance of wild meat (0-10)"),
  list(var = "opening_days",            lab = "Days open per week"),
  list(var = "opinion_zoonoses",        lab = "Perceived zoonotic risk (1-5)"),
  list(var = "workers",                 lab = "Number of workers")
)

# --- Compute group means, SMD, and CIs for each variable ---------------------
compute_contrast <- function(df, varname, label) {
  att <- df[[varname]][df$participants == 1]
  non <- df[[varname]][df$participants == 0]
  att <- att[!is.na(att)]; non <- non[!is.na(non)]
  n_att <- length(att); n_non <- length(non)
  n <- n_att + n_non
  m_att <- mean(att); m_non <- mean(non)
  se_att <- sd(att) / sqrt(n_att); se_non <- sd(non) / sqrt(n_non)

  # Standardized mean difference (Hedges' g)
  s_pooled <- sqrt(((n_att - 1) * var(att) + (n_non - 1) * var(non)) / (n - 2))
  smd <- (m_att - m_non) / s_pooled

  # CI from a bivariate OLS on the participation dummy alone, with the classical
  # (homoskedastic) variance, which is algebraically the two-sample t-test. This
  # comment previously read "HC3 regression for CI", which the code has never
  # done; corrected 2026-08-03. The panel is labelled and described in the
  # manuscript as an unadjusted pairwise comparison, so the classical variance is
  # what belongs here. Table S11 is the multivariate, robust-SE complement.
  fit <- lm(reformulate("participants", response = varname), data = df)
  vc <- vcov(fit)
  b <- coef(fit)["participants"]
  se_b <- sqrt(vc["participants", "participants"])
  ci <- b + c(-1, 1) * 1.96 * se_b
  smd_se <- se_b / s_pooled
  smd_ci <- smd + c(-1, 1) * 1.96 * smd_se
  pval <- 2 * pt(abs(b / se_b), df = n - 2, lower.tail = FALSE)

  # n_att and n_non are carried through separately. Reporting only the pooled n
  # is what put "(N = 161)" on the panel rows against the caption's "n = 68" and
  # "n = 93-104", which read as a contradiction. Coverage differs per variable,
  # so the per-group counts are the honest quantity.
  rbind(
    data.frame(outcome = label, group = "Non-participants",
               estimate = m_non, conf_low = m_non - 1.96 * se_non,
               conf_high = m_non + 1.96 * se_non, n = n,
               n_att = n_att, n_non = n_non, pvalue = NA),
    data.frame(outcome = label, group = "Participants",
               estimate = m_att, conf_low = m_att - 1.96 * se_att,
               conf_high = m_att + 1.96 * se_att, n = n,
               n_att = n_att, n_non = n_non, pvalue = NA),
    data.frame(outcome = label, group = "SMD",
               estimate = smd, conf_low = smd_ci[1],
               conf_high = smd_ci[2], n = n,
               n_att = n_att, n_non = n_non, pvalue = pval)
  )
}

sel <- do.call(rbind, lapply(sel_specs, function(s) compute_contrast(wm, s$var, s$lab)))

cat("\n--- Selection contrasts ---\n")
print(sel[sel$group == "SMD", c("outcome", "n", "estimate", "pvalue")])

# --- Panel a: funnel ---------------------------------------------------------
wf_get <- function(metric, group = "all") {
  v <- wf$value[wf$metric == metric & wf$group == group]
  stopifnot(length(v) == 1); v
}

# 2026-11-25: interviewed owners only (416 / 161). The 11 sellers recruited through other
# owners and outreach focus groups who withdrew before their interview enter at the workshop.
n_surveyed <- wf_get("baseline interviewed")
n_vendors  <- wf_get("baseline interviewed wild-meat vendors")
n_recruit  <- wf_get("recruited sellers never interviewed")
tp <- read_estimates("takeup_probit.csv")
p_takeup <- tp$p[1]
n_ctrl_off <- wf_get("offered contract (baseline rows)", "part=1")
n_trt_off  <- wf_get("offered contract (baseline rows)", "part=2")
n_workshop <- n_ctrl_off + n_trt_off
n_ctrl_sig <- wf_get("accepted+started contract", "part=1")
n_trt_sig  <- wf_get("accepted+started contract", "part=2")

# Main funnel column (left), exclusion boxes (far right, no overlap), arm boxes.
# Coordinates spread over the full y-range so panel a fills the same height as
# panel b; exclusion boxes pushed to x=1.02 so they clear the main column.
box_main <- data.frame(
  x = 0.32,
  y = c(4.40, 3.25, 2.10),
  lab = c(sprintf("Baseline survey\nN = %d", n_surveyed),
          sprintf("Sell wild meat\nN = %d (%.0f%%)", n_vendors, 100 * n_vendors / n_surveyed),
          sprintf("Attended workshop\nN = %d", n_workshop))
)
box_excl <- data.frame(
  x = 0.92,
  y = c(3.825, 2.675),
  lab = c(sprintf("%d do not sell\nwild meat", n_surveyed - n_vendors),
          sprintf("%d did not attend;\n+%d recruited", n_vendors + n_recruit - n_workshop, n_recruit))
)
# x separation widened 2026-07-30: at 0.08/0.66 the two offer boxes touched (IS).
# The arrow endpoints below were moved with them so the connectors still land.
box_arm <- data.frame(
  x = c(-0.10, 0.82),
  y = 0.95,
  col = c(col_control, col_treatment),
  # "Control offer" / "Treatment offer" was shortened to the arm name alone:
  # at the 8 pt floor the two boxes together were wider than the panel and the
  # left one clipped. The word "offer" is carried by the arrows above them.
  # Arm labels follow the Results convention (poster / poster+compensation), 2026-09-25;
  # "Poster+comp." keeps the right box inside the panel at the 8 pt floor.
  lab = c(sprintf("Poster\n%d/%d (%.0f%%)",
                  n_ctrl_sig, n_ctrl_off, 100 * n_ctrl_sig / n_ctrl_off),
          sprintf("Poster + comp.\n%d/%d (%.0f%%)",
                  n_trt_sig, n_trt_off, 100 * n_trt_sig / n_trt_off))
)

pA <- ggplot() +
  annotate("segment", x = 0.32, xend = 0.32, y = 4.10, yend = 3.55,
           linewidth = 0.4, colour = "grey30",
           arrow = arrow(length = unit(4, "pt"), type = "closed")) +
  annotate("segment", x = 0.32, xend = 0.32, y = 2.95, yend = 2.40,
           linewidth = 0.4, colour = "grey30",
           arrow = arrow(length = unit(4, "pt"), type = "closed")) +
  annotate("segment", x = 0.32, xend = -0.08, y = 1.82, yend = 1.28,
           linewidth = 0.4, colour = col_control,
           arrow = arrow(length = unit(4, "pt"), type = "closed")) +
  annotate("segment", x = 0.32, xend = 0.80, y = 1.82, yend = 1.28,
           linewidth = 0.4, colour = col_treatment,
           arrow = arrow(length = unit(4, "pt"), type = "closed")) +
  annotate("segment", x = 0.32, xend = 0.74, y = 3.825, yend = 3.825,
           linewidth = 0.35, colour = "grey55") +
  annotate("segment", x = 0.32, xend = 0.74, y = 2.675, yend = 2.675,
           linewidth = 0.35, colour = "grey55") +
  geom_label(data = box_main, aes(x = x, y = y, label = lab),
             size = SZ_ANNOT, lineheight = 0.95,
             label.padding = unit(0.38, "lines"),
             label.r = unit(0.15, "lines"), fill = "grey93", colour = "grey15",
             linewidth = 0.25) +
  # Exclusions are subordinate to the retention path. Rendered as borderless
  # text rather than boxed labels, so they do not compete visually with the
  # main funnel boxes. The demotion is carried by lighter text colour alone.
  geom_text(data = box_excl, aes(x = x, y = y, label = lab),
            size = SZ_MIN, lineheight = 0.95, colour = "grey55") +
  # Arm results are coloured TEXT with a rule, not boxed labels. geom_label pads
  # in absolute units that do not scale with the data range, so at the 8 pt floor
  # the two boxes stayed wider than the panel however far apart their centres
  # were moved, and the left one kept clipping. Text has no padding to fight.
  annotate("segment", x = box_arm$x - 0.30, xend = box_arm$x + 0.30,
           y = box_arm$y + 0.34, yend = box_arm$y + 0.34,
           linewidth = 1.1, colour = box_arm$col) +
  geom_text(data = box_arm, aes(x = x, y = y, label = lab),
            size = SZ_ANNOT, lineheight = 1.05,
            colour = box_arm$col, fontface = "bold") +
  # PROMOTED 2026-08-03. The differential take-up result is the finding of this
  # panel and was set as a 6.3 pt grey italic footnote under the funnel, quieter
  # than the boxes describing the sample. It now reads as a result: bold, at
  # annotation size, in the treatment colour, on its own line.
  annotate("text", x = 0.36, y = 0.30,
           label = sprintf("Take-up %s higher\nfor poster + compensation",
                           fmt_pp(100 * (n_trt_sig / n_trt_off -
                                           n_ctrl_sig / n_ctrl_off))),
           size = SZ_ANNOT, colour = col_treatment, fontface = "bold",
           lineheight = 1.05) +
  # Test name moved to the caption; only the p-value stays in-plot.
  annotate("text", x = 0.36, y = -0.08,                 # from takeup_probit.csv (was "p = 0.03")
           label = if (p_takeup < 0.001) "p < 0.001" else sprintf("p = %.2f", p_takeup),
           size = SZ_MIN, colour = "grey45") +
  # The x range trades off against box collision: geom_label text is sized in
  # points and does not scale with the data range, so a WIDER range packs the
  # boxes closer in absolute terms. Raising the box text from 6.3-6.5 pt to the
  # 7-8 pt floor grew every box, which is why this range and the panel width
  # below both had to grow with it.
  scale_x_continuous(limits = c(-0.58, 1.42)) +
  scale_y_continuous(limits = c(-0.20, 4.95)) +
  labs(title = panel_title("a", "Recruitment and take-up",
                           "Take-up was higher for the\nmore demanding contract")) +
  theme_void(base_size = 10) +
  theme(plot.title = element_text(size = header_pt(), face = "bold", hjust = 0,
                                  lineheight = 1.15, margin = margin(b = 6)))

# --- Panel b: standardized-difference forest plot ----------------------------
# REBUILT 2026-08-03. This was a dumbbell of raw group means on ONE shared
# numeric axis running 0-90, carrying six variables in incompatible units:
# dishes/day, daily customer counts, a 0-10 scale and a 1-5 Likert item, days open per week,
# and worker counts. The shared axis made the ~10-customer difference look
# enormous and the Likert differences look like nothing, when their standardized
# differences (0.46 and 0.30) are in fact comparable. That is a correctness
# problem, not a style one, and a referee would have flagged it.
#
# The forest plot puts the only quantity that IS comparable across rows on the
# axis, and demotes the raw means to text columns where they inform without
# inviting a false visual comparison.
#
# Significance stars dropped per the design system: the interval is shown, and
# it carries strictly more information than a threshold marker.
smd <- sel[sel$group == "SMD", ]
gm  <- sel[sel$group %in% c("Non-participants", "Participants"), ]

ord  <- smd$outcome[order(smd$estimate, decreasing = TRUE)]
npos <- length(ord)
smd$ypos <- npos + 1 - match(smd$outcome, ord)

mean_of <- function(lab, grp) gm$estimate[gm$outcome == lab & gm$group == grp]
smd$m_att <- vapply(smd$outcome, mean_of, numeric(1), grp = "Participants")
smd$m_non <- vapply(smd$outcome, mean_of, numeric(1), grp = "Non-participants")

# The forest and its table are TWO plots, not one. Placing text columns inside
# the forest's coordinate space means their positions are in standardized-
# difference units while their widths are in points, so they collide as soon as
# the type size or the panel width changes. A first attempt did exactly that and
# overlapped all three columns. patchwork aligns the panels, so identical y
# scales keep the rows registered.
smd$att_txt <- sprintf("%.1f", smd$m_att)
smd$non_txt <- sprintf("%.1f", smd$m_non)
smd$n_txt   <- sprintf("%d / %d", smd$n_att, smd$n_non)
smd$smd_txt <- fmt_ci(smd$estimate, smd$conf_low, smd$conf_high, digits = 2)

hdr_y <- npos + 0.75
Y_LIM <- c(0.02, hdr_y + 0.60)

# Coverage varies by only one or two observations across rows (attendees 56-57,
# other sellers 101-104), so a per-row n column repeated the same pair six times
# and crowded out the interval. The range goes in a footnote instead.
n_note <- sprintf("n = %d–%d vs %d–%d",
                  min(smd$n_att), max(smd$n_att),
                  min(smd$n_non), max(smd$n_non))

band <- data.frame(ymin = seq(1, npos, by = 2) - 0.5,
                   ymax = seq(1, npos, by = 2) + 0.5)

pB1 <- ggplot(smd, aes(y = ypos)) +
  geom_rect(data = band, inherit.aes = FALSE,
            aes(xmin = -Inf, xmax = Inf, ymin = ymin, ymax = ymax),
            fill = "grey96", colour = NA) +
  geom_vline(xintercept = c(-0.5, 0.5), linewidth = 0.25,
             colour = "grey85", linetype = "22") +
  geom_vline(xintercept = 0, linewidth = 0.5, colour = "grey35") +
  geom_pointrange(aes(x = estimate, xmin = conf_low, xmax = conf_high),
                  size = 0.42, linewidth = 0.8, colour = col_donor_accent,
                  shape = 16) +
  scale_y_continuous(breaks = seq_len(npos), labels = rev(ord),
                     limits = Y_LIM, expand = c(0, 0)) +
  scale_x_continuous(limits = c(-0.85, 0.95), breaks = c(-0.5, 0, 0.5),
                     expand = c(0, 0)) +
  labs(title = panel_title(
         "b", "Who attends the workshop?",
         "Attendees are larger, more\nwild-meat-reliant sellers"),
       x = "Standardized difference\n(attendees − other sellers)", y = NULL) +
  theme_maquis() +
  theme(panel.grid.major = element_blank(),
        axis.text.y = element_text(size = 8.5, hjust = 1),
        legend.position = "none",
        plot.margin = margin(t = 2, r = 0, b = 2, l = 2))

# Table panel. Its own 0-1 x space, so column positions are independent of the
# forest's units and of each other.
# Spacing is set by the HEADER widths, not the values: "19.8" is narrow but
# "Attendees" above it is not, and at 7 pt the first two headers ran together.
COLS <- c(att = 0.14, non = 0.40, smd = 0.73)

pB2 <- ggplot(smd, aes(y = ypos)) +
  geom_rect(data = band, inherit.aes = FALSE,
            aes(xmin = -Inf, xmax = Inf, ymin = ymin, ymax = ymax),
            fill = "grey96", colour = NA) +
  geom_text(aes(x = COLS[["att"]], label = att_txt), size = SZ_ANNOT,
            colour = "grey15", hjust = 0.5) +
  geom_text(aes(x = COLS[["non"]], label = non_txt), size = SZ_ANNOT,
            colour = "grey15", hjust = 0.5) +
  geom_text(aes(x = COLS[["smd"]], label = smd_txt), size = SZ_ANNOT,
            colour = "grey15", hjust = 0.5) +
  annotate("text", x = unname(COLS), y = hdr_y,
           label = c("Attendees\nmean", "Others\nmean",
                     "Difference in SD\n[95% CI]"),
           size = SZ_MIN, fontface = "bold", colour = "grey30",
           lineheight = 1.0, vjust = 0.5) +
  annotate("text", x = 0.0, y = 0.20, label = n_note,
           size = SZ_MIN, colour = "grey45", hjust = 0) +
  scale_y_continuous(limits = Y_LIM, expand = c(0, 0)) +
  scale_x_continuous(limits = c(0, 1), expand = c(0, 0)) +
  labs(title = " ", x = " ", y = NULL) +
  theme_maquis() +
  theme(panel.grid = element_blank(),
        axis.text = element_blank(),
        axis.ticks = element_blank(),
        legend.position = "none",
        plot.margin = margin(t = 2, r = 2, b = 2, l = 0))

p <- pA + pB1 + pB2 + patchwork::plot_layout(widths = c(1.15, 1.00, 1.25))

# Was a bare ggsave() with duplicated literals. save_fig() enforces the 6.5 in
# double-column width and 600 dpi from one place.
save_fig(p, "selection", width = "double", height = 3.9)
