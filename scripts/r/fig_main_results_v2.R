# fig_main_results_v2.R  (2026-10-20)
# Revised main results figure (IS spec of 2026-10-20). fig_merged_6panel.R is kept unchanged.
#
#   a  Days with any wild meat sale  (phase-level raincloud)
#   b  Wild meat dishes per day      (phase-level raincloud; pre-registered outcome)
#   c  Weekly effect on wild meat dishes      (weekly bins, points + 95% CI)
#   d  Weekly effect on non-wild meat dishes  (same model; shared y-axis with c)
#   e  Weekly effect on daily profit          (same model; own y-axis; IS 2026-10-21: back
#      from the SI to show the first-week dip and recovery, CIs shown)
#   f  Individual profit changes, contract vs baseline
#
# Weekly effects: results/estimates/weekly_effects.csv (04b_export_weekly_effects.do; the
# main ANCOVA mixed model with week x treatment, no reference week).
# Brackets in a/b: Treatment term (baseline) and DiD interaction of the main model
# (coef_terms.csv), stars from the z-based CI. Panel e: Wilcoxon rank-sum test.
# Outputs: results/figures/fig_main_results_v2_<variant>.png (variant = winsor | broken,
# the two displays of the panel-e outliers) and results/estimates/fig1_caption_values.csv.
# Width 180 mm (7.09 in), 600 dpi.

source("theme_maquis.R")
library(ggplot2)
library(patchwork)
library(haven)

EST_DIR  <- file.path("..", "..", "results", "estimates")
PROC_DIR <- file.path("..", "..", "processed")
FIG_DIR  <- file.path("..", "..", "results", "figures")
EUR      <- 655.957
W_IN     <- 180 / 25.4
BRK_COL  <- "grey25"
set.seed(20261020)

lab_poster <- "Poster"
lab_pc     <- "Poster + Compensation"
pal2 <- setNames(c(col_control, col_treatment), c("Poster", "Poster+Compensation"))

# =====================================================================
# DATA
# =====================================================================
daily <- read_dta(file.path(PROC_DIR, "fieldexperiment_daily.dta"))
daily <- daily[daily$est_sample == 1, ]
daily$arm <- factor(ifelse(daily$treat == 1, "Poster+Compensation", "Poster"),
                    levels = c("Poster", "Poster+Compensation"))
daily$any_sale   <- as.numeric(daily$sold_bushmeat_today_w > 0)
daily$wm_dishes  <- daily$total_bushmeat_sold_w
daily$nonwm      <- daily$summed_dishes_w - daily$total_bushmeat_sold_w
daily$profit_eur <- daily$daily_profit_w / EUR

ag <- aggregate(cbind(any_sale, wm_dishes, nonwm, profit_eur) ~ maquis_id + treat + phase_num + arm,
                data = daily, FUN = mean, na.rm = TRUE)
n_arm <- tapply(ag$maquis_id[ag$phase_num == 1], ag$arm[ag$phase_num == 1], function(x) length(unique(x)))
n_arm_fu <- tapply(ag$maquis_id[ag$phase_num == 3], ag$arm[ag$phase_num == 3], function(x) length(unique(x)))
base <- aggregate(cbind(any_sale, wm_dishes, nonwm, profit_eur) ~ arm, data = ag[ag$phase_num == 1, ], FUN = mean)

ct_all <- read_estimates("coef_terms.csv")
ct_key <- c("Any wild-meat sale (pp)" = "bin", "Wild-meat dishes/day" = "dish")
ct <- ct_all[ct_all$term == "Interaction" & ct_all$outcome %in% names(ct_key), ]
ct$key <- ct_key[ct$outcome]
ct_base <- ct_all[ct_all$term == "Treatment" & ct_all$outcome %in% names(ct_key), ]
ct_base <- ct_base[!duplicated(ct_base$outcome), ]
ct_base$key <- ct_key[ct_base$outcome]

p_from_ci <- function(lo, hi) {
  est <- (lo + hi) / 2; se <- (hi - lo) / (2 * qnorm(0.975)); 2 * pnorm(-abs(est / se))
}
stars_of <- function(p) if (p < 0.001) "***" else if (p < 0.01) "**" else if (p < 0.05) "*" else "n.s."

# =====================================================================
# Panels a, b: phase-level rainclouds
# =====================================================================
phase_x <- c(`1` = -1, `2` = 2, `3` = 5)
OFF <- 0.40

rc_data <- function(col, scale = 1) {
  d <- ag[!is.na(ag[[col]]), ]
  d$val <- d[[col]] * scale
  d$x <- phase_x[as.character(d$phase_num)] + ifelse(d$arm == "Poster", -OFF, OFF)
  s <- aggregate(val ~ arm + phase_num, data = d, FUN = mean)
  s$x <- phase_x[as.character(s$phase_num)] + ifelse(s$arm == "Poster", -OFF, OFF)
  list(d = d, s = s)
}

raincloud <- function(rc, key, letter, title, ylab, gap, wscale = 0.30, dot_off = 0.14) {
  d <- rc$d; s <- rc$s
  polys <- list(); dots <- list()
  for (i in seq_len(nrow(s))) {
    sub <- d[d$phase_num == s$phase_num[i] & d$arm == s$arm[i], ]
    pv <- half_violin(sub$val, s$x[i], wscale = wscale)
    if (nrow(pv) > 0) { pv$arm <- s$arm[i]; pv$grp <- paste(s$phase_num[i], s$arm[i]); polys[[length(polys) + 1]] <- pv }
    dots[[length(dots) + 1]] <- data.frame(x = s$x[i] - dot_off + runif(nrow(sub), -0.06, 0.06),
                                           y = sub$val, arm = s$arm[i])
  }
  polys <- do.call(rbind, polys); dots <- do.call(rbind, dots)
  # brackets: contract and follow-up DiD; baseline difference as a label only
  brk <- do.call(rbind, lapply(2:3, function(ph) {
    r <- ct[ct$key == key & ct$phase == c("", "Contract", "Follow-up")[ph], ]
    v <- s$val[s$phase_num == ph]
    data.frame(bx = phase_x[as.character(ph)] + 0.78, lo = min(v), hi = max(v),
               lab = stars_of(p_from_ci(r$conf_low, r$conf_high)))
  }))
  rb <- ct_base[ct_base$key == key, ]
  base_lab <- stars_of(p_from_ci(rb$conf_low, rb$conf_high))
  ymax <- max(d$val, na.rm = TRUE)
  ggplot() +
    annotate("rect", xmin = 0, xmax = 4, ymin = -Inf, ymax = Inf, fill = col_contract, alpha = 0.06) +
    geom_vline(xintercept = c(0, 4), linetype = "dashed", linewidth = 0.35, colour = "grey45") +
    geom_polygon(data = polys, aes(x = x, y = y, fill = arm, group = grp), alpha = 0.30, colour = NA) +
    geom_point(data = dots, aes(x = x, y = y, colour = arm), size = 1.8, alpha = 0.5, stroke = 0) +
    geom_point(data = s, aes(x = x, y = val, fill = arm), shape = 23, size = 3.0, colour = "white", stroke = 0.7) +
    geom_label(data = s, aes(x = x, y = val, label = round(val)), hjust = 0.5, vjust = 0,
               nudge_y = gap * 0.7, size = SZ_ANNOT, colour = "grey15", fill = scales::alpha("white", 0.75),
               linewidth = 0, label.padding = unit(0.6, "pt")) +
    geom_segment(data = brk, aes(x = bx, xend = bx, y = lo, yend = hi), linewidth = 0.4, colour = BRK_COL) +
    geom_segment(data = brk, aes(x = bx, xend = bx - 0.08, y = hi, yend = hi), linewidth = 0.4, colour = BRK_COL) +
    geom_segment(data = brk, aes(x = bx, xend = bx - 0.08, y = lo, yend = lo), linewidth = 0.4, colour = BRK_COL) +
    geom_text(data = brk, aes(x = bx + 0.08, y = (lo + hi) / 2, label = lab), hjust = 0, vjust = 0.5,
              size = SZ_ANNOT, colour = BRK_COL, fontface = "bold") +
    annotate("text", x = phase_x["1"], y = ymax * 1.06, label = base_lab, size = SZ_ANNOT,
             colour = BRK_COL, fontface = "bold") +
    scale_fill_manual(values = pal2, guide = "none") +
    scale_colour_manual(values = pal2, guide = "none") +
    scale_x_continuous(breaks = c(-1, 2, 5), labels = c("Baseline", "Contract", "Follow-up"),
                       limits = c(-2, 6.5), expand = c(0, 0)) +
    scale_y_continuous(expand = expansion(mult = c(0.03, 0.10))) +
    labs(x = NULL, y = ylab, title = panel_title(letter, title)) +
    theme_maquis() +
    theme(plot.title.position = "plot", panel.grid.major = element_blank(),
          axis.text.x = element_text(size = PT_TICK))
}

# a = extensive margin, b = intensive margin (IS 2026-10-21: order of the text; dishes remain
# the pre-registered outcome)
pA <- raincloud(rc_data("any_sale", 100), "bin", "a", "Days with any wild meat sale",
                "Share of restaurant-days (%)", gap = 4)
pA <- suppressMessages(pA + scale_y_continuous(breaks = seq(0, 100, 25), expand = expansion(mult = c(0.03, 0.10))))
# b in the 14-09 style (co-author request 2026-10-21): wide half-violins, dots further left,
# now with the mean values printed
pB <- raincloud(rc_data("wm_dishes"), "dish", "b", "Wild meat dishes per day",
                "Dishes/day (restaurant mean)", gap = 2, wscale = 0.60, dot_off = 0.20)

# =====================================================================
# Panels c, d: weekly effects (shared y-axis)
# =====================================================================
we <- read.csv(file.path(EST_DIR, "weekly_effects.csv"), stringsAsFactors = FALSE)
bins <- read.csv(file.path(EST_DIR, "weekly_bin_counts.csv"), stringsAsFactors = FALSE)
MIN_DAYS <- 50   # bins below this would be greyed out; the smallest bin has 87 restaurant-days
we$phase <- ifelse(we$week_rel < 0, "Baseline", ifelse(we$week_rel <= 3, "Contract", "Follow-up"))
small_bins <- unique(bins$week_rel[bins$n_days < MIN_DAYS])
we$thin <- we$week_rel %in% small_bins

dish_rows <- we$outcome %in% c("Wild-meat dishes/day", "Non-wild meat dishes/day")
y_shared <- range(c(we$conf_low[dish_rows], we$conf_high[dish_rows], 0)) * c(1.05, 1.15)

anchor <- function(v_poster, v_pc, unit) {
  sprintf("Baseline: %s (poster), %s (P+C)\n%s", round(v_poster), round(v_pc), unit)
}

weekly_panel <- function(outc, letter, title, ylab, ylim, anchor_txt) {
  d <- we[we$outcome == outc, ]
  # each week drawn at its midpoint (week 0 = days 0-7 -> 0.5), so the contract runs 0-4 on the
  # same axis as panels a/b and the dividers line up across the figure
  d$xm <- d$week_rel + 0.5
  ggplot(d, aes(x = xm, y = estimate)) +
    annotate("rect", xmin = 0, xmax = 4, ymin = -Inf, ymax = Inf, fill = col_contract, alpha = 0.06) +
    geom_vline(xintercept = c(0, 4), linetype = "dashed", linewidth = 0.35, colour = "grey45") +
    geom_hline(yintercept = 0, linewidth = 0.45, colour = "black") +
    geom_errorbar(aes(ymin = conf_low, ymax = conf_high, colour = phase), width = 0.18, linewidth = 0.5) +
    geom_point(aes(colour = phase, alpha = ifelse(thin, 0.35, 1)), size = 2.1) +
    scale_colour_manual(values = c(Baseline = "grey45", Contract = col_contract, `Follow-up` = "grey20"),
                        guide = "none") +
    scale_alpha_identity() +
    scale_x_continuous(breaks = -2:6, labels = function(x) ifelse(x > 0, paste0("+", x), x),
                       limits = c(-2, 6.5), expand = c(0, 0)) +
    scale_y_continuous(limits = ylim) +
    labs(x = "Weeks from contract start", y = ylab, title = panel_title(letter, title)) +
    theme_maquis() +
    theme(plot.title.position = "plot", panel.grid.major = element_blank(),
          axis.title.x = element_text(colour = "grey30"), axis.text.x = element_text(size = PT_TICK))
}

# Daily effects (co-authors' preference, IS 2026-10-21): the daily date x treatment series of
# the main model (daily_margins.csv, 04_export_estimates_for_R.do), drawn on the same week axis
# (contract 0-4) as panels a/b. EFFECTS <- "weekly" switches back to the weekly bins.
EFFECTS <- "daily"
dm <- read.csv(file.path(EST_DIR, "daily_margins.csv"), stringsAsFactors = FALSE)
dm$xm <- (dm$sales_date - 23886) / 7          # 23886 = 26 May 2025, contract start
dm$phase <- ifelse(dm$sales_date < 23886, "Baseline", ifelse(dm$sales_date <= 23914, "Contract", "Follow-up"))
# OVERLAY (IS 2026-10-21): daily series as a light background, weekly estimates (weekly_effects.csv,
# a separate week x treatment model) drawn on top at the week midpoints
OVERLAY <- FALSE   # IS / EB / NS 2026-10-28: daily effects only; the weekly estimates are not discussed in the text
# lighter tint of a colour (mix with white), used for the follow-up line
colorspace_lighten <- function(col, amount = 0.45) {
  m <- grDevices::col2rgb(col) / 255
  grDevices::rgb(t(m + (1 - m) * amount))
}
daily_panel <- function(outc, letter, title, ylab) {
  d <- dm[dm$outcome == outc, ]
  stopifnot(nrow(d) > 0)
  # repeat the boundary days so the ribbons of adjacent phases join
  b <- d[d$sales_date %in% c(23886, 23914), ]
  b$phase <- ifelse(b$sales_date == 23886, "Baseline", "Follow-up")
  d <- rbind(d, b)
  w <- we[we$outcome == outc, ]; w$xm <- w$week_rel + 0.5
  stopifnot(!OVERLAY || nrow(w) == 8)
  # NS / IS 2026-10-28: the contract period stands out (strong purple); the follow-up keeps the same
  # hue but lighter (same group, no payment), so the lasting effect reads as a continuation; baseline grey
  ph_alpha <- c(Baseline = 0.30, Contract = 0.50, `Follow-up` = 0.22)
  ph_line  <- c(Baseline = "grey35", Contract = col_contract, `Follow-up` = colorspace_lighten(col_contract))
  ggplot(d, aes(x = xm, y = estimate)) +
    annotate("rect", xmin = 0, xmax = 4, ymin = -Inf, ymax = Inf, fill = col_contract, alpha = 0.10) +
    # phase labels (IS 2026-10-28): orange is taken by the poster + compensation arm elsewhere, so the
    # follow-up stays a lighter purple and the labels carry the distinction
    annotate("text", x = -1, y = Inf, label = PERIOD_LAB[["1"]], vjust = 1.4, size = SZ_MIN,
             colour = "grey35", fontface = "bold") +
    annotate("text", x = 2, y = Inf, label = PERIOD_LAB[["2"]], vjust = 1.4, size = SZ_MIN,
             colour = col_contract, fontface = "bold") +
    annotate("text", x = 5.25, y = Inf, label = PERIOD_LAB[["3"]], vjust = 1.4, size = SZ_MIN,
             colour = ph_line[["Follow-up"]], fontface = "bold") +
    geom_vline(xintercept = c(0, 4), linetype = "dashed", linewidth = 0.35, colour = "grey45") +
    geom_hline(yintercept = 0, linewidth = 0.45, colour = "black") +
    geom_ribbon(aes(ymin = conf_low, ymax = conf_high, fill = phase, group = phase, alpha = phase)) +
    scale_alpha_manual(values = ph_alpha, guide = "none") +
    geom_line(aes(group = phase, colour = phase), linewidth = 0.6) +
    { if (!OVERLAY) scale_colour_manual(values = ph_line, guide = "none") } +
    { if (OVERLAY) list(
        geom_errorbar(data = w, aes(x = xm, ymin = conf_low, ymax = conf_high, colour = phase),
                      inherit.aes = FALSE, width = 0.18, linewidth = 0.55),
        geom_point(data = w, aes(x = xm, y = estimate, colour = phase), inherit.aes = FALSE, size = 2.0),
        scale_colour_manual(values = c(Baseline = "grey45", Contract = col_contract, `Follow-up` = "grey20"),
                            guide = "none")) } +
    scale_fill_manual(values = c(Baseline = col_baseline, Contract = col_contract,
                                 `Follow-up` = if (OVERLAY) col_baseline else col_contract),
                      guide = "none") +
    scale_x_continuous(breaks = -2:6, labels = function(x) ifelse(x > 0, paste0("+", x), x),
                       limits = c(-2, 6.5), expand = c(0, 0)) +
    labs(x = "Weeks from contract start", y = ylab, title = panel_title(letter, title)) +
    theme_maquis() +
    theme(plot.title.position = "plot", panel.grid.major = element_blank(),
          axis.title.x = element_text(colour = "grey30"), axis.text.x = element_text(size = PT_TICK))
}

bw <- base[base$arm == "Poster", ]; bt <- base[base$arm == "Poster+Compensation", ]
yr <- function(o, hi = 1.15) range(c(we$conf_low[we$outcome == o], we$conf_high[we$outcome == o], 0)) * c(1.05, hi)
# Figure 1 (wild meat sales; IS 2026-10-21): c = weekly any sale, d = weekly dishes
pC <- weekly_panel("Any wild-meat sale (pp)", "c", "Weekly effect on any wild meat sale",
                   "Effect of compensation\n(percentage points)", yr("Any wild-meat sale (pp)"), NULL)
pD <- weekly_panel("Wild-meat dishes/day", "d", "Weekly effect on wild meat dishes",
                   "Effect of compensation\n(dishes/day)", yr("Wild-meat dishes/day"), NULL)
# Figure 2 (substitution and profits): a = weekly non-wild dishes, b = weekly profit
p2A <- weekly_panel("Non-wild meat dishes/day", "a", "Weekly effect on non-wild meat dishes",
                    "Effect of compensation\n(dishes/day)", yr("Non-wild meat dishes/day"), NULL)
p2B <- weekly_panel("Daily profit (EUR)", "b", "Weekly effect on daily profit",
                    "Effect of compensation\n(EUR/day)", yr("Daily profit (EUR)", 1.10), NULL)
if (EFFECTS == "daily") {
  pC  <- daily_panel("Any wild-meat sale (pp)", "c", "Effect on any wild meat sale",
                     "Effect of compensation\n(percentage points)")
  pD  <- daily_panel("Wild-meat dishes/day", "d", "Effect on wild meat dishes",
                     "Effect of compensation\n(dishes/day)")
  p2A <- daily_panel("Non-wild meat dishes/day", "a", "Effect on non-wild meat dishes",
                     "Effect of compensation\n(dishes/day)")
  p2B <- daily_panel("Daily profit (EUR)", "b", "Effect on daily profit",
                     "Effect of compensation\n(EUR/day)")
}

# =====================================================================
# Panel e: individual profit changes (two displays of the low outliers)
# =====================================================================
comp <- 50000 / 7 / EUR
pdm <- read.csv(file.path(EST_DIR, "profit_distribution_maquis.csv"), stringsAsFactors = FALSE)
pdm <- pdm[period_code(pdm$phase_num) == 2, ]
v_poster <- na.omit(pdm$mean_vs_baseline[pdm$treat == "Control"])
v_raw    <- na.omit(pdm$mean_vs_baseline[pdm$treat != "Control"])
v_net    <- v_raw + comp
wil     <- wilcox.test(v_poster, v_net)$p.value
wil_raw <- wilcox.test(v_poster, v_raw)$p.value
grp <- data.frame(key = c("Poster", "Poster+Compensation", "PC_incl"), x = 1:3,
                  col = c(col_control, col_treatment, col_seriesC1), stringsAsFactors = FALSE)
vals <- list(v_poster, v_raw, v_net)
means <- sapply(vals, mean)
CUT <- -60

profit_panel <- function(letter = "f") {
  polys <- list(); dots <- list()
  for (i in 1:3) {
    v <- vals[[i]]
    pv <- half_violin(v, grp$x[i], wscale = 0.35)
    pv$grp <- grp$key[i]; pv$col <- grp$col[i]; polys[[i]] <- pv
    dots[[i]] <- data.frame(x = grp$x[i] - 0.18 + runif(length(v), -0.06, 0.06), y = v, col = grp$col[i])
  }
  polys <- do.call(rbind, polys); dots <- do.call(rbind, dots)
  mdf <- data.frame(x = 1:3, m = means)
  ggplot() +
    geom_hline(yintercept = 0, linewidth = 0.45, colour = "black") +
    geom_polygon(data = polys, aes(x = x, y = y, group = grp), fill = polys$col, alpha = 0.25, colour = NA) +
    geom_point(data = dots, aes(x = x, y = y), colour = dots$col, size = 1.6, alpha = 0.55, stroke = 0) +
    geom_point(data = mdf, aes(x = x, y = m), fill = grp$col, shape = 23, size = 3.4, colour = "white", stroke = 0.8) +
    geom_label(data = mdf, aes(x = x, y = m, label = sprintf("%+.0f", m)), hjust = 0.5, vjust = 0,
               nudge_y = 9, size = SZ_ANNOT, colour = grp$col, fontface = "bold",
               fill = scales::alpha("white", 0.75), linewidth = 0, label.padding = unit(0.6, "pt")) +
    # n.s. bracket: poster vs P+C incl. payment (Wilcoxon; test and p in the caption CSV)
    annotate("segment", x = 1, xend = 3, y = 62, yend = 62, linewidth = 0.4, colour = BRK_COL) +
    annotate("segment", x = c(1, 3), xend = c(1, 3), y = 62, yend = 58, linewidth = 0.4, colour = BRK_COL) +
    annotate("text", x = 2, y = 64, label = stars_of(wil), vjust = 0, size = SZ_ANNOT,
             colour = BRK_COL, fontface = "bold") +
    # n.s. bracket: poster vs P+C excl. payment (Wilcoxon; in the caption CSV)
    annotate("segment", x = 1, xend = 2, y = 47, yend = 47, linewidth = 0.4, colour = BRK_COL) +
    annotate("segment", x = c(1, 2), xend = c(1, 2), y = 47, yend = 43, linewidth = 0.4, colour = BRK_COL) +
    annotate("text", x = 1.5, y = 49, label = stars_of(wil_raw), vjust = 0, size = SZ_ANNOT,
             colour = BRK_COL, fontface = "bold") +
    scale_x_continuous(breaks = 1:3, labels = c("Poster", "P+C\nexcl.\npayment", "P+C\nincl.\npayment"),
                       limits = c(0.4, 3.9)) +
    scale_y_continuous(limits = c(-108, 76), breaks = seq(-100, 50, 50)) +
    labs(x = NULL, y = "Profit change, contract vs\npre-contract period (EUR/day)",
         title = panel_title(letter, "Individual profit changes")) +
    theme_maquis() +
    theme(plot.title.position = "plot", panel.grid.major = element_blank(), panel.grid.minor = element_blank(),
          axis.text.x = element_text(size = PT_TICK))
}

# =====================================================================
# Legend (once, bottom) and assembly
# =====================================================================
# Two arms only: panel e names its three groups on the x-axis (IS 2026-10-20: a third key duplicated them)
leg_df <- data.frame(x = 1:2, y = 1:2, k = factor(c("a", "b")))
leg_lab <- c(sprintf("Poster (n = %d)", n_arm[["Poster"]]),
             sprintf("Poster + Compensation (n = %d)", n_arm[["Poster+Compensation"]]))
p_leg <- ggplot(leg_df, aes(x, y, fill = k)) + geom_point(shape = 23, size = 3, colour = "white") +
  scale_fill_manual(values = c(a = col_control, b = col_treatment), labels = leg_lab, name = NULL) +
  theme_void() + theme(legend.position = "bottom", legend.text = element_text(size = PT_ANNOT))
leg <- cowplot::get_legend(p_leg)

# FIGURE 1, PAP version (EB/IS 2026-10-21): only pre-registered outcomes (PAP: wild meat
# and non-wild meat dishes, the dish share "daily number of bushmeat dishes divided by total
# sales", profits), each as daily effects with the weekly effects on top. The phase-level
# rainclouds, the any-sale panels and the restaurant-level profit changes (exploratory in
# the PAP) are no longer in the main figure; their code above is kept for the SI.
f1a <- daily_panel("Wild-meat dishes/day", "a", "Wild meat dishes per day", "Effect of compensation\n(dishes/day)")
f1b <- daily_panel("Non-wild meat dishes/day", "b", "Non-wild meat dishes per day", "Effect of compensation\n(dishes/day)")
f1c <- daily_panel("Dish share (pp)", "c", "Wild meat share of dishes sold", "Effect of compensation\n(percentage points)")
f1d <- daily_panel("Daily profit (EUR)", "d", "Daily profit", "Effect of compensation\n(EUR/day)")
fig <- f1a + f1b + f1c + f1d + plot_layout(design = "AB\nCD")
out <- file.path(FIG_DIR, "fig_main_results_v2.png")
ggsave(out, fig, width = W_IN, height = 5.6, dpi = 600, bg = "white")
cat("Saved", out, "\n")

# SI, exploratory section on restaurant-level profit changes (IS 2026-10-21): the former panel f
# as a standalone figure, no title (caption in si.qmd), legend for the two arms below
p_si <- profit_panel("") + labs(title = NULL)
fig_si <- p_si + wrap_elements(leg) + plot_layout(ncol = 1, heights = c(1, 0.08))
out_si <- file.path(FIG_DIR, "fig_profit_changes_SI.png")
ggsave(out_si, fig_si, width = 6.5, height = 4.2, dpi = 600, bg = "white")
cat("Saved", out_si, "\n")

# =====================================================================
# Caption values
# =====================================================================
pe <- read_estimates("phase_effects.csv")
prof_c <- pe[pe$outcome == "Daily profit (EUR)" & pe$phase == "Contract", ]
cv <- list()
add <- function(item, group, value, note = "") cv[[length(cv) + 1]] <<- data.frame(item, group, value, note)
for (a in c("Poster", "Poster+Compensation")) {
  b <- base[base$arm == a, ]
  add("baseline_mean_wild_dishes_per_day", a, b$wm_dishes, "restaurant mean over baseline days")
  add("baseline_mean_nonwild_dishes_per_day", a, b$nonwm, "restaurant mean over baseline days")
  add("baseline_mean_profit_eur_per_day", a, b$profit_eur, "restaurant mean, winsorized CFA / 655.957")
  add("baseline_share_days_any_sale_pct", a, 100 * b$any_sale, "restaurant mean")
  add("n_restaurants_estimation_sample", a, n_arm[[a]], "")
  add("n_restaurants_followup", a, n_arm_fu[[a]], "")
}
add("n_restaurant_days", "all", sum(!is.na(daily$wm_dishes)), "estimation sample")
for (k in c("dish", "bin")) {
  rb <- ct_base[ct_base$key == k, ]
  add(paste0("test_baseline_", k), "Treatment term", p_from_ci(rb$conf_low, rb$conf_high),
      "mixed model, restaurant random intercept, baseline-mean covariate, clustered SE; p from z-based CI")
  for (ph in c("Contract", "Follow-up")) {
    r <- ct[ct$key == k & ct$phase == ph, ]
    add(paste0("test_did_", k, "_", ph), "Interaction", p_from_ci(r$conf_low, r$conf_high),
        "difference-in-differences, same model; p from z-based CI")
  }
}
add("ns_label_baseline_a_b", "a and b, baseline", NA,
    "n.s. = Treatment term of the main model (baseline difference), p from z-based CI; values in test_baseline_dish / test_baseline_bin")
add("test_panel_f", "Poster vs P+C incl. payment", wil, "Wilcoxon rank-sum, restaurant-level profit change; bracket in panel f")
add("test_panel_f_excl", "Poster vs P+C excl. payment", wil_raw, "Wilcoxon rank-sum; lower bracket in panel f")
add("panel_f_values_below_minus60", "all", sum(unlist(vals) < CUT), "shown at true values (full range, no axis break)")
for (i in 1:3) {
  bl <- if (i == 1) bw$profit_eur else bt$profit_eur
  add("profit_change_mean_eur", grp$key[i], means[i], "panel f diamond")
  add("profit_change_pct_of_baseline", grp$key[i], 100 * means[i] / bl,
      sprintf("mean change / arm baseline mean profit (EUR %.1f)", bl))
}
for (o in unique(we$outcome)) for (w in c(-2, -1)) {
  r <- we[we$outcome == o & we$week_rel == w, ]
  add(paste0("weekly_baseline_week_", w), o, r$estimate,
      sprintf("95%% CI [%.2f, %.2f]; within-baseline divergence check (baseline-mean covariate centres baseline weeks)",
              r$conf_low, r$conf_high))
}
add("profit_contract_did_ci_lower_eur", "all", prof_c$conf_low, "phase_effects.csv, Daily profit, Contract")
add("profit_contract_did_eur", "all", prof_c$estimate, "phase_effects.csv")
for (i in seq_len(nrow(bins))) add(paste0("bin_restaurant_days_week_", bins$week_rel[i]), bins$treat[i], bins$n_days[i],
                                   sprintf("%d restaurants", bins$n_maquis[i]))
add("bin_threshold_restaurant_days", "all", MIN_DAYS, "no bin falls below; none greyed out")
write.csv(do.call(rbind, cv), file.path(EST_DIR, "fig1_caption_values.csv"), row.names = FALSE)
cat("Saved fig1_caption_values.csv\n")
