# fig_treatment_effects.R -- merged treatment effects figure (#fig-treatment-effects)
# Panel a (top-left): Any wild meat sale (binary) -- diamond means + brackets
# Panel b (top-right): Wild meat dishes/day -- raincloud + brackets
# Panels c, d (bottom): Daily treatment-effect ribbons with all three phases
#   (Baseline grey, Contract purple, Follow-up grey), relative-week x-axis.
# Design follows the strategic-uncertainty paper (half_violin + diamond + bracket).

if (!exists("theme_maquis")) source("theme_maquis.R")
suppressPackageStartupMessages(library(haven))

# --- Data --------------------------------------------------------------------
fe <- as.data.frame(read_dta(file.path(maquis_analysis_root(),
                                       "processed", "fieldexperiment_daily.dta")))
# Estimation sample only (2026-10-16): drop maquis without baseline days (279)
# so raw means describe the same 53 maquis as the model estimates.
fe <- fe[fe$est_sample == 1, ]
fe$phase_lab <- factor(
  c(`1` = "Baseline", `2` = "Contract", `3` = "Follow-up")[as.character(fe$phase_num)],
  levels = c("Baseline", "Contract", "Follow-up")
)
fe$arm <- factor(ifelse(fe$treat == 1, "Treatment", "Control"),
                 levels = c("Control", "Treatment"))
fe$sold_bushmeat_today100 <- fe$sold_bushmeat_today * 100

# Phase positions chosen so the contract dividers sit at the same FRACTIONS of
# the panel width as in the bottom panels (which run week -2..+6 with dividers
# at 0 and +4, i.e. 25% and 75%). Top x-range is 0..4.8 with expand = 0, so
# dividers at 1.2 and 3.6 land at exactly 25% / 75% and patchwork stacks them
# vertically over the bottom-panel dividers.
phase_x <- c(Baseline = 0.6, Contract = 2.4, `Follow-up` = 4.2)
top_xlim  <- c(0, 4.8)
top_div   <- c(1.2, 3.6)   # contract start / end dividers (25% / 75%)
arm_off <- c(Control = -0.25, Treatment = 0.25)
arm_cols <- c(Control = col_control, Treatment = col_treatment)

# --- DiD estimates for brackets (from coef_terms.csv) -----------------------
ct_all <- read_estimates("coef_terms.csv")
ct <- ct_all[ct_all$term == "Interaction" &
               ct_all$outcome %in% c("Any wild-meat sale (pp)", "Wild-meat dishes/day",
                                     "Revenue share (pp)"), ]
# Baseline balance: Treatment main effect (same across phases in DiD)
ct_base <- ct_all[ct_all$term == "Treatment" &
                    ct_all$outcome %in% c("Any wild-meat sale (pp)", "Wild-meat dishes/day",
                                          "Revenue share (pp)"), ]
ct_base <- ct_base[!duplicated(ct_base$outcome), ]  # one row per outcome

# map coef_terms outcome label -> local panel key
ct_key <- c("Any wild-meat sale (pp)" = "bin",
            "Wild-meat dishes/day"    = "dish",
            "Revenue share (pp)"      = "rev")
ct$key      <- ct_key[ct$outcome]
ct_base$key <- ct_key[ct_base$outcome]

# Two lines, estimate over interval.
delta_2line <- function(est, lo, hi, digits = 0, unit = "") {
  sprintf("Δ = %s%s\n[%s, %s]",
          fmt_num(est, digits), if (nzchar(unit)) paste0(" ", unit) else "",
          fmt_num(lo, digits), fmt_num(hi, digits))
}

delta_lab <- function(key, ph) {
  r <- ct[ct$key == key & ct$phase == ph, ]
  if (nrow(r) == 0) return(NA_character_)
  delta_2line(r$estimate, r$conf_low, r$conf_high, digits = 0)
}
phase_col <- c(Baseline = col_baseline, Contract = col_contract, `Follow-up` = col_baseline)

# --- Per-maquis phase means (continuous outcomes) ----------------------------
maquis_means <- function(var) {
  ag <- aggregate(fe[[var]],
                  list(maquis = fe$maquis_id, phase = fe$phase_lab, arm = fe$arm),
                  mean, na.rm = TRUE)
  names(ag)[4] <- "val"
  ag <- ag[is.finite(ag$val), ]
  ag$phase <- factor(ag$phase, levels = names(phase_x))
  ag$arm   <- factor(ag$arm, levels = c("Control", "Treatment"))
  ag$xc    <- phase_x[as.character(ag$phase)] + arm_off[as.character(ag$arm)]
  ag
}

# summary (mean of the plotted unit + 95% CI) for a data frame with cols val,phase,arm,xc
summarise_arm <- function(ag) {
  do.call(rbind, lapply(split(ag, list(ag$phase, ag$arm), drop = TRUE), function(s) {
    n <- nrow(s); m <- mean(s$val)
    ci <- if (n > 1) qt(0.975, n - 1) * sd(s$val) / sqrt(n) else NA
    data.frame(phase = s$phase[1], arm = s$arm[1], x = s$xc[1],
               m = m, lo = m - ci, hi = m + ci)
  }))
}

# --- Significance helper ----------------------------------------------------
sig_stars <- function(lo, hi) if ((lo > 0) | (hi < 0)) "***" else "n.s."

# --- Baseline significance (Treatment main effect = baseline difference) -----
base_sig <- function(key) {
  r <- ct_base[ct_base$key == key, ]
  if (nrow(r) == 0) return("n.s.")
  sig_stars(r$conf_low, r$conf_high)
}

# === Panel a (top-left): Any wild meat sale (binary) ========================
summ_bin <- do.call(rbind, lapply(
  split(fe, list(fe$phase_lab, fe$arm), drop = TRUE),
  function(s) {
    v <- s$sold_bushmeat_today100; v <- v[!is.na(v)]; n <- length(v)
    m <- mean(v); ci <- if (n > 1) qt(0.975, n - 1) * sd(v) / sqrt(n) else NA
    data.frame(phase = s$phase_lab[1], arm = s$arm[1],
               x = phase_x[as.character(s$phase_lab[1])] +
                   arm_off[as.character(s$arm[1])],
               m = m, lo = max(0, m - ci), hi = min(100, m + ci))
  }))

# Vertical brackets for ALL three phases. Brackets carry ONLY the significance
# stars; the descriptive phase labels ("Contract impact", "Short-run
# persistence") sit at the top of the panel as region annotations.
# Baseline stars go BELOW the bracket (centred): the baseline bracket sits just
# left of the contract-start divider, so a side label would straddle the dashed
# line. `below_gap` is the vertical drop in y-units of the panel.
make_brackets <- function(summ, key, below_gap) {
  out <- list()
  for (ph in c("Baseline", "Contract", "Follow-up")) {
    sc <- summ[summ$phase == ph & summ$arm == "Control", ]
    st <- summ[summ$phase == ph & summ$arm == "Treatment", ]
    if (nrow(sc) == 0 || nrow(st) == 0) next

    if (ph == "Baseline") {
      stars <- base_sig(key)
      bcol  <- "grey50"
    } else {
      r <- ct[ct$key == key & ct$phase == ph, ]
      stars <- sig_stars(r$conf_low, r$conf_high)
      bcol  <- if (ph == "Contract") col_contract else "grey50"
    }

    bx   <- phase_x[ph] + 0.42
    y_lo <- min(sc$m, st$m)
    y_hi <- max(sc$m, st$m)

    if (ph == "Baseline") {
      lab_x <- bx - 0.08; lab_y <- y_lo - below_gap; hj <- 0.5; vj <- 1
    } else {
      lab_x <- bx + 0.05; lab_y <- (y_lo + y_hi) / 2; hj <- 0; vj <- 0.5
    }

    out[[length(out) + 1]] <- data.frame(
      bx = bx, y_lo = y_lo, y_hi = y_hi,
      tick_w = 0.06,
      lab_x = lab_x, lab_y = lab_y, hj = hj, vj = vj,
      lab = stars, col = bcol, stringsAsFactors = FALSE)
  }
  do.call(rbind, out)
}
brk_bin <- make_brackets(summ_bin, "bin", below_gap = 3)

# Phase-region annotations for the top of panels a and b (descriptive labels)
phase_ann <- data.frame(
  x   = c(phase_x["Contract"], phase_x["Follow-up"]),
  lab = c("Contract impact", "Short-run\npersistence"),
  col = c(col_contract, "grey50"),
  stringsAsFactors = FALSE)

p_bin_top <- ggplot() +
  # Treatment period shading (behind everything)
  annotate("rect", xmin = top_div[1], xmax = top_div[2], ymin = -Inf, ymax = Inf,
           fill = col_contract, alpha = 0.06) +
  # Dashed phase dividers (consistent: grey40, linewidth 0.4)
  geom_vline(xintercept = top_div, linetype = "dashed",
             linewidth = 0.4, colour = "grey40") +
  # Phase-region annotations at the top
  geom_text(data = phase_ann,
            aes(x = x, y = 104, label = lab),
            vjust = 1, size = SZ_ANNOT, colour = phase_ann$col,
            lineheight = 0.9, fontface = "bold") +
  # Diamond mean markers (fill = arm colour)
  geom_point(data = summ_bin, aes(x = x, y = m, fill = arm), shape = 23,
             size = 2.6, colour = "white", stroke = 0.7, show.legend = TRUE) +
  # Value labels above each diamond (kept off the brackets)
  geom_text(data = summ_bin,
            aes(x = x, y = m + 4.5, label = sprintf("%.0f", m)),
            vjust = 0, size = SZ_ANNOT, colour = "grey20") +
  # --- Vertical brackets (vertical segment + ticks + stars) ---
  geom_segment(data = brk_bin,
               aes(x = bx, xend = bx, y = y_lo, yend = y_hi),
               linewidth = 0.4, colour = brk_bin$col) +
  # top tick (extends left)
  geom_segment(data = brk_bin,
               aes(x = bx, xend = bx - tick_w, y = y_hi, yend = y_hi),
               linewidth = 0.4, colour = brk_bin$col) +
  # bottom tick (extends left)
  geom_segment(data = brk_bin,
               aes(x = bx, xend = bx - tick_w, y = y_lo, yend = y_lo),
               linewidth = 0.4, colour = brk_bin$col) +
  # significance stars (beside the bracket; below it for Baseline)
  geom_text(data = brk_bin,
            aes(x = lab_x, y = lab_y, label = lab, hjust = hj, vjust = vj),
            size = SZ_ANNOT, colour = brk_bin$col,
            lineheight = 0.9, fontface = "bold") +
  scale_fill_manual(values = arm_cols, name = NULL) +
  guides(fill = guide_legend(override.aes = list(shape = 23, size = 3))) +
  scale_x_continuous(breaks = phase_x, labels = names(phase_x),
                     limits = top_xlim, expand = c(0, 0)) +
  scale_y_continuous(breaks = seq(0, 100, 25),
                     labels = function(z) paste0(z, "%")) +
  coord_cartesian(ylim = c(0, 105), clip = "off") +
  labs(x = NULL, y = "Share of restaurant-days",
       title = panel_title("a", "Any wild meat sale",
                           "Wild meat selling collapses under the contract")) +
  theme_maquis() +
  theme(plot.title = element_text(size = header_pt(), face = "bold",
                                  margin = margin(b = 4)),
        panel.grid.major = element_blank())

# === Panel b (top-right): Wild meat dishes/day (continuous) =================
set.seed(20260729)
ag_dish   <- maquis_means("total_bushmeat_sold_w")
summ_dish <- summarise_arm(ag_dish)

# Half-violin polygons + rain dots per phase x arm
polys <- list(); dots <- list()
for (i in seq_len(nrow(summ_dish))) {
  s   <- summ_dish[i, ]
  sub <- ag_dish[ag_dish$phase == s$phase & ag_dish$arm == s$arm, ]
  pv  <- half_violin(sub$val, s$x)
  if (nrow(pv) > 0) {
    pv$arm <- s$arm; pv$grp <- paste(s$phase, s$arm)
    polys[[length(polys) + 1]] <- pv
  }
  dots[[length(dots) + 1]] <- data.frame(
    x = s$x - 0.16 + runif(nrow(sub), -0.05, 0.05),
    y = sub$val, arm = s$arm)
}
polys_df <- do.call(rbind, polys)
dots_df  <- do.call(rbind, dots)

# Vertical brackets for ALL three phases (panel b): stars only
brk_dish <- make_brackets(summ_dish, "dish", below_gap = 1.6)

# Panel b y-scaling for the top phase-region annotations
ymax_dish <- max(ag_dish$val, na.rm = TRUE)
ytop_dish <- ymax_dish * 1.20   # panel top
yann_dish <- ymax_dish * 1.18   # descriptive labels (vjust = 1)

p_dish_top <- ggplot() +
  # Treatment period shading (behind everything)
  annotate("rect", xmin = top_div[1], xmax = top_div[2], ymin = -Inf, ymax = Inf,
           fill = col_contract, alpha = 0.06) +
  # Dashed phase dividers (consistent: grey40, linewidth 0.4)
  geom_vline(xintercept = top_div, linetype = "dashed",
             linewidth = 0.4, colour = "grey40") +
  # Phase-region annotations at the top
  geom_text(data = phase_ann,
            aes(x = x, y = yann_dish, label = lab),
            vjust = 1, size = SZ_ANNOT, colour = phase_ann$col,
            lineheight = 0.9, fontface = "bold") +
  # Half-violin
  geom_polygon(data = polys_df,
               aes(x = x, y = y, fill = arm, group = grp),
               alpha = 0.30, colour = NA, show.legend = FALSE) +
  # Rain dots
  geom_point(data = dots_df, aes(x = x, y = y, colour = arm),
             size = 1.1, alpha = 0.5, stroke = 0, show.legend = FALSE) +
  # Diamond mean markers
  geom_point(data = summ_dish, aes(x = x, y = m, fill = arm), shape = 23,
             size = 2.6, colour = "white", stroke = 0.7, show.legend = FALSE) +
  # --- Vertical brackets (vertical segment + ticks + stars) ---
  geom_segment(data = brk_dish,
               aes(x = bx, xend = bx, y = y_lo, yend = y_hi),
               linewidth = 0.4, colour = brk_dish$col) +
  geom_segment(data = brk_dish,
               aes(x = bx, xend = bx - tick_w, y = y_hi, yend = y_hi),
               linewidth = 0.4, colour = brk_dish$col) +
  geom_segment(data = brk_dish,
               aes(x = bx, xend = bx - tick_w, y = y_lo, yend = y_lo),
               linewidth = 0.4, colour = brk_dish$col) +
  geom_text(data = brk_dish,
            aes(x = lab_x, y = lab_y, label = lab, hjust = hj, vjust = vj),
            size = SZ_ANNOT, colour = brk_dish$col,
            lineheight = 0.9, fontface = "bold") +
  scale_colour_manual(values = arm_cols, name = NULL) +
  scale_fill_manual(values = arm_cols, name = NULL, guide = "none") +
  scale_x_continuous(breaks = phase_x, labels = names(phase_x),
                     limits = top_xlim, expand = c(0, 0)) +
  scale_y_continuous(expand = expansion(mult = c(0.03, 0.02))) +
  coord_cartesian(ylim = c(0, ytop_dish), clip = "off") +
  labs(x = NULL, y = "Dishes/day (restaurant mean)",
       title = panel_title("b", "Wild meat dishes/day",
                           "Dish volume drops; persistence uncertain")) +
  theme_maquis() +
  theme(plot.title = element_text(size = header_pt(), face = "bold",
                                  margin = margin(b = 4)),
        panel.grid.major = element_blank())

# === Panels c + d (bottom): Daily treatment effects ========================
dm <- read_estimates("daily_margins.csv")
dm <- dm[dm$outcome %in% c("Any wild-meat sale (pp)", "Wild-meat dishes/day"), ]
dm$outcome_lab <- factor(
  c("Any wild-meat sale (pp)" = "Any wild meat sale (pp)",
    "Wild-meat dishes/day"    = "Wild meat dishes/day")[dm$outcome],
  levels = c("Any wild meat sale (pp)", "Wild meat dishes/day"))

# Relative weeks from contract start (Stata date 23886)
dm$rel_week <- (dm$sales_date - 23886) / 7

# Phase assignment: ALL three phases
dm$phase <- ifelse(dm$sales_date < 23886, "Baseline",
            ifelse(dm$sales_date <= 23914, "Contract", "Follow-up"))

# Boundary duplication for ribbon continuity:
# 1) At contract start (last baseline day -> first contract day)
bnd_start <- dm[dm$sales_date == 23886, ]
if (nrow(bnd_start) > 0) { bnd_start$phase <- "Baseline"; dm <- rbind(dm, bnd_start) }
# 2) At contract end (last contract day -> first follow-up day)
bnd_end <- dm[dm$sales_date == 23914, ]
if (nrow(bnd_end) > 0) { bnd_end$phase <- "Follow-up"; dm <- rbind(dm, bnd_end) }

dm$phase <- factor(dm$phase, levels = c("Baseline", "Contract", "Follow-up"))

# Relative week boundaries for contract period shading
contract_start_wk <- 0
contract_end_wk   <- (23914 - 23886) / 7   # = 4

# Phase label annotations (positioned in relative weeks)
ann <- data.frame(
  rel_week = c(-1, 2, 5),
  lab      = c("Baseline", "Contract", "Follow-up"))

# Dashed vertical line positions in relative weeks
divider_start_wk <- 0     # contract start
divider_end_wk   <- contract_end_wk  # contract end

# Builder for one bottom panel (binary or continuous)
make_bottom <- function(dm_sub, letter, short, declarative = NULL,
                        unit = NULL) {
  ggplot(dm_sub, aes(x = rel_week, y = estimate)) +
    # Treatment period shading (behind everything)
    annotate("rect",
             xmin = contract_start_wk, xmax = contract_end_wk,
             ymin = -Inf, ymax = Inf,
             fill = col_contract, alpha = 0.08) +
    geom_hline(yintercept = 0, linewidth = 0.5, colour = "black") +
    geom_ribbon(aes(ymin = conf_low, ymax = conf_high, fill = phase),
                alpha = 0.30, show.legend = FALSE) +
    geom_line(aes(group = 1), colour = "grey30", linewidth = 0.45) +
    # Dashed vertical lines at contract start and end (grey40, 0.4), drawn
    # above the ribbon so they render as crisply as in the top panels
    geom_vline(xintercept = c(divider_start_wk, divider_end_wk),
               linetype = "dashed", linewidth = 0.4, colour = "grey40") +
    # Phase label annotations
    geom_text(data = ann, aes(x = rel_week, y = Inf, label = lab),
              inherit.aes = FALSE, vjust = 1.5, size = SZ_ANNOT,
              colour = "grey35") +
    scale_fill_manual(values = c(Baseline    = col_baseline,
                                 Contract    = col_contract,
                                 `Follow-up` = col_baseline)) +
    # expand = 0 with limits -2..6 puts the dividers (0, +4) at exactly 25% and
    # 75% of the panel width, matching the top panels so the dashed lines stack.
    scale_x_continuous(breaks = seq(-2, 6, 1),
                       labels = function(x) ifelse(x > 0, paste0("+", x), as.character(as.integer(x))),
                       limits = c(-2, 6), expand = c(0, 0)) +
    labs(x = "Weeks from contract start",
         y = paste0("Treatment ", MINUS, " control",
                    if (!is.null(unit)) paste0(" (", unit, ")") else ""),
         title = panel_title(letter, short, declarative)) +
    theme_maquis() +
    theme(plot.title.position = "plot",
          axis.title.x = element_text(hjust = 0.5, colour = "grey35"),
          axis.text.x  = element_text(size = PT_TICK),
          panel.grid.major = element_blank())
}

dm_bin_daily  <- dm[dm$outcome_lab == "Any wild meat sale (pp)", ]
dm_dish_daily <- dm[dm$outcome_lab == "Wild meat dishes/day", ]

p_bin_bottom  <- make_bottom(dm_bin_daily,  "c", "Any wild meat sale (pp)",
                             "The effect starts the day payments begin\nand decays once they stop",
                             unit = "pp")
p_dish_bottom <- make_bottom(dm_dish_daily, "d", "Wild meat dishes/day",
                             "Daily dish reduction follows a similar pattern",
                             unit = "dishes/day")

# === Assembly: 2x2 layout ==================================================
# FLAT grid, not (a|b)/(c|d): patchwork only aligns panel areas within one
# nesting level, so the nested form left the top and bottom panels ~14 px
# different in width and the dashed dividers visibly off-column (measured on
# the 3900 px render, 2026-08-06). A flat 4-plot grid puts all four panels on
# one alignment grid, which is what makes the 25%/75% dividers stack exactly.
p <- p_bin_top + p_dish_top + p_bin_bottom + p_dish_bottom +
  patchwork::plot_layout(ncol = 2, heights = c(1.2, 1), guides = "collect") &
  theme(legend.position = "bottom")

save_fig(p, "treatment_effects", width = "double", height = 6.0)
