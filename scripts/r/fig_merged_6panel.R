# fig_merged_6panel.R
# Merged Figure: 6 panels (3 rows x 2 columns)
#
# Row 1:  a  Any wild meat sale (phase-level raincloud + brackets)
#         b  Wild meat dishes/day (phase-level raincloud + brackets)
# Row 2:  c  Wild meat dishes/day (daily DiD ribbon)
#         d  Non-wild meat dishes/day (daily DiD ribbon)
# Row 3:  e  Total profits (daily DiD ribbon)
#         f  Individual profit changes (half-raincloud with compensation)

source("theme_maquis.R")
library(ggplot2)
library(patchwork)
library(haven)

EST_DIR  <- file.path("..", "..", "results", "estimates")
PROC_DIR <- file.path("..", "..", "processed")

# =====================================================================
# DATA
# =====================================================================
daily_dta <- read_dta(file.path(PROC_DIR, "fieldexperiment_daily.dta"))
# Estimation sample only (2026-10-16): drop maquis without baseline days (279)
# so raw means describe the same 53 maquis as the model estimates.
daily_dta <- daily_dta[daily_dta$est_sample == 1, ]
daily_dta$any_sale <- as.numeric(daily_dta$sold_bushmeat_today_w > 0)
daily_dta$wm_dishes <- daily_dta$total_bushmeat_sold_w

# Arm labels: Poster / Poster+Compensation
daily_dta$arm <- factor(
  ifelse(daily_dta$treat == 1, "Poster+Compensation", "Poster"),
  levels = c("Poster", "Poster+Compensation")
)

# DiD estimates for brackets
ct_all <- read_estimates("coef_terms.csv")
ct <- ct_all[ct_all$term == "Interaction" &
               ct_all$outcome %in% c("Any wild-meat sale (pp)", "Wild-meat dishes/day"), ]
ct_base <- ct_all[ct_all$term == "Treatment" &
                    ct_all$outcome %in% c("Any wild-meat sale (pp)", "Wild-meat dishes/day"), ]
ct_base <- ct_base[!duplicated(ct_base$outcome), ]

ct_key <- c("Any wild-meat sale (pp)" = "bin", "Wild-meat dishes/day" = "dish")
ct$key      <- ct_key[ct$outcome]
ct_base$key <- ct_key[ct_base$outcome]

# Stars from the two-sided p implied by the z-based 95% CI (2026-10-20: the old rule gave
# "***" to any CI excluding zero, so a p = 0.03 contrast was labelled p < 0.001).
sig_stars <- function(lo, hi) {
  est <- (lo + hi) / 2
  se  <- (hi - lo) / (2 * qnorm(0.975))
  p   <- 2 * pnorm(-abs(est / se))
  if (p < 0.001) "***" else if (p < 0.01) "**" else if (p < 0.05) "*" else "n.s."
}

base_sig <- function(key) {
  r <- ct_base[ct_base$key == key, ]
  if (nrow(r) == 0) return("n.s.")
  sig_stars(r$conf_low, r$conf_high)
}

# =====================================================================
# Panels a, b: phase-level rainclouds with brackets
# =====================================================================
ag <- aggregate(cbind(any_sale, wm_dishes) ~ maquis_id + treat + phase_num + arm,
                data = daily_dta, FUN = mean, na.rm = TRUE)

# Map phase_num to relative-week midpoints so a/b align with c/d ribbons
phase_to_week <- c(`1` = -1, `2` = 2, `3` = 5)

make_raincloud_data <- function(ag, outcome_col) {
  d <- ag[!is.na(ag[[outcome_col]]), ]
  d$val <- d[[outcome_col]]
  d$xc <- phase_to_week[as.character(d$phase_num)]
  d$x <- d$xc + ifelse(d$arm == "Poster", -0.40, 0.40)
  summ <- aggregate(val ~ arm + phase_num, data = d, FUN = mean)
  summ$xc <- phase_to_week[as.character(summ$phase_num)]
  summ$x <- summ$xc + ifelse(summ$arm == "Poster", -0.40, 0.40)
  summ$n <- aggregate(val ~ arm + phase_num, data = d, FUN = length)$val
  list(data = d, summ = summ)
}

rc_sale <- make_raincloud_data(ag, "any_sale")
rc_dish <- make_raincloud_data(ag, "wm_dishes")
rc_sale$data$val <- rc_sale$data$val * 100
rc_sale$summ$val <- rc_sale$summ$val * 100

make_brackets <- function(summ, key, below_gap) {
  out <- list()
  for (ph_num in 1:3) {
    ph_name <- c("Baseline", "Contract", "Follow-up")[ph_num]
    sc <- summ[summ$phase_num == ph_num & summ$arm == "Poster", ]
    st <- summ[summ$phase_num == ph_num & summ$arm == "Poster+Compensation", ]
    if (nrow(sc) == 0 || nrow(st) == 0) next

    if (ph_name == "Baseline") {
      stars <- base_sig(key)
      bcol  <- "grey50"
    } else {
      r <- ct[ct$key == key & ct$phase == ph_name, ]
      if (nrow(r) == 0) next
      stars <- sig_stars(r$conf_low, r$conf_high)
      bcol  <- if (ph_name == "Contract") col_contract else "grey50"
    }

    bx   <- phase_to_week[as.character(ph_num)] + 0.78
    y_lo <- min(sc$val, st$val)
    y_hi <- max(sc$val, st$val)

    if (ph_name == "Baseline") {
      lab_x <- bx; lab_y <- y_lo - below_gap; hj <- 1; vj <- 1
    } else {
      lab_x <- bx + 0.08; lab_y <- (y_lo + y_hi) / 2; hj <- 0; vj <- 0.5
    }

    out[[length(out) + 1]] <- data.frame(
      bx = bx, y_lo = y_lo, y_hi = y_hi, tick_w = 0.08,
      lab_x = lab_x, lab_y = lab_y, hj = hj, vj = vj,
      lab = stars, col = bcol, stringsAsFactors = FALSE)
  }
  if (length(out) == 0) return(NULL)
  do.call(rbind, out)
}

make_raincloud_panel <- function(rc, key, letter, unit) {
  d <- rc$data
  s <- rc$summ
  brk <- make_brackets(s, key, below_gap = if (key == "bin") 4 else 1.5)

  polys <- list(); dots <- list()
  for (i in seq_len(nrow(s))) {
    sub <- d[d$phase_num == s$phase_num[i] & d$arm == s$arm[i], ]
    pv <- half_violin(sub$val, s$x[i], wscale = 0.30)
    if (nrow(pv) > 0) {
      pv$arm <- s$arm[i]; pv$grp <- paste(s$phase_num[i], s$arm[i])
      polys[[length(polys) + 1]] <- pv
    }
    dots[[length(dots) + 1]] <- data.frame(
      x = s$x[i] - 0.14 + runif(nrow(sub), -0.06, 0.06),
      y = sub$val, arm = s$arm[i])
  }
  polys_df <- do.call(rbind, polys)
  dots_df  <- do.call(rbind, dots)

  # Dividers at contract start (week 0) and end (week 4) — same as ribbon panels
  top_div <- c(0, 4)
  phase_ann <- data.frame(
    x = c(2, 5), lab = c("Contract impact", "Short-run persistence"),
    col = c(col_contract, "grey35"))

  p <- ggplot() +
    annotate("rect", xmin = top_div[1], xmax = top_div[2],
             ymin = -Inf, ymax = Inf, fill = col_contract, alpha = 0.06) +
    geom_vline(xintercept = top_div, linetype = "dashed",
               linewidth = 0.4, colour = "grey40") +
    geom_polygon(data = polys_df,
                 aes(x = x, y = y, fill = arm, group = grp),
                 alpha = 0.30, colour = NA, show.legend = FALSE) +
    geom_point(data = dots_df, aes(x = x, y = y, colour = arm),
               size = 1.8, alpha = 0.5, stroke = 0, show.legend = FALSE) +
    geom_point(data = s, aes(x = x, y = val, fill = arm), shape = 23,
               size = 3.0, colour = "white", stroke = 0.7, show.legend = FALSE) +
    geom_text(data = s, aes(x = x, y = val, label = round(val)),
              nudge_y = 3, vjust = 0,
              size = SZ_ANNOT, colour = "grey20") +
    scale_fill_manual(values = arm_palette) +
    scale_colour_manual(values = arm_palette) +
    scale_x_continuous(breaks = c(-1, 2, 5),
                       labels = c("Baseline", "Contract", "Follow-up"),
                       limits = c(-2, 6.5), expand = c(0, 0))

  # Phase region annotations removed from inside the panel — they overlapped
  # the distributions. The x-axis labels "Baseline / Contract / Follow-up"
  # already name the phases, and the contract shading + dividers show the
  # boundaries. "Contract impact" and "Short-run persistence" belong in the
  # figure caption instead.

  # Brackets
  if (!is.null(brk)) {
    p <- p +
      geom_segment(data = brk,
                   aes(x = bx, xend = bx, y = y_lo, yend = y_hi),
                   linewidth = 0.4, colour = brk$col) +
      geom_segment(data = brk,
                   aes(x = bx, xend = bx - tick_w, y = y_hi, yend = y_hi),
                   linewidth = 0.4, colour = brk$col) +
      geom_segment(data = brk,
                   aes(x = bx, xend = bx - tick_w, y = y_lo, yend = y_lo),
                   linewidth = 0.4, colour = brk$col) +
      geom_text(data = brk,
                aes(x = lab_x, y = lab_y, label = lab, hjust = hj),
                vjust = brk$vj, size = SZ_ANNOT, colour = brk$col,
                fontface = "bold")
  }

  p <- p +
    labs(x = NULL, y = unit,
         title = panel_title(letter,
                             if (key == "bin") "Any wild meat sale"
                             else "Wild meat dishes")) +
    theme_maquis() +
    theme(plot.title.position = "plot",
          panel.grid.major = element_blank(),
          axis.text.x = element_text(size = PT_TICK))
  p
}

pA <- make_raincloud_panel(rc_sale, "bin",  "a", "Share of restaurant-days (%)")
pB <- make_raincloud_panel(rc_dish, "dish", "b", "Dishes/day (restaurant mean)")

# =====================================================================
# Panels c, d, e: daily DiD ribbons
# =====================================================================
dm <- read.csv(file.path(EST_DIR, "daily_margins.csv"), stringsAsFactors = FALSE)
dm$rel_week <- (dm$sales_date - 23886) / 7
dm$phase <- ifelse(dm$sales_date < 23886, "Baseline",
            ifelse(dm$sales_date <= 23914, "Contract", "Follow-up"))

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

make_ribbon_panel <- function(d, letter, short, unit, show_x = FALSE) {
  ggplot(d, aes(x = rel_week, y = estimate)) +
    annotate("rect", xmin = contract_start_wk, xmax = contract_end_wk,
             ymin = -Inf, ymax = Inf, fill = col_contract, alpha = 0.08) +
    geom_hline(yintercept = 0, linewidth = 0.5, colour = "black") +
    geom_ribbon(aes(ymin = conf_low, ymax = conf_high, fill = phase),
                alpha = 0.30, show.legend = FALSE) +
    geom_line(aes(group = 1), colour = "grey30", linewidth = 0.45) +
    geom_vline(xintercept = c(contract_start_wk, contract_end_wk),
               linetype = "dashed", linewidth = 0.4, colour = "grey40") +
    scale_fill_manual(values = c(Baseline = col_baseline,
                                 Contract = col_contract,
                                 `Follow-up` = col_baseline)) +
    scale_x_continuous(breaks = seq(-2, 6, 1),
                       labels = function(x) ifelse(x > 0, paste0("+", x),
                                                   as.character(as.integer(x))),
                       limits = c(-2, 6.5), expand = c(0, 0)) +
    labs(x = if (show_x) "Weeks from contract start" else NULL,
         y = paste0("DiD (", unit, ")"),
         title = panel_title(letter, short)) +
    theme_maquis() +
    theme(plot.title.position = "plot",
          plot.margin = margin(t = 15, r = 5, b = 5, l = 8),
          axis.title.x = element_text(hjust = 0.5, colour = "grey35"),
          axis.title.y = element_text(size = 8),
          axis.text.x = element_text(size = PT_TICK),
          panel.grid.major = element_blank())
}

wm_dish_out <- grep("Wild-meat dishes", unique(dm$outcome), value = TRUE)[1]
nonwm_out   <- grep("Non-wild meat dishes", unique(dm$outcome), value = TRUE)[1]
profit_out  <- grep("profit", unique(dm$outcome), value = TRUE, ignore.case = TRUE)[1]

pC <- make_ribbon_panel(split_dm(dm[dm$outcome == wm_dish_out, ]),
                        "c", "Wild meat dishes (daily effect)", "dishes/day")
pD <- make_ribbon_panel(split_dm(dm[dm$outcome == nonwm_out, ]),
                        "d", "Non-wild meat dishes (daily effect)", "dishes/day")
pE <- make_ribbon_panel(split_dm(dm[dm$outcome == profit_out, ]),
                        "e", "Total profits", "EUR/day", show_x = TRUE)

# =====================================================================
# Panel f: Individual profit changes (half-raincloud)
# =====================================================================
daily_comp_eur <- 50000 / 7 / 655.957

profit_dist <- read.csv(file.path(EST_DIR, "profit_distribution_maquis.csv"),
                        stringsAsFactors = FALSE)
pd <- profit_dist[profit_dist$phase_num == "Contract period", ]
pd$arm_label <- ifelse(pd$treat == "Control", "Poster", "Poster+Comp")

groups <- data.frame(
  label = c("Poster", "P+C\nexcl. payment", "P+C\nincl. payment"),
  x = c(1, 2, 3),
  col = c(col_control, col_treatment, col_seriesC1),
  stringsAsFactors = FALSE
)

poster_vals <- pd$mean_vs_baseline[pd$arm_label == "Poster"]
treat_raw   <- pd$mean_vs_baseline[pd$arm_label == "Poster+Comp"]
treat_net   <- pd$mean_vs_baseline[pd$arm_label == "Poster+Comp"] + daily_comp_eur
poster_vals <- poster_vals[!is.na(poster_vals)]
treat_raw   <- treat_raw[!is.na(treat_raw)]
treat_net   <- treat_net[!is.na(treat_net)]
vals_list <- list(poster_vals, treat_raw, treat_net)

polys <- list(); dots <- list()
for (i in 1:3) {
  pv <- half_violin(vals_list[[i]], groups$x[i], wscale = 0.35)
  if (nrow(pv) > 0) {
    pv$grp <- groups$label[i]; pv$col <- groups$col[i]
    polys[[i]] <- pv
  }
  dots[[i]] <- data.frame(
    x = groups$x[i] - 0.18 + runif(length(vals_list[[i]]), -0.06, 0.06),
    y = vals_list[[i]], col = groups$col[i])
}
polys_df <- do.call(rbind, polys)
dots_df  <- do.call(rbind, dots)
means_df <- data.frame(x = groups$x, m = sapply(vals_list, mean), col = groups$col)

pF <- ggplot() +
  geom_hline(yintercept = 0, linewidth = 0.5, colour = "black") +
  geom_polygon(data = polys_df, aes(x = x, y = y, group = grp),
               fill = polys_df$col, alpha = 0.25, colour = NA) +
  geom_point(data = dots_df, aes(x = x, y = y),
             colour = dots_df$col, size = 1.1, alpha = 0.5, stroke = 0) +
  annotate("point", x = means_df$x[1], y = means_df$m[1],
           fill = means_df$col[1], shape = 23, size = 3.5, colour = "white", stroke = 0.8) +
  annotate("point", x = means_df$x[2], y = means_df$m[2],
           fill = means_df$col[2], shape = 23, size = 3.5, colour = "white", stroke = 0.8) +
  annotate("point", x = means_df$x[3], y = means_df$m[3],
           fill = means_df$col[3], shape = 23, size = 3.5, colour = "white", stroke = 0.8) +
  annotate("text", x = means_df$x[1] - 0.25, y = means_df$m[1],
           label = sprintf("%.0f", means_df$m[1]),
           size = SZ_ANNOT, colour = means_df$col[1], hjust = 1, fontface = "bold") +
  annotate("text", x = means_df$x[2] - 0.25, y = means_df$m[2],
           label = sprintf("%.0f", means_df$m[2]),
           size = SZ_ANNOT, colour = means_df$col[2], hjust = 1, fontface = "bold") +
  annotate("text", x = means_df$x[3] + 0.5, y = means_df$m[3],
           label = sprintf("%.0f", means_df$m[3]),
           size = SZ_ANNOT, colour = means_df$col[3], hjust = 0, fontface = "bold") +
  scale_x_continuous(breaks = groups$x, labels = groups$label, limits = c(0.4, 3.9)) +
  scale_y_continuous(limits = c(-130, 70)) +
  labs(x = NULL, y = "Profit change vs baseline\n(EUR/day)",
       title = panel_title("f", "Individual profit changes")) +
  theme_maquis() +
  theme(plot.title.position = "plot", axis.text.x = element_text(size = PT_TICK))

# =====================================================================
# Assemble — give rows 1 and 3 more height for the rainclouds
# =====================================================================
# Standalone legend as a dummy plot
legend_df <- data.frame(
  x = 1:2, y = 1:2,
  arm = factor(c("Poster", "Poster+Compensation"),
               levels = c("Poster", "Poster+Compensation"))
)
p_legend <- ggplot(legend_df, aes(x = x, y = y, fill = arm, colour = arm)) +
  geom_point(shape = 23, size = 3, stroke = 0.6, colour = "white") +
  scale_fill_manual(values = arm_palette, name = NULL) +
  theme_void() +
  theme(legend.position = "bottom",
        legend.text = element_text(size = 9))
legend_grob <- cowplot::get_legend(p_legend)

p <- (pA | pB) / (pC | pD) / (pE | pF) / wrap_elements(legend_grob) +
  plot_layout(heights = c(1.4, 1, 1.4, 0.15))

ggsave(file.path("..", "..", "results", "figures", "fig_merged_6panel.png"),
       p, width = 7.5, height = 8, dpi = 600, bg = "white")
cat("Saved fig_merged_6panel.png\n")
