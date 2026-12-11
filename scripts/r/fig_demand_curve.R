# fig_demand_curve.R -- #fig-demand (two-panel).
# Panel A: demand by participation group (current sellers, MPL-based).
# Panel B: sample definition sensitivity (current sellers, +intentional, +all stoppers).
#
# (The former Panel C, cost per kg vs weekly price, was removed as unidentified:
#  compliance / avoided kg was only measured at the realized 50k price, so
#  cost-effectiveness cannot be projected across prices. Cost-effectiveness now
#  lives in fig_cost_effectiveness.R.)
#
# Reads processed/2026_followup_rdy.dta (cleaned by 01_7_clean_followup2026.do).
# Variables: wta_followup, bushmeat_current_check, stopped_intentional,
#            participation_recall, accept_{price}.

if (!exists("theme_maquis")) source("theme_maquis.R")
suppressPackageStartupMessages(library(haven))

# --- Parameters (mirrored from 03_followup_wta_allocation.do) ----------------
PRICES       <- seq(10000, 65000, by = 5000)
BINDING      <- 60000
PHASE1       <- 50000
BUDGET_EUR   <- 3825
WEEKS        <- 4
MM_FEE       <- 1.01
EUR_CFA      <- CFA_PER_EUR   # single definition lives in theme_maquis.R
N_ASST       <- 4
ASST_DAY     <- 61
ASST_BONUS   <- 7.6

# --- Load data ---------------------------------------------------------------
root <- maquis_analysis_root()
dta  <- read_dta(file.path(root, "processed", "2026_followup_rdy.dta"))
dta  <- as.data.frame(dta)

# MPL respondents: have a WTA (or always-reject, coded NA but still answered MPL)
has_mpl <- !is.na(dta$accept_10000)
mpl     <- dta[has_mpl, ]

# Groups from the assignment records, not self-report (IS 2026-10-28), as in
# 02_analysis_wta_participation.do: former participant = assigned an arm AND started the
# contract; everyone else (incl. two poster owners who withdrew before the start) = 0.
base <- as.data.frame(read_dta(file.path(root, "processed", "2025_field_study_surveys_anon.dta"),
                               col_select = c("maquis_id", "wave2", "participation", "started_project")))
base <- base[base$wave2 == 1 & !duplicated(base$maquis_id), ]
# kept as a separate vector: mpl is later rbind-ed with other subsets of dta
grp_rec <- rep(0, nrow(mpl))
ix <- match(mpl$maquis_id, base$maquis_id)
st <- !is.na(ix) & !is.na(base$started_project[ix]) & base$started_project[ix] == 1
grp_rec[st & base$participation[ix] == 1] <- 1
grp_rec[st & base$participation[ix] == 2] <- 2

# Stoppers: no longer selling bushmeat (WTA conceptually = 0)
stoppers <- dta[!is.na(dta$bushmeat_current_check) & dta$bushmeat_current_check == 0, ]

# Separate intentional vs other stoppers
if ("stopped_intentional" %in% names(stoppers)) {
  intent_stop <- stoppers[!is.na(stoppers$stopped_intentional) & stoppers$stopped_intentional == 1, ]
  other_stop  <- stoppers[is.na(stoppers$stopped_intentional) | stoppers$stopped_intentional != 1, ]
} else {
  intent_stop <- stoppers[0, ]
  other_stop  <- stoppers
}

# Three sample definitions
sample_defs <- list(
  sellers = mpl,
  intent  = rbind(mpl, intent_stop),
  all     = rbind(mpl, stoppers)
)

n_sellers <- nrow(mpl)
n_intent  <- nrow(intent_stop)
n_other   <- nrow(other_stop)

# --- Helper: compute demand D(p) = share with WTA <= p ----------------------
# wta_vec: numeric vector of WTA values (NA = always reject / right-censored)
demand_at <- function(wta_vec, prices) {
  n <- length(wta_vec)
  sapply(prices, function(p) sum(wta_vec <= p, na.rm = TRUE) / n)
}

# Assign WTA: use wta_followup for MPL, 0 for stoppers
get_wta <- function(df) {
  wta <- df$wta_followup
  wta[!is.na(df$bushmeat_current_check) & df$bushmeat_current_check == 0 & is.na(wta)] <- 0
  wta
}

# --- Wilson score CI ---------------------------------------------------------
wilson_ci <- function(k, n, z = 1.96) {
  if (n == 0) return(c(lo = 0, hi = 0))
  p_hat  <- k / n
  denom  <- 1 + z^2 / n
  centre <- (p_hat + z^2 / (2 * n)) / denom
  margin <- z * sqrt((p_hat * (1 - p_hat) + z^2 / (4 * n)) / n) / denom
  c(lo = max(0, centre - margin), hi = min(1, centre + margin))
}

# --- Budget feasibility (same logic as 03_followup_wta_allocation.do) --------
monitoring_cost <- function(n_maq) {
  if (n_maq == 0) return(0)
  d <- ceiling(n_maq / 6)
  N_ASST * d * WEEKS * ASST_DAY + N_ASST * WEEKS * ASST_BONUS
}

max_fundable <- function(n_eligible, price_cfa) {
  best <- 0
  for (try_n in seq_len(n_eligible)) {
    pay <- try_n * price_cfa * WEEKS * MM_FEE / EUR_CFA
    if (pay + monitoring_cost(try_n) <= BUDGET_EUR) best <- try_n
  }
  best
}

# --- Compute demand curves ---------------------------------------------------
plot_prices <- c(0, PRICES)
prices_eur  <- plot_prices / EUR_CFA

# By sample definition
wta_list <- lapply(sample_defs, get_wta)
dem_list <- lapply(wta_list, demand_at, prices = plot_prices)

# By participation group (current sellers only)
# Arm labels follow the Results convention (poster / poster+compensation), 2026-09-25
grp_labels <- c("Non-participants", "Poster", "Poster + compensation")   # wording IS 2026-10-28
grp_codes  <- c(0, 1, 2)
dem_groups <- setNames(lapply(grp_codes, function(g) {
  sub <- mpl[grp_rec == g, ]
  demand_at(get_wta(sub), plot_prices)
}), grp_labels)
n_groups <- setNames(sapply(grp_codes, function(g) sum(grp_rec == g)), grp_labels)
# Group sizes must match the Stata export (was hard-coded 21/15/21; the follow-up dedup fix of 2026-12-09
# recovered one non-participant interview).
.wp <- read.csv(file.path(root, "results", "estimates", "wta_participation.csv"))
.wp <- .wp[.wp$analysis == "accept_10000", ]
stopifnot(n_groups[["Non-participants"]] == .wp$n[.wp$group == "Non-participants"],
          n_groups[["Poster"]] + n_groups[["Poster + compensation"]] == .wp$n[.wp$group == "Participants"])

# Wilson CI for pooled current sellers
ci_mat <- t(sapply(plot_prices, function(p) {
  k <- sum(get_wta(mpl) <= p, na.rm = TRUE)
  wilson_ci(k, n_sellers)
}))

# Budget feasibility for Panel C
feas <- data.frame(
  price_eur = PRICES / EUR_CFA,
  price   = PRICES,
  cost_eur = PRICES * WEEKS / EUR_CFA
)
feas$n_willing <- sapply(PRICES, function(p) sum(get_wta(mpl) <= p, na.rm = TRUE))
feas$funded    <- mapply(function(nw, p) {
  mf <- max_fundable(nw, p)
  min(nw, mf)
}, feas$n_willing, feas$price)
feas$is_drawn <- feas$price == BINDING

# --- Panel A: Demand by group ------------------------------------------------
# Build long data frame
df_a <- do.call(rbind, lapply(grp_labels, function(g) {
  data.frame(price_eur = prices_eur, share = dem_groups[[g]],
             group = paste0(g, " (n=", n_groups[g], ")"),
             stringsAsFactors = FALSE)
}))
df_a$group <- factor(df_a$group, levels = paste0(grp_labels, " (n=", n_groups[grp_labels], ")"))

df_pooled <- data.frame(price_eur = prices_eur, share = dem_list$sellers,
                        ci_lo = ci_mat[, "lo"], ci_hi = ci_mat[, "hi"])

pooled_lab <- sprintf("All current sellers (n=%d)", n_sellers)
# The label must live IN the data frame: the panel is saved as an .rds and
# rebuilt by fig_cost_effectiveness.R in a fresh session, where a global
# variable referenced from aes() would not exist.
df_pooled$series <- pooled_lab

group_cols <- setNames(
  c(col_nonparticipant, col_control, col_treatment),
  levels(df_a$group)
)
group_shapes <- setNames(c(17, 15, 16), levels(df_a$group))

# The pooled series is mapped to a named colour/shape level so the most
# prominent element in the panel appears in the legend; per-layer linewidth
# and alpha keep it visually dominant over the toned-down group lines.
# IS / EB / NS 2026-10-28: the differences between the groups are the message, so the group
# curves are the bold series and the pooled average recedes (dashed, ~20% opacity, no points).
all_cols   <- c(setNames("black", pooled_lab), group_cols)
all_shapes <- c(setNames(NA, pooled_lab), group_shapes)
key_order  <- c(names(group_cols), pooled_lab)
POOL_ALPHA <- 0.2

pA <- ggplot() +
  geom_ribbon(data = df_pooled, aes(x = price_eur, ymin = ci_lo, ymax = ci_hi),
              fill = "grey50", alpha = 0.07) +
  geom_line(data = df_pooled, aes(x = price_eur, y = share, colour = series),
            linewidth = 0.9, linetype = "dashed", alpha = POOL_ALPHA) +
  geom_line(data = df_a, aes(x = price_eur, y = share, colour = group),
            linewidth = 1.1) +
  geom_point(data = df_a, aes(x = price_eur, y = share, colour = group, shape = group),
             size = 2.3) +
  # Both salient prices marked. RELABELLED 2026-08-03: these read "Phase 1" and
  # "Drawn", which mean nothing without the caption, and the caption described
  # them in entirely different words ("the 50,000 CFA price used in the original
  # intervention", "the 60,000 CFA price later drawn as binding"). The figure now
  # names each price in-plot and is self-contained.
  #
  # The lottery line was #DC2626, a saturated red hardcoded outside the palette
  # and sitting in the same panel as col_treatment vermilion #D55E00: two
  # unrelated reds, one meaning an arm and one meaning a price. Both reference
  # lines are now neutral grey and separate by LINETYPE, which is the right
  # channel for a rule that encodes neither an arm nor a phase.
  geom_vline(xintercept = PHASE1 / EUR_CFA, linewidth = 0.4, linetype = "dashed",
             colour = "grey45", alpha = 0.8) +
  geom_vline(xintercept = BINDING / EUR_CFA, linewidth = 0.4, linetype = "dotted",
             colour = "grey25", alpha = 0.8) +
  annotate("text", x = PHASE1 / EUR_CFA - 1.07, y = 0.03,
           label = "Study price",
           size = SZ_MIN, colour = "grey45", hjust = 1, vjust = 0) +
  annotate("text", x = BINDING / EUR_CFA + 1.07, y = 0.03,
           label = "Lottery price",
           size = SZ_MIN, colour = "grey25", hjust = 0, vjust = 0) +
  scale_colour_manual(values = all_cols, breaks = key_order, name = NULL) +
  scale_shape_manual(values = all_shapes, breaks = key_order, name = NULL, guide = "none") +
  guides(colour = guide_legend(nrow = 2, byrow = TRUE,
    override.aes = list(linewidth = c(1.1, 1.1, 1.1, 0.9),
                        alpha     = c(1, 1, 1, 0.35),
                        linetype  = c("solid", "solid", "solid", "dashed"),
                        shape     = unname(all_shapes[key_order]),
                        size      = c(2.3, 2.3, 2.3, 0)))) +
  # Ticks were 12 labels at 7 pt rotated 45 degrees. Horizontal and thinned to
  # every second price: the rotation was needed only because every price was
  # labelled, and the intermediate ticks remain visible as unlabelled breaks.
  scale_x_continuous(breaks = PRICES / EUR_CFA,
                     # 2026-11-21 (IS): the study price is written EUR 76.2 in the text,
                     # so that tick gets one decimal; the other MPL levels stay whole euros.
                     # value captured now: the panel is saved as .rds and drawn later by
                     # fig_cost_effectiveness.R, where PHASE1 does not exist
                     labels = local({ s <- PHASE1 / EUR_CFA
                                      function(z) ifelse(abs(z - s) < 1e-6,
                                                         sprintf("%.1f", z), sprintf("%.0f", z)) }),
                     sec.axis = sec_axis(~ . * EUR_CFA / 1000,
                                         name = "Weekly payment (1,000 CFA)",
                                         breaks = PRICES / 1000,
                                         labels = function(z)
                                           ifelse(seq_along(z) %% 2 == 1,
                                                  sprintf("%.0f", z), ""))) +
  scale_y_continuous(labels = scales::percent_format(accuracy = 1), limits = c(-0.03, 1.05)) +
  # No header: single-panel figures carry no interpretive title (it would
  # double with the caption); the header lives in the caption instead.
  labs(x = "Weekly payment (EUR)", y = "Share accepting contract",
       title = NULL) +
  theme_maquis() +
  theme(plot.margin = margin(5.5, 20, 5.5, 5.5)) +
  theme(legend.text = element_text(size = 9),
        legend.key.size = unit(0.35, "cm"),
        legend.position = "bottom",
        panel.grid.major = element_blank(),
        panel.grid.minor = element_blank(),
        axis.title.x.top = element_text(colour = "grey35"),
        axis.text.x.top = element_text(colour = "grey45"))

# --- Panel B: Sample definition sensitivity ----------------------------------
samp_labels <- c(
  paste0("Current sellers (n=", n_sellers, ")"),
  paste0("+ intentional stoppers (n=", n_sellers + n_intent, ")"),
  paste0("+ all who stopped (n=", n_sellers + n_intent + n_other, ")")
)
samp_cols <- c(col_pooled, col_donor_accent, col_contract)
samp_shapes <- c(16, 15, 17)
samp_lines  <- c("solid", "dashed", "dotted")

df_b <- do.call(rbind, lapply(seq_along(samp_labels), function(i) {
  key <- c("sellers", "intent", "all")[i]
  data.frame(price_eur = prices_eur, share = dem_list[[key]],
             sample = samp_labels[i], stringsAsFactors = FALSE)
}))
df_b$sample <- factor(df_b$sample, levels = samp_labels)

pB <- ggplot(df_b, aes(x = price_eur, y = share, colour = sample,
                        linetype = sample, shape = sample)) +
  geom_ribbon(data = data.frame(
    price_eur = prices_eur,
    lo = dem_list$sellers,
    hi = dem_list$all
  ), aes(x = price_eur, ymin = lo, ymax = hi),
  inherit.aes = FALSE, fill = col_contract, alpha = 0.08) +
  geom_line(linewidth = 0.7) +
  geom_point(size = 1.8) +
  geom_vline(xintercept = PHASE1 / EUR_CFA, linewidth = 0.4, linetype = "dashed",
             colour = "grey55", alpha = 0.7) +
  geom_vline(xintercept = BINDING / EUR_CFA, linewidth = 0.5, linetype = "dotted",
             colour = "grey25", alpha = 0.8) +
  # Same relabelling and de-reddening as panel A above; this SI panel carried the
  # identical cryptic labels and the same off-palette #DC2626.
  annotate("text", x = PHASE1 / EUR_CFA - 1.07, y = 0.03,
           label = sprintf("Study price\nEUR %.0f (%s CFA)",
                           PHASE1 / EUR_CFA, format(PHASE1, big.mark = ",")),
           size = SZ_MIN, colour = "grey45", hjust = 1, vjust = 0,
           lineheight = 0.95) +
  annotate("text", x = BINDING / EUR_CFA + 1.07, y = 0.03,
           label = sprintf("Lottery price\nEUR %.0f (%s CFA)",
                           BINDING / EUR_CFA, format(BINDING, big.mark = ",")),
           size = SZ_MIN, colour = "grey25", hjust = 0, vjust = 0,
           lineheight = 0.95) +
  annotate("text", x = 18.3, y = dem_list$intent[1] + 0.10,
           label = paste0(n_intent, " intentional\nstoppers (WTA=0)"),
           size = SZ_MIN, colour = col_donor_accent, hjust = 0) +
  annotate("segment", x = 15.2, xend = 3.0, y = dem_list$intent[1] + 0.08,
           yend = dem_list$intent[1] + 0.01,
           colour = col_donor_accent, linewidth = 0.3,
           arrow = arrow(length = unit(0.08, "cm"))) +
  annotate("text", x = 18.3, y = dem_list$all[1] + 0.04,
           label = paste0("+", n_other, " non-intentional"),
           size = SZ_MIN, colour = col_contract, hjust = 0) +
  annotate("segment", x = 15.2, xend = 3.0, y = dem_list$all[1] + 0.02,
           yend = dem_list$all[1] + 0.01,
           colour = col_contract, linewidth = 0.3,
           arrow = arrow(length = unit(0.08, "cm"))) +
  scale_colour_manual(values = setNames(samp_cols, samp_labels), name = NULL) +
  scale_shape_manual(values = setNames(samp_shapes, samp_labels), name = NULL) +
  scale_linetype_manual(values = setNames(samp_lines, samp_labels), name = NULL) +
  scale_x_continuous(breaks = PRICES / EUR_CFA,
                     labels = function(z) sprintf("%.0f", z)) +
  scale_y_continuous(labels = scales::percent_format(accuracy = 1), limits = c(-0.03, 1.05)) +
  labs(x = "Weekly payment (EUR)", y = "Share accepting contract",
       title = NULL) +
  theme_maquis() +
  theme(plot.title = element_text(size = 9, face = "bold"),
        axis.text.x = element_text(size = 7, angle = 45, hjust = 1),
        legend.text = element_text(size = 9),
        legend.key.size = unit(0.35, "cm"),
        legend.position = c(0.02, 0.98), legend.justification = c(0, 1),
        legend.background = element_rect(fill = alpha("white", 0.9), colour = "grey80", linewidth = 0.3))

# --- Outputs -----------------------------------------------------------------
# MERGED 2026-07-30 (IS): the demand curve now lives in the cost-effectiveness
# figure as panel c, so that price sits next to what the programme costs. The
# sample-sensitivity panel moves to the SI as a standalone figure.
#
# The demand panel is handed over as an .rds rather than duplicating ~150 lines
# of data preparation in fig_cost_effectiveness.R. run_all_figures.R already runs
# this script first (entry 25 vs 26), so the object exists when Fig 5 is built.
inter_dir <- file.path(maquis_analysis_root(), "results", "intermediate")
dir.create(inter_dir, showWarnings = FALSE, recursive = TRUE)
saveRDS(pA, file.path(inter_dir, "demand_panel.rds"))
message("wrote ", file.path(inter_dir, "demand_panel.rds"))

# SI: sample sensitivity on its own
save_fig(pB, "demand_sensitivity", width = "single", height = 3.4)
