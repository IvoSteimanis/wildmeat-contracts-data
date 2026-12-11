# fig_cost_effectiveness.R -- #fig-cost-effectiveness (two-panel)
# Panel a: program cost composition per treated maquis (as-implemented vs at-scale).
# Panel b: cost per kg of wild meat avoided, point + 95% CI (per-protocol vs at-scale).
#
# All numbers read from results/estimates/ce_headline.csv, which is written by
# 02_robustness_ce_sensitivity.do and is the single source for the Results
# "Scalability" prose. The avoided-quantity CI propagates the DiD dishes/day
# effect CIs; the horizon is conservative (contract + observed 2-wk post effect,
# zero persistence thereafter, supported by the 12-month null).
#
# NOTE: this REPLACES the old cost-per-kg-vs-price curve (former demand-curve
# panel C), which was unidentified: compliance / avoided kg was only ever
# measured at the realized 50k price, so cost-effectiveness cannot be projected
# across other prices. The demand curve (who accepts at what price) is a separate,
# identified object shown in fig_demand_curve.R.

if (!exists("theme_maquis")) source("theme_maquis.R")

ce  <- read_estimates("ce_headline.csv")
val <- function(m, s) ce$estimate[ce$metric == m & ce$scenario == s]
lo  <- function(m, s) ce$conf_low[ce$metric == m & ce$scenario == s]
hi  <- function(m, s) ce$conf_high[ce$metric == m & ce$scenario == s]

eur <- function(x) sprintf("€%.0f", x)

## ---- Panel a: cost composition per treated maquis --------------------------
sc_lvls <- c("As\nimplemented", "At scale\n(projected)")
# Payment administration (~EUR 12) folded into compensation; shared research costs
# (implementation, screening) are the treated share, allocated across the 54 maquis that started (2026-12-07).
compA <- data.frame(
  scenario  = factor(c(rep("As\nimplemented", 4), "At scale\n(projected)"),
                     levels = sc_lvls),
  component = c("Compensation & administration", "Poster payment",
                "Implementation & monitoring", "Screening & recruitment",
                "Compensation + monitoring"),
  eur       = c(val("comp_maquis", "per_protocol") + val("admin_maquis", "per_protocol"),
                val("poster_maquis", "per_protocol"),   # added 2026-11-25 (was missing)
                val("impl_maquis",   "per_protocol"),
                val("screen_maquis", "per_protocol"),
                val("total_maquis",  "at_scale"))
)
# stack order (top -> bottom): Screening, Implementation, Compensation & administration
compA$component <- factor(
  compA$component,
  levels = c("Screening & recruitment", "Implementation & monitoring",
             "Poster payment", "Compensation & administration",
             "Compensation + monitoring"))
comp_cols <- c("Compensation & administration" = col_followup,     # orange (maquis payment + admin)
               "Poster payment"                = "#F3C27A",        # light orange (both arms; not at scale)
               "Implementation & monitoring"   = "#A6A6A6",        # mid grey (evaluation)
               "Screening & recruitment"       = "#CFCFCF",        # light grey (census + recruitment)
               "Compensation + monitoring"     = col_donor_accent) # blue (projection)
tot_pp <- val("total_maquis", "per_protocol")
tot_su <- val("total_maquis", "at_scale")

# In-bar label colour by segment luminance, not a blanket white. The EUR 90
# screening segment is #CFCFCF, on which white text fails contrast outright; the
# EUR 168 implementation segment on #A6A6A6 is marginal. Computing it means the
# labels stay legible if a component colour ever changes.
lum <- function(hex) {
  v <- col2rgb(hex) / 255
  v <- ifelse(v <= 0.03928, v / 12.92, ((v + 0.055) / 1.055)^2.4)
  as.numeric(0.2126 * v[1, ] + 0.7152 * v[2, ] + 0.0722 * v[3, ])
}
compA$lab_col <- ifelse(lum(comp_cols[as.character(compA$component)]) > 0.45,
                        "grey10", "white")

pA <- ggplot(compA, aes(x = scenario, y = eur, fill = component)) +
  geom_col(width = 0.72, colour = "white", linewidth = 0.3) +   # 0.62 clipped "Compensation" (2026-11-21)
  # No in-bar value on the at-scale bar: it is a single segment whose value is
  # already the bar total printed above it, and printing it twice collided with
  # the direct component label below.
  geom_text(aes(label = ifelse(component == "Compensation + monitoring",
                               "", eur(eur))),
            position = position_stack(vjust = 0.5),
            size = SZ_ANNOT, colour = compA$lab_col) +
  annotate("text", x = 1, y = tot_pp + 28, label = eur(tot_pp),
           fontface = "bold", size = pt_to_size(10)) +
  annotate("text", x = 2, y = tot_su + 28, label = eur(tot_su),
           fontface = "bold", size = pt_to_size(10)) +
  # The at-scale bar is a single undivided quantity, so a legend entry for it
  # invited the reader to hunt for a fourth component in the left bar that does
  # not exist. It is labelled directly instead and dropped from the key, which
  # now describes only the three-part decomposition.
  # Label shortened from three lines to two (reviewer: "text does not fit
  # into the bar"). Dropped "only" and consolidated.
  annotate("text", x = 2, y = tot_su / 2, label = "Compensation\n+ monitoring",
           size = SZ_MIN, colour = "white", lineheight = 1.05) +
  scale_fill_manual(values = comp_cols, name = NULL,
                    breaks = c("Compensation & administration", "Poster payment",
                               "Implementation & monitoring",
                               "Screening & recruitment")) +
  scale_y_continuous(expand = expansion(mult = c(0, 0.14))) +
  guides(fill = guide_legend(ncol = 1)) +   # 2 columns clipped at the left edge (2026-11-25)
  labs(title = panel_title("a", "Cost per completed contract",
                           "Compensation is about half of the cost"),
       x = NULL, y = "EUR per completed contract") +
  theme_maquis() +
  theme(panel.grid.major.x = element_blank(),
        legend.position = "bottom", legend.text = element_text(size = 9),
        legend.key.size = unit(0.35, "cm"))

## ---- Panel b: cost per kg avoided, point + 95% CI --------------------------
sB <- c("As implemented", "At scale\n(projected)")
ceB <- data.frame(
  scenario = factor(sB, levels = rev(sB)),
  est = c(val("cost_per_kg", "per_protocol"), val("cost_per_kg", "at_scale")),
  lo  = c(lo("cost_per_kg", "per_protocol"),  lo("cost_per_kg", "at_scale")),
  hi  = c(hi("cost_per_kg", "per_protocol"),  hi("cost_per_kg", "at_scale")),
  proj = c(FALSE, TRUE)
)
kg_pt <- val("avoided_kg", "observed") / 1000
kg_lo <- lo("avoided_kg", "observed") / 1000
kg_hi <- hi("avoided_kg", "observed") / 1000

# MARKER COLLISION RESOLVED 2026-08-03. This panel used an OPEN marker to mean
# "projected rather than observed", while Figure 3 panels b-c use an open marker
# to mean "the confidence interval includes zero". Two meanings, one encoding,
# same paper. Fill state now carries only the inferential meaning paper-wide, so
# both estimates here are filled (neither interval includes zero) and projection
# is encoded by a DASHED interval line plus a direct in-plot label.
pB <- ggplot(ceB, aes(x = est, y = scenario)) +
  geom_linerange(aes(xmin = lo, xmax = hi, colour = proj, linetype = proj),
                 linewidth = 0.8) +
  geom_point(aes(colour = proj), shape = 16, size = 2.2) +
  geom_text(aes(label = sprintf("€%.2f  [%.2f, %.2f]", est, lo, hi)),
            vjust = -1.4, size = SZ_ANNOT, colour = "grey15") +
  annotate("text", x = ceB$hi[ceB$proj] * 0.62, y = 1,
           label = "projected · lower bound", vjust = 2.4,
           size = SZ_MIN, colour = col_donor_accent, fontface = "italic") +
  scale_linetype_manual(values = c(`FALSE` = "solid", `TRUE` = "22"),
                        guide = "none") +
  scale_colour_manual(values = c(`FALSE` = col_pooled, `TRUE` = col_donor_accent),
                      guide = "none") +
  # Left expansion widened 2026-07-30: the at-scale value label is centred on an
  # estimate near the left edge, so at 0.02 the leading euro sign was clipped.
  scale_x_continuous(limits = c(0, NA), expand = expansion(mult = c(0.14, 0.10))) +
  # Relabelled 2026-07-31: "avoided" alone asserts wild meat left in the forest,
  # which the design cannot establish (suppliers are unobserved). What is measured
  # is sales not made at treated restaurants. See SI Table S10 for the
  # displacement scenarios.
  labs(title = panel_title("b", "Cost per kg of sales avoided",
                           "A few euros per kg, less at scale"),
       subtitle = sprintf("~%.1f tons of sales avoided (95%% CI %.1f–%.1f)", kg_pt, kg_lo, kg_hi),
       x = "EUR per kg of sales avoided", y = NULL) +
  theme_maquis() +
  theme(plot.subtitle = element_text(size = PT_MIN, colour = "grey40"),
        panel.grid.major.y = element_blank())

## ---- Combine ---------------------------------------------------------------
# 2026-08-06: cost composition (pA) and cost-per-kg (pB) moved to text/SI.
# The main-text figure now shows only the demand curve, built by
# fig_demand_curve.R and passed here as an .rds.
EUR_CFA <- CFA_PER_EUR
pC_path <- file.path(maquis_analysis_root(), "results", "intermediate",
                     "demand_panel.rds")
if (!file.exists(pC_path))
  stop("demand_panel.rds not found. Run fig_demand_curve.R before this script; ",
       "run_all_figures.R already orders them correctly.")
pC <- readRDS(pC_path)

save_fig(pC, "cost_effectiveness", width = "double", height = 3.8)

# Retain cost panels as an SI figure
p_si <- pA + pB + patchwork::plot_layout(widths = c(1, 1.25))
save_fig(p_si, "cost_composition_SI", width = "double", height = 4.0)
