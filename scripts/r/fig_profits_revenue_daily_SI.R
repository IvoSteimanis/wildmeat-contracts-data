# fig_profits_revenue_daily_SI.R -- SI figure for daily treatment effects on
# profits and wild meat revenue share (Natalie C31: "have in SM the over-time
# effect for profits and revenues").
#
# Two panels, same visual system as fig_treatment_effects panels c/d:
#   Panel a: Daily profit treatment effect (EUR)
#   Panel b: Daily wild meat revenue share treatment effect (pp)

if (!exists("theme_maquis")) source("theme_maquis.R")

dm <- read_estimates("daily_margins.csv")
dm <- dm[dm$outcome %in% c("Daily profit (EUR)", "Revenue share (pp)"), ]
dm$outcome_lab <- factor(
  c("Daily profit (EUR)" = "Daily profit (EUR)",
    "Revenue share (pp)"      = "Wild meat revenue share (pp)")[dm$outcome],
  levels = c("Daily profit (EUR)", "Wild meat revenue share (pp)"))

dm$rel_week <- (dm$sales_date - 23886) / 7

dm$phase <- ifelse(dm$sales_date < 23886, "Baseline",
            ifelse(dm$sales_date <= 23914, "Contract", "Follow-up"))

bnd_start <- dm[dm$sales_date == 23886, ]
if (nrow(bnd_start) > 0) { bnd_start$phase <- "Baseline"; dm <- rbind(dm, bnd_start) }
bnd_end <- dm[dm$sales_date == 23914, ]
if (nrow(bnd_end) > 0) { bnd_end$phase <- "Follow-up"; dm <- rbind(dm, bnd_end) }

dm$phase <- factor(dm$phase, levels = c("Baseline", "Contract", "Follow-up"))

contract_start_wk <- 0
contract_end_wk   <- (23914 - 23886) / 7

ann <- data.frame(
  rel_week = c(-1, 2, 5),
  lab      = c("Baseline", "Contract", "Follow-up"))

make_panel <- function(dm_sub, letter, short, unit = NULL) {
  ggplot(dm_sub, aes(x = rel_week, y = estimate)) +
    annotate("rect",
             xmin = contract_start_wk, xmax = contract_end_wk,
             ymin = -Inf, ymax = Inf,
             fill = col_contract, alpha = 0.08) +
    geom_hline(yintercept = 0, linewidth = 0.5, colour = "black") +
    geom_ribbon(aes(ymin = conf_low, ymax = conf_high, fill = phase),
                alpha = 0.30, show.legend = FALSE) +
    geom_line(aes(group = 1), colour = "grey30", linewidth = 0.45) +
    geom_vline(xintercept = c(contract_start_wk, contract_end_wk),
               linetype = "dashed", linewidth = 0.4, colour = "grey40") +
    geom_text(data = ann, aes(x = rel_week, y = Inf, label = lab),
              inherit.aes = FALSE, vjust = 1.5, size = SZ_ANNOT,
              colour = "grey35") +
    scale_fill_manual(values = c(Baseline    = col_baseline,
                                 Contract    = col_contract,
                                 `Follow-up` = col_baseline)) +
    scale_x_continuous(breaks = seq(-2, 6, 1),
                       labels = function(x) ifelse(x > 0, paste0("+", x), as.character(as.integer(x))),
                       limits = c(-2, 6), expand = c(0, 0)) +
    labs(x = "Weeks from contract start",
         y = paste0("Treatment ", MINUS, " control",
                    if (!is.null(unit)) paste0(" (", unit, ")") else ""),
         title = panel_title(letter, short)) +
    theme_maquis() +
    theme(plot.title.position = "plot",
          axis.title.x = element_text(hjust = 0.5, colour = "grey35"),
          axis.text.x  = element_text(size = PT_TICK),
          panel.grid.major = element_blank())
}

dm_profit <- dm[dm$outcome_lab == "Daily profit (EUR)", ]
dm_revsh  <- dm[dm$outcome_lab == "Wild meat revenue share (pp)", ]

p_profit <- make_panel(dm_profit, "a", "Daily profit (EUR)",
                       unit = "EUR")
p_revsh  <- make_panel(dm_revsh,  "b", "Wild meat revenue share (pp)",
                       unit = "pp")

p <- p_profit + p_revsh +
  patchwork::plot_layout(ncol = 2)

save_fig(p, "profits_revenue_daily_SI", width = "double", height = 3.0)
