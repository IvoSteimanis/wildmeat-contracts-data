# fig_sales_by_maquis.R -- SI Figures S5a/S5b. Daily wild meat plates sold for
# each individual maquis, treatment and control groups shown separately. Ports
# the old Stata xtline small-multiples (bushmeat_sales_*_each_maquis.png) to the
# Okabe-Ito style: one panel per maquis, dashed contract-window dividers, arm
# colour, no in-figure title. Reads processed/fieldexperiment_daily.dta
# (maquis_id/date/treat/plates only; identifier columns are never touched).

if (!exists("theme_maquis")) source("theme_maquis.R")
suppressPackageStartupMessages(library(haven))

d <- as.data.frame(read_dta(file.path(maquis_analysis_root(),
                    "processed", "fieldexperiment_daily.dta")))
d <- d[is.finite(d$total_bushmeat_sold_w), ]

by_maquis <- function(is_treat, colour, stem, nrow_panels) {
  sub <- d[d$treat == is_treat, ]
  sub$maquis_id <- factor(sub$maquis_id)
  p <- ggplot(sub, aes(x = sales_date, y = total_bushmeat_sold_w)) +
    geom_vline(xintercept = c(divider_contract, divider_endcont),
               linetype = "dashed", colour = "grey55", linewidth = 0.35) +
    geom_line(colour = colour, linewidth = 0.45) +
    facet_wrap(~maquis_id, ncol = 6) +
    scale_x_date(date_labels = "%d %b", date_breaks = "3 weeks") +
    scale_y_continuous(breaks = seq(0, 80, 20), limits = c(0, 82)) +
    labs(x = "Day", y = "Wild meat plates sold (#)") +
    theme_maquis() +
    theme(strip.text = element_text(size = 7),
          axis.text.x = element_text(size = 5.5, angle = 45, hjust = 1),
          axis.text.y = element_text(size = 6),
          panel.spacing = unit(0.5, "lines"))
  save_fig(p, stem, width = "double", height = 1.15 * nrow_panels + 0.4)
}

n_t <- length(unique(d$maquis_id[d$treat == 1]))
n_c <- length(unique(d$maquis_id[d$treat == 0]))
by_maquis(1, col_treatment, "sales_by_maquis_treatment", ceiling(n_t / 6))
by_maquis(0, col_control,   "sales_by_maquis_control",   ceiling(n_c / 6))
