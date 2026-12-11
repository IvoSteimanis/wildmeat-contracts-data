# fig_wta_bins.R -- SI Figure S1. Baseline willingness-to-accept distributions.
# Two panels: (a) WTA to stop selling wild meat under a weekly contract,
# (b) WTA to display the information poster (one-time payment). Percentages
# among wild meat vendors (bushmeat_maquis == 1). Reads the anonymised survey
# twin (no PII).
#
# REBUILT 2026-08-03 to the design system in theme_maquis.R. Four defects fixed:
#
#   1. The x-axis tick labels collided into "0%10%20%30%40%". The cause was not
#      the tick count but the panel width: verbose category labels ("15,000
#      CFA-25,000 CFA") consumed most of the panel, leaving the axis too narrow
#      for five labels. Compacting the categories fixed the axis.
#   2. Bar labels were percentages printed without a percent sign, so "37" next
#      to a bar read as a count of restaurants. They now carry the sign.
#   3. No panel headers, only bare "a"/"b" tags, so the figure did not match the
#      other seven.
#   4. No EUR reference on a CFA axis, which every other money panel now carries.
#
# The bin holding the price actually used in the intervention (50,000 CFA/week)
# is highlighted, so this figure connects to the demand curve in Figure 5.

if (!exists("theme_maquis")) source("theme_maquis.R")
suppressPackageStartupMessages(library(haven))

svy <- as.data.frame(read_dta(file.path(maquis_analysis_root(),
                    "processed", "2025_field_study_surveys_anon.dta")))
svy <- svy[svy$bushmeat_maquis == 1, ]

# Compact the Stata value labels. "15,000 CFA-25,000 CFA" -> "15-25k",
# "Less than 5,000 CFA" -> "<5k", "More than 30,000 CFA" -> ">30k", and the
# refusal category to a short phrase. Falls back to the original string if a
# label does not match, so an unexpected level is visible rather than silently
# mangled.
compact_bin <- function(x) {
  k <- function(s) sub(",000", "", s)
  out <- x
  out <- sub("^[Nn]ot (interested in displaying the poster at any price|at any price)$",
             "Not at any price", out)
  out <- sub("^(Less than|<)\\s*([0-9,]+) CFA$", "<\\2k", out)
  out <- sub("^(More than|>)\\s*([0-9,]+) CFA$", ">\\2k", out)
  out <- sub("^([0-9,]+) CFA\\s*-\\s*([0-9,]+) CFA$", "\\1-\\2k", out)
  out <- sub("^([0-9,]+)\\s*-\\s*([0-9,]+) CFA$", "\\1-\\2k", out)
  # The poster bins are written as "10,001 - 15,000 CFA", so the lower edge ends
  # in ",001" rather than ",000" and survived a ",000"-only strip as "10,001-15k".
  out <- gsub(",000", "", out)
  gsub(",001", "", out)
}

# Percentage distribution of a labelled WTA variable (drop missing), returned
# with the bins ordered so the smallest amount sits at the TOP under coord_flip.
wta_pct <- function(v) {
  f <- droplevels(as_factor(v))
  f <- f[!is.na(f)]
  tab <- as.data.frame(table(f), stringsAsFactors = FALSE)
  names(tab) <- c("bin", "n")
  tab$pct <- 100 * tab$n / sum(tab$n)
  tab$lab <- compact_bin(tab$bin)
  tab$lab <- factor(tab$lab, levels = rev(compact_bin(levels(f))))
  tab
}

wta_panel <- function(v, ytitle, title, highlight = NULL) {
  d <- wta_pct(v)
  # `&` is not short-circuiting in R, so the NULL case must be branched, not
  # guarded: `!is.null(x) & grepl(x, ...)` still evaluates grepl and errors.
  d$focal <- if (is.null(highlight)) rep(FALSE, nrow(d))
             else grepl(highlight, as.character(d$lab))
  ggplot(d, aes(x = lab, y = pct, fill = focal)) +
    geom_col(width = 0.72, show.legend = FALSE) +
    geom_text(aes(label = fmt_pct(pct)), hjust = -0.18,
              size = SZ_ANNOT, colour = "grey15") +
    scale_fill_manual(values = c(`FALSE` = "grey70", `TRUE` = col_donor_accent)) +
    coord_flip(clip = "off") +
    scale_y_continuous(expand = expansion(mult = c(0, 0.22)),
                       breaks = seq(0, 40, 20),
                       labels = function(x) paste0(x, "%")) +
    labs(x = ytitle, y = "Share of vendors", title = title) +
    theme_maquis() +
    theme(panel.grid.major.y = element_blank(),
          axis.title.y = element_text(size = 8.5))
}

# 50,000 CFA/week was the contract price actually offered, so it falls in the
# 45-55k bin. Highlighting it ties this distribution to the realised take-up.
pA <- wta_panel(svy$wta_stop_bushmeat,
                "Weekly amount to stop selling (1,000 CFA)",
                panel_title("a", "WTA to stop selling wild meat",
                            "Most vendors want more than the\ncontract price to stop selling"),
                highlight = "^45-55")
pB <- wta_panel(svy$wta_poster,
                "One-time amount to display poster (1,000 CFA)",
                panel_title("b", "WTA to display the poster",
                            "A third would not display the\nposter at any price"))

p <- pA + pB + patchwork::plot_layout(ncol = 2)

# EUR reference, as on every other money panel. The CFA is pegged, so this is a
# fixed rescale rather than an exchange-rate assumption.
p <- p + patchwork::plot_annotation(
  caption = sprintf("Amounts in thousands of CFA. 1,000 CFA = %s at the fixed peg of 1 EUR = %s CFA.",
                    eur_lab(cfa_to_eur(1000), 2), format(CFA_PER_EUR, big.mark = ",")),
  theme = theme(plot.caption = element_text(size = PT_MIN, colour = "grey45",
                                            hjust = 0)))

save_fig(p, "wta_bins", width = "double", height = 3.3)
