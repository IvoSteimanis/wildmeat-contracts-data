# tbl_winsor_robustness.R  (2026-10-21; PAP-only since 2026-12-10)
# SI table: the Figure 2 outcomes in the main specification (unwinsorized, as in the PAP) and in the
# pre-registered sensitivity check, winsorized at the 5th/95th percentile over all restaurant-days.
# Same model in both columns (04_export_estimates_for_R.do, sections 1 and 1c); only the winsorizing
# differs. The 1/99 column (the main specification 19 Oct - 9 Dec 2026, not pre-registered) was dropped
# on 2026-12-10 (IS: PAP only; decisions.md).
# Inputs: results/estimates/phase_effects.csv (main), results/estimates/phase_effects_w595.csv (04, section 1c)
# Output: results/tables/winsor_robustness.tex
if (!exists("maquis_analysis_root")) source("theme_maquis.R")
ROOT <- maquis_analysis_root()

rd <- function(f) read.csv(f, stringsAsFactors = FALSE)
cols <- list(main = rd(file.path(ROOT, "results", "estimates", "phase_effects.csv")),
             w595 = rd(file.path(ROOT, "results", "estimates", "phase_effects_w595.csv")))

outcomes <- c("Wild-meat dishes/day" = "Wild meat dishes per day",
              "Non-wild meat dishes/day" = "Non-wild meat dishes per day",
              "Sales share (pp)" = "Wild meat share of dishes (pp)",
              "Daily profit (EUR)" = "Daily profit (EUR)")
r1 <- function(x) sign(x) * floor(abs(x) * 10 + 0.5) / 10      # half away from zero, as Stata
f1 <- function(x) { v <- r1(x); v[v == 0] <- 0; formatC(v, format = "f", digits = 1) }   # no "-0.0"
cell <- function(d, o, ph) {
  r <- d[d$outcome == o & d$phase == ph, ]
  stopifnot(nrow(r) == 1)                                        # exact match, no partial lookup
  c(f1(r$estimate), sprintf("[%s, %s]", f1(r$conf_low), f1(r$conf_high)))
}

lines <- c("\\begin{tabular}{llcc}", "\\toprule",
           " & & Unwinsorized & Winsorized 5/95 \\\\",
           " & & (main, as PAP) & (PAP sensitivity) \\\\", "\\midrule")
for (o in names(outcomes)) {
  for (ph in c("Contract", "Follow-up")) {
    cs <- lapply(cols, cell, o = o, ph = ph)
    lab <- if (ph == "Contract") outcomes[[o]] else ""
    lines <- c(lines,
      sprintf("%s & %s & %s & %s \\\\", lab, PERIOD_LAB[[as.character(period_code(ph))]], cs$main[1], cs$w595[1]),
      sprintf(" & & %s & %s \\\\", cs$main[2], cs$w595[2]))
  }
  if (o != tail(names(outcomes), 1)) lines <- c(lines, "\\addlinespace")
}
n <- unique(c(cols$main$n_obs, cols$w595$n_obs))
stopifnot(length(n) == 1)                                        # same sample in both columns
lines <- c(lines, "\\bottomrule", "\\end{tabular}")
out <- file.path(ROOT, "results", "tables", "winsor_robustness.tex")
writeLines(lines, out)
cat("Saved", out, "| n_obs:", n, "\n")
