# tbl_definition_robustness.R  (2026-12-09, audit 2026-12-08 B6; decisions.md 2026-12-09)
# SI table: the main outcomes with snail and frog dishes excluded from wild meat (main
# definition) and counted as wild meat (BUSHMEAT_DEF = "contract"). Same model in both columns
# (04_export_estimates_for_R.do, section 1); only the wild meat definition in 01_5 differs.
# Inputs: results/estimates/phase_effects.csv (main),
#         results/compare/phase_effects_rob_defD.csv (scripts/_dev/run_spec_robustness.do)
# Output: results/tables/definition_robustness.tex
if (!exists("maquis_analysis_root")) source("theme_maquis.R")
ROOT <- maquis_analysis_root()

rd <- function(f) read.csv(f, stringsAsFactors = FALSE)
f_main <- file.path(ROOT, "results", "estimates", "phase_effects.csv")
f_defD <- file.path(ROOT, "results", "compare", "phase_effects_rob_defD.csv")
# the variant must be at least as new as the main estimates, or it was run on an older pipeline
stopifnot(file.mtime(f_defD) >= file.mtime(f_main) - 3600 * 6)
cols <- list(main = rd(f_main), defD = rd(f_defD))

outcomes <- c("Any wild-meat sale (pp)" = "Any wild meat sale (pp)",
              "Wild-meat dishes/day" = "Wild meat dishes per day",
              "Sales share (pp)" = "Wild meat share of dishes (pp)",
              "Revenue share (pp)" = "Wild meat share of revenue (pp)")
r1 <- function(x) sign(x) * floor(abs(x) * 10 + 0.5) / 10      # half away from zero, as Stata
f1 <- function(x) { v <- r1(x); v[v == 0] <- 0; formatC(v, format = "f", digits = 1) }
cell <- function(d, o, ph) {
  r <- d[d$outcome == o & d$phase == ph, ]
  stopifnot(nrow(r) == 1)                                        # exact match, no partial lookup
  c(f1(r$estimate), sprintf("[%s, %s]", f1(r$conf_low), f1(r$conf_high)))
}

lines <- c("\\begin{tabular}{llcc}", "\\toprule",
           " & & Snails and frogs & Snails and frogs \\\\",
           " & & excluded (main) & counted as wild meat \\\\", "\\midrule")
for (o in names(outcomes)) {
  for (ph in c("Contract", "Follow-up")) {
    cs <- lapply(cols, cell, o = o, ph = ph)
    lab <- if (ph == "Contract") outcomes[[o]] else ""
    lines <- c(lines,
      sprintf("%s & %s & %s & %s \\\\", lab, PERIOD_LAB[[as.character(period_code(ph))]], cs$main[1], cs$defD[1]),
      sprintf(" & & %s & %s \\\\", cs$main[2], cs$defD[2]))
  }
  if (o != tail(names(outcomes), 1)) lines <- c(lines, "\\addlinespace")
}
n <- unique(c(cols$main$n_obs, cols$defD$n_obs))
lines <- c(lines, "\\bottomrule", "\\end{tabular}")
out <- file.path(ROOT, "results", "tables", "definition_robustness.tex")
writeLines(lines, out)
cat("Saved", out, "| n_obs:", paste(n, collapse = "/"), "\n")
