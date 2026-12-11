# tbl_openness_trajectory.R  (2026-10-22)
# SI table (exploratory): openness-to-change index at endline and at twelve months for the owners
# interviewed in both waves (balanced panel), by arm, and the gap between the arms.
# Input:  results/estimates/openness_trajectory.csv (arm means, `ci means`)
#         results/estimates/openness_gap.csv        (two-sample t-test per wave)
#         both written by scripts/02_analysis_openness_trajectory.do
# Output: results/tables/openness_trajectory.tex
if (!exists("maquis_analysis_root")) source("theme_maquis.R")
ROOT <- maquis_analysis_root()
m <- read.csv(file.path(ROOT, "results", "estimates", "openness_trajectory.csv"), stringsAsFactors = FALSE)
g <- read.csv(file.path(ROOT, "results", "estimates", "openness_gap.csv"), stringsAsFactors = FALSE)

rnd <- function(x, k) sign(x) * floor(abs(x) * 10^k + 0.5) / 10^k        # half away from zero, as Stata
fx <- function(x, k = 2) { v <- rnd(x, k); v[v == 0] <- 0; formatC(v, format = "f", digits = k) }
fp <- function(p) ifelse(p < 0.001, "< 0.001", fx(p, 2))
ci <- function(lo, hi) sprintf("[%s, %s]", fx(lo), fx(hi))
pick <- function(w, a) { r <- m[m$wave == w & m$arm == a, ]; stopifnot(nrow(r) == 1); r }
gap <- function(w) { r <- g[g$wave == w, ]; stopifnot(nrow(r) == 1); r }
row <- function(cells) paste0(paste(cells, collapse = " & "), " \\\\")

W <- c(Endline = "Endline survey (2025)", "12 months" = "One-year follow-up survey (2026)")
L <- c("\\begin{tabular}{lcccc}", "\\toprule",
       row(c("", "Poster + compensation", "Poster", "Difference", "p")), "\\midrule")
for (w in names(W)) {
  t <- pick(w, "Treatment"); c <- pick(w, "Control"); d <- gap(w)
  L <- c(L, row(c(W[[w]], fx(t$mean), fx(c$mean), fx(d$diff), fp(d$pvalue))),
            row(c("", ci(t$conf_low, t$conf_high), ci(c$conf_low, c$conf_high), ci(d$conf_low, d$conf_high), "")))
}
stopifnot(length(unique(m$n[m$arm == "Treatment"])) == 1, length(unique(m$n[m$arm == "Control"])) == 1,
          all(g$n == unique(m$n[m$arm == "Treatment"]) + unique(m$n[m$arm == "Control"])))  # same owners in both waves
L <- c(L, "\\addlinespace",
       row(c("Owners", unique(m$n[m$arm == "Treatment"]), unique(m$n[m$arm == "Control"]), unique(g$n), "")),
       "\\bottomrule", "\\end{tabular}")
writeLines(L, file.path(ROOT, "results", "tables", "openness_trajectory.tex"))
cat("Saved openness_trajectory.tex\n")
