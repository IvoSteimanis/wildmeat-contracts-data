# tbl_followup_change.R  (2026-10-22)
# SI table (exploratory): wild meat sales at twelve months compared with before the intervention.
# Panel A: self-reported change since March 2025; panel B: within-restaurant change from the 2025
# baseline survey to the 12-month survey (owners who stopped selling set to 0).
# Input:  results/estimates/followup_change.csv (scripts/02_analysis_followup_change.do)
# Output: results/tables/followup_change.tex
if (!exists("maquis_analysis_root")) source("theme_maquis.R")
ROOT <- maquis_analysis_root()
d <- read.csv(file.path(ROOT, "results", "estimates", "followup_change.csv"), stringsAsFactors = FALSE)

rnd <- function(x, k) sign(x) * floor(abs(x) * 10^k + 0.5) / 10^k        # half away from zero, as Stata
fx <- function(x, k = 1) { v <- rnd(x, k); v[v == 0] <- 0; formatC(v, format = "f", digits = k) }
fp <- function(p) ifelse(p < 0.001, "< 0.001", fx(p, 2))
pick <- function(b, o, g) {
  r <- d[d$block == b & d$outcome == o & d$group == g, ]
  stopifnot(nrow(r) == 1)                                                 # exact match only
  r
}
G <- c("Poster+compensation", "Poster", "Non-participant")
row <- function(cells) paste0(paste(cells, collapse = " & "), " \\\\")

L <- c("\\begin{tabular}{lcccc}", "\\toprule",
       row(c("", "Poster + compensation", "Poster", "Non-participants", "Difference (p)")),
       "\\midrule",
       "\\multicolumn{5}{l}{\\textit{A. Wild meat handled now compared with before the project (share of owners, \\%)}} \\\\")
tr <- c(less_or_stopped = "Less or stopped", stopped_tr = "Stopped completely", same = "About the same", more = "More")
for (o in names(tr)) {
  rs <- lapply(G, function(g) pick("trend", o, g))
  L <- c(L, row(c(tr[[o]], sapply(rs, function(r) fx(100 * r$mean_fu, 0)),
                  sprintf("%s (%s)", fx(100 * rs[[1]]$diff_tc, 0), fp(rs[[1]]$p_diff_tc)))))
}
L <- c(L, row(c("Owners", sapply(G, function(g) pick("trend", "same", g)$n), "")), "\\addlinespace",
       "\\multicolumn{5}{l}{\\textit{B. Change from the baseline survey to the one-year follow-up survey (owners who stopped = 0)}} \\\\")
ch <- c(share_bushmeat1 = "Dishes out of 10 with wild meat", share_bushmeat2 = "Share of profit from wild meat (1--6)",
        importance_bushmeat = "Dependence on wild meat (0--10)")
for (o in names(ch)) {
  rs <- lapply(G, function(g) pick("change_all", o, g))
  L <- c(L, row(c(ch[[o]], sapply(rs, function(r) sprintf("%s $\\rightarrow$ %s", fx(r$mean_base), fx(r$mean_fu))),
                  sprintf("%s (%s)", fx(rs[[1]]$diff_tc), fp(rs[[1]]$p_diff_tc)))),
            row(c("\\quad change (p)", sapply(rs, function(r) sprintf("%s (%s)", fx(r$change), fp(r$p_change))), "")))
}
L <- c(L, row(c("Owners", sapply(G, function(g) pick("change_all", "share_bushmeat1", g)$n), "")),
       "\\bottomrule", "\\end{tabular}")
writeLines(L, file.path(ROOT, "results", "tables", "followup_change.tex"))
cat("Saved followup_change.tex\n")
