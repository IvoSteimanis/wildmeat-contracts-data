# tbl_pap_robustness.R  (2026-10-21)
# SI tables for the robustness checks committed in the PAP, Figure 1 outcomes:
#   pap_robustness.tex     main model, baseline controls, restaurant fixed effects, panel Tobit,
#                          and (2026-12-07) the model with the baseline-mean covariate, the main
#                          specification until the switch to the pre-registered model
#   spatial_spillover.tex  H4: poster restaurants' change by proximity to compensated restaurants
# Inputs: results/estimates/pap_robustness.csv, spatial_spillover.csv
#         (scripts/02_robustness_pap_checks.do)
if (!exists("maquis_analysis_root")) source("theme_maquis.R")
ROOT <- maquis_analysis_root()
EST <- file.path(ROOT, "results", "estimates")
TAB <- file.path(ROOT, "results", "tables")

r1 <- function(x) sign(x) * floor(abs(x) * 10 + 0.5) / 10       # half away from zero, as Stata
f1 <- function(x) { v <- r1(x); v[v == 0] <- 0; formatC(v, format = "f", digits = 1) }   # no "-0.0"
pick <- function(d, ...) {
  k <- list(...); s <- rep(TRUE, nrow(d))
  for (n in names(k)) s <- s & d[[n]] == k[[n]]
  stopifnot(sum(s) <= 1)                                          # exact match only
  d[s, ]
}
est <- function(r) if (nrow(r) == 0) "" else f1(r$estimate)
ci  <- function(r) if (nrow(r) == 0) "" else sprintf("[%s, %s]", f1(r$conf_low), f1(r$conf_high))
row <- function(cells) paste0(paste(cells, collapse = " & "), " \\\\")

# --- PAP robustness ---
d <- read.csv(file.path(EST, "pap_robustness.csv"), stringsAsFactors = FALSE)
outcomes <- c("Wild-meat dishes/day" = "Wild meat dishes per day",
              "Non-wild meat dishes/day" = "Non-wild meat dishes per day",
              "Dish share (pp)" = "Wild meat share of dishes (pp)",
              "Daily profit (EUR)" = "Daily profit (EUR)")
specs <- c("main", "controls", "fe", "tobit", "premean")
L <- c("\\begin{tabular}{llccccc}", "\\toprule",
       row(c("", "", "(1)", "(2)", "(3)", "(4)", "(5)")),
       row(c("", "", "Main model", "Baseline controls", "Restaurant fixed effects", "Panel Tobit", "Baseline-mean control")),
       "\\midrule")
for (o in names(outcomes)) {
  for (ph in c("Contract", "Follow-up")) {
    rs <- lapply(specs, function(s) pick(d, outcome = o, spec = s, phase = ph))
    L <- c(L, row(c(if (ph == "Contract") outcomes[[o]] else "", PERIOD_LAB[[as.character(period_code(ph))]], sapply(rs, est))),
              row(c("", "", sapply(rs, ci))))
  }
  if (o != tail(names(outcomes), 1)) L <- c(L, "\\addlinespace")
}
u <- function(v, s) paste(unique(d[[v]][d$spec == s]), collapse = "/")
L <- c(L, "\\midrule",
       row(c("Restaurant-days", "", sapply(specs, function(s) u("n_obs", s)))),
       row(c("Restaurants", "", sapply(specs, function(s) u("n_clust", s)))),
       "\\bottomrule", "\\end{tabular}")
writeLines(L, file.path(TAB, "pap_robustness.tex"))
cat("Saved pap_robustness.tex\n")

# --- H4 spatial spillover ---
s <- read.csv(file.path(EST, "spatial_spillover.csv"), stringsAsFactors = FALSE)
# distance enters as proximity (km closer), so that a positive coefficient means more wild meat
# sales close to compensated restaurants, the direction of the pre-registered hypothesis (IS 22 Oct)
fl <- s$measure == "min_dist_treated"
s[fl, c("estimate", "conf_low", "conf_high")] <- -s[fl, c("estimate", "conf_high", "conf_low")]
# reported per 100 m (IS 22 Oct): the median distance is about 0.2 km and 1 km is near the maximum,
# so a per-km coefficient describes a move across almost the whole sample. Linear rescaling only;
# p-values unchanged. The distribution is exported for the table note.
s[fl, c("estimate", "conf_low", "conf_high")] <- s[fl, c("estimate", "conf_low", "conf_high")] / 10
dd <- haven::read_dta(file.path(ROOT, "processed", "control_distances.dta"))$min_dist_treated
dd <- dd[!is.na(dd)]
write.csv(data.frame(n = length(dd), mean_km = mean(dd), sd_km = sd(dd), min_km = min(dd),
                     p25_km = unname(quantile(dd, .25)), median_km = median(dd),
                     p75_km = unname(quantile(dd, .75)), max_km = max(dd), n_over_1km = sum(dd > 1)),
          file.path(EST, "spatial_distance_distribution.csv"), row.names = FALSE)
meas <- c(min_dist_treated = "Proximity: per 100 m closer to the nearest compensated restaurant",
          n_treated_1km = "Per additional compensated restaurant within 1 km")
S <- c("\\begin{tabular}{llcc}", "\\toprule",
       row(c("Proximity measure", "Interaction with", "Wild meat dishes per day", "Wild meat share of dishes (pp)")),
       "\\midrule")
for (m in names(meas)) {
  for (ph in c("Contract", "Follow-up")) {
    a <- pick(s, outcome = "Wild-meat dishes/day", measure = m, phase = ph)
    b <- pick(s, outcome = "Dish share (pp)", measure = m, phase = ph)
    S <- c(S, row(c(if (ph == "Contract") meas[[m]] else "", PERIOD_LAB[[as.character(period_code(ph))]], est(a), est(b))),
              row(c("", "", ci(a), ci(b))))
  }
  if (m != tail(names(meas), 1)) S <- c(S, "\\addlinespace")
}
S <- c(S, "\\midrule",
       row(c("Restaurant-days", "", unique(s$n_obs)[1], unique(s$n_obs)[1])),
       row(c("Poster restaurants", "", unique(s$n_clust)[1], unique(s$n_clust)[1])),
       "\\bottomrule", "\\end{tabular}")
writeLines(S, file.path(TAB, "spatial_spillover.tex"))
cat("Saved spatial_spillover.tex\n")

# --- H4 before-after, restaurant fixed effects (02_robustness_spillover_h4.do) ---
h <- read.csv(file.path(EST, "spillover_h4_fe.csv"), stringsAsFactors = FALSE)
H <- c("\\begin{tabular}{lcc}", "\\toprule",
       row(c("Change relative to the pre-contract period", "Wild meat dishes per day", "Wild meat share of dishes (pp)")),
       "\\midrule")
for (ph in c("Contract", "Follow-up")) {
  a <- pick(h, outcome = "Wild-meat dishes/day", phase = ph)
  b <- pick(h, outcome = "Dish share (pp)", phase = ph)
  H <- c(H, row(c(PERIOD_LAB_LONG[[as.character(period_code(ph))]], est(a), est(b))), row(c("", ci(a), ci(b))))
}
H <- c(H, "\\midrule",
       row(c("Restaurant-days", unique(h$n_obs)[1], unique(h$n_obs)[1])),
       row(c("Poster restaurants", unique(h$n_clust)[1], unique(h$n_clust)[1])),
       "\\bottomrule", "\\end{tabular}")
writeLines(H, file.path(TAB, "spillover_h4_fe.tex"))
cat("Saved spillover_h4_fe.tex\n")
