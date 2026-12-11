# tbl_price_premium.R (2026-10-23)
# Wild meat dish price premium over farmed meat and fish dishes, overall and by species group (SI table).
# Same sample filters as fig_price_stability_SI.R / _dev/number_register_price_stats.R: estimation-sample maquis,
# baseline + contract + post-contract accounting days, positive price per dish. Wild meat = main definition
# (is_bushmeat == 1; snails and frogs are not wild meat). Benchmark = farmed meat (category 1) and fish (category 4)
# dishes, excluding snail/frog lines; drinks, "other" and unknown meat are excluded.
# Premium is within restaurant: for each maquis, its mean price of a wild meat (species) dish divided by its mean
# price of a farmed meat or fish dish, minus 1; averaged across maquis that sell both. Prices are means over
# dish lines (one line = one dish on one day's sheet), not weighted by number sold.
# Species groups come from the dish name (local regex; only counts and aggregates are written or printed).
# Writes results/estimates/price_premium.csv and results/tables/price_premium.tex.
suppressMessages({library(haven); library(dplyr)})
if (!exists("maquis_analysis_root")) source("theme_maquis.R")
root <- maquis_analysis_root()
eur <- 655.957

sales <- read_dta(file.path(root, "processed/daily_raw_sales.dta"),
                  col_select = c(maquis_id, day_id, dish_name, dish_category, dish_category_other,
                                 price_per_dish, is_bushmeat, is_snail_frog))
daily <- read_dta(file.path(root, "processed/daily_raw_summary.dta")) %>% select(day_id, sales_date)
est <- read_dta(file.path(root, "processed/fieldexperiment_daily.dta")) %>% distinct(maquis_id, has_baseline)

d <- sales %>% left_join(daily, by = "day_id") %>%
  inner_join(est %>% filter(has_baseline == 1) %>% select(maquis_id), by = "maquis_id") %>%
  filter(!is.na(price_per_dish), price_per_dish > 0,
         sales_date >= as.Date("2025-05-12"), sales_date <= as.Date("2025-07-06")) %>%
  mutate(maquis_id = as.numeric(maquis_id), cat = as.numeric(dish_category),
         wild = as.numeric(is_bushmeat) == 1,
         bench = !wild & is_snail_frog == 0 & cat %in% c(1, 4),
         txt = tolower(paste(dish_name, dish_category_other)))

# species groups, first match wins (order matters: "porc-epic" before "porc")
groups <- list(
  "Grasscutter (agouti)"     = "agouti|agouty|aulacode",
  "Duikers and antelopes"    = "biche|c[eé]phalophe|antilope",
  "Rat"                      = "\\brats?\\b",
  # pooled: each sold by 2-3 maquis only (IS 2026-10-23)
  "Porcupine, pangolin and hedgehog" = "porc.?[eé]pic|pangolin|h[eé]risson",
  "Monkey"                   = "singe")
d$species <- NA_character_
for (g in names(groups)) {
  hit <- d$wild & is.na(d$species) & grepl(groups[[g]], d$txt, perl = TRUE)
  d$species[hit] <- g
}
d$species[d$wild & is.na(d$species)] <- "Species not named"
d <- d %>% select(-dish_name, -dish_category_other, -txt)

bench_m <- d %>% filter(bench) %>% group_by(maquis_id) %>% summarise(pb = mean(price_per_dish), .groups = "drop")

row_stats <- function(x, label) {
  m <- x %>% group_by(maquis_id) %>% summarise(pw = mean(price_per_dish), .groups = "drop") %>%
    inner_join(bench_m, by = "maquis_id") %>% mutate(prem = pw / pb - 1)
  data.frame(group = label, n_lines = nrow(x), n_maquis_selling = n_distinct(x$maquis_id),
             mean_price_eur = mean(x$price_per_dish) / eur,
             n_maquis_premium = nrow(m),
             premium_mean = mean(m$prem), premium_median = median(m$prem),
             premium_ci_lo = if (nrow(m) > 1) mean(m$prem) - qt(.975, nrow(m) - 1) * sd(m$prem) / sqrt(nrow(m)) else NA,
             premium_ci_hi = if (nrow(m) > 1) mean(m$prem) + qt(.975, nrow(m) - 1) * sd(m$prem) / sqrt(nrow(m)) else NA)
}
bench_row <- function(x, label) data.frame(group = label, n_lines = nrow(x), n_maquis_selling = n_distinct(x$maquis_id),
                                          mean_price_eur = mean(x$price_per_dish) / eur, n_maquis_premium = NA,
                                          premium_mean = NA, premium_median = NA, premium_ci_lo = NA, premium_ci_hi = NA)
w <- d %>% filter(wild)
out <- bind_rows(
  row_stats(w, "All wild meat"),
  bind_rows(lapply(c(names(groups), "Species not named"), function(g) {
    x <- w %>% filter(species == g); if (nrow(x)) row_stats(x, g) else NULL })),
  bench_row(d %>% filter(bench), "Farmed meat and fish (benchmark)"),
  bench_row(d %>% filter(bench, cat == 1), "  Farmed meat"),
  bench_row(d %>% filter(bench, cat == 4), "  Fish"))
dir.create(file.path(root, "results/estimates"), showWarnings = FALSE, recursive = TRUE)
write.csv(out, file.path(root, "results/estimates/price_premium.csv"), row.names = FALSE)
print(out, digits = 3)

# LaTeX table (rounding half away from zero, as Stata)
rnd <- function(x, k) sign(x) * floor(abs(x) * 10^k + 0.5) / 10^k
fx <- function(x, k) ifelse(is.na(x), "", formatC(rnd(x, k), format = "f", digits = k, big.mark = ","))
pc <- function(x) ifelse(is.na(x), "", sub("^-", "$-$", formatC(rnd(100 * x, 0), format = "d", flag = "+")))
L <- c("\\begin{tabular}{lrrrcc}", "\\toprule",
       " & Dish & Restaurants & Mean price & \\multicolumn{2}{c}{Premium over farmed meat and fish (\\%)} \\\\",
       "\\cmidrule(lr){5-6}",
       " & lines & & (EUR) & Mean [95\\% CI] & Median \\\\", "\\midrule")
for (i in seq_len(nrow(out))) {
  r <- out[i, ]
  lab <- sub("^  ", "\\\\quad ", r$group)
  if (r$group == "Farmed meat and fish (benchmark)") L <- c(L, "\\addlinespace")
  prem <- if (is.na(r$premium_mean)) "" else sprintf("%s [%s, %s]", pc(r$premium_mean), pc(r$premium_ci_lo), pc(r$premium_ci_hi))
  L <- c(L, sprintf("%s & %s & %d & %s & %s & %s \\\\", lab, formatC(r$n_lines, format = "d", big.mark = ","),
                    as.integer(r$n_maquis_selling), fx(r$mean_price_eur, 2), prem, pc(r$premium_median)))
}
L <- c(L, "\\bottomrule", "\\end{tabular}")
dir.create(file.path(root, "results/tables"), showWarnings = FALSE, recursive = TRUE)
writeLines(L, file.path(root, "results/tables/price_premium.tex"))
