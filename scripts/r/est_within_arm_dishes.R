# est_within_arm_dishes.R (2026-12-10)
# Within-arm change in dishes per day relative to each restaurant's own pre-contract mean, by arm and period.
# Descriptive complement to the difference-in-differences estimate of non-wild meat dishes (main text, Figure 2 b):
# it shows how much of the between-arm difference is a rise among poster and compensation restaurants and how much a
# fall among poster restaurants. A within-arm change also contains any common change over time, so it is not a
# treatment effect. Unit: restaurant; for each restaurant, the mean of daily values in the period minus its mean over
# its pre-contract days; restaurants observed in both periods (main estimation sample, processed/fieldexperiment_daily.dta,
# unwinsorized analysis variables). 95% CI: t interval across restaurants.
# Main-text use (IS 10 Dec): poster and compensation restaurants, contract period, wild meat and non-wild meat dishes.
# Writes aggregates only to results/estimates/within_arm_dishes.csv.
suppressMessages({library(haven); library(dplyr)})
if (!exists("maquis_analysis_root")) source("theme_maquis.R")
root <- maquis_analysis_root()
d <- read_dta(file.path(root, "processed", "fieldexperiment_daily.dta"))
stopifnot(nrow(d) == 2087, n_distinct(d$maquis_id) == 54)

m <- d %>%
  mutate(arm = ifelse(treat == 1, "Poster and compensation", "Poster"),
         period = c("Pre-contract", "Contract", "Post-contract")[as.integer(phase_num)]) %>%
  group_by(maquis_id, arm, period) %>%
  summarise(wild = mean(total_bushmeat_sold_w, na.rm = TRUE),
            nonwild = mean(nonbushmeat_dishes_w, na.rm = TRUE),
            all = mean(summed_dishes_w, na.rm = TRUE), .groups = "drop")

pre <- m %>% filter(period == "Pre-contract") %>% select(maquis_id, wild0 = wild, nonwild0 = nonwild, all0 = all)
ch <- m %>% filter(period != "Pre-contract") %>% inner_join(pre, by = "maquis_id")

out <- do.call(rbind, lapply(split(ch, list(ch$arm, ch$period), drop = TRUE), function(x) {
  do.call(rbind, lapply(c("wild", "nonwild", "all"), function(v) {
    dlt <- x[[v]] - x[[paste0(v, "0")]]
    tt <- t.test(dlt)
    data.frame(arm = x$arm[1], period = x$period[1], outcome = v, n_restaurants = length(dlt),
               mean_pre = mean(x[[paste0(v, "0")]]), mean_change = mean(dlt),
               ci_lo = tt$conf.int[1], ci_hi = tt$conf.int[2], median_change = median(dlt))
  }))
}))
# share of the lost wild meat dishes replaced by non-wild meat dishes (ratio of mean changes)
pc <- out[out$arm == "Poster and compensation", ]
rep_share <- do.call(rbind, lapply(split(pc, pc$period), function(x) {
  data.frame(arm = "Poster and compensation", period = x$period[1], outcome = "replaced_share",
             n_restaurants = x$n_restaurants[x$outcome == "nonwild"],
             mean_change = -x$mean_change[x$outcome == "nonwild"] / x$mean_change[x$outcome == "wild"])
}))
out <- bind_rows(out, rep_share)
rownames(out) <- NULL
dir.create(file.path(root, "results/estimates"), showWarnings = FALSE, recursive = TRUE)
write.csv(out, file.path(root, "results/estimates/within_arm_dishes.csv"), row.names = FALSE)
print(out %>% mutate(across(where(is.numeric), ~ round(.x, 2))))
