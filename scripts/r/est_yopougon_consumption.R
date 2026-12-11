# est_yopougon_consumption.R (2026-10-23; input repointed 2026-12-10)
# Share of 2024 consumer-survey respondents in Yopougon who ate any wild meat species in the past 30 days
# (any_bushmeat). Reads the Yopougon extract shipped with this package, data_consumer/yopougon_consumers_2024.dta
# (153 respondents, 22 sites; made once by extract_yopougon_consumers.R from the companion paper's de-identified
# file). Writes aggregates only to results/estimates/yopougon_consumption.csv.
suppressMessages({library(haven); library(dplyr)})
if (!exists("maquis_analysis_root")) source("theme_maquis.R")
root <- maquis_analysis_root()
d <- read_dta(file.path(root, "data_consumer", "yopougon_consumers_2024.dta"))
stopifnot(nrow(d) == 153)
k <- sum(d$any_bushmeat); n <- nrow(d)
ci <- binom.test(k, n)$conf.int
out <- data.frame(n = n, n_sites = n_distinct(d$site_id), n_ate_30d = k, share_ate_30d = k / n,
                  ci_lo_exact = ci[1], ci_hi_exact = ci[2])
dir.create(file.path(root, "results/estimates"), showWarnings = FALSE, recursive = TRUE)
write.csv(out, file.path(root, "results/estimates/yopougon_consumption.csv"), row.names = FALSE)
print(out)
