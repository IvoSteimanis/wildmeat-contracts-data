# extract_yopougon_consumers.R (2026-12-10, IS: "add the 18% data source to the replication package")
# ONE-OFF, NOT PART OF THE REPLICATION RUN. Documents how data_consumer/yopougon_consumers_2024.dta was made.
# Source: the de-identified analysis file of the companion consumer-survey paper (2024 survey along a forest-city
# gradient in Cote d'Ivoire), which is not part of this package because that paper is unpublished.
# The extract keeps only what est_yopougon_consumption.R needs: Yopougon respondents (area_id == 1 AND
# country_id == 1; area_id repeats across countries) and two columns, site_id (sampling site code) and
# any_bushmeat (ate any wild meat species in the past 30 days, 0/1). No names, phone numbers, GPS or free text.
suppressMessages({library(haven); library(dplyr)})
if (!exists("maquis_analysis_root")) source("theme_maquis.R")
root <- maquis_analysis_root()
src <- file.path(root, "../../drivers_consumption/data_processed/consumers_analysis.dta")
stopifnot(file.exists(src))
d <- read_dta(src, col_select = c(area_id, country_id, site_id, any_bushmeat)) %>%
  filter(as.numeric(area_id) == 1, as.numeric(country_id) == 1) %>%
  transmute(site_id = as.integer(site_id), any_bushmeat = as.integer(any_bushmeat))
stopifnot(nrow(d) == 153, sum(d$any_bushmeat) == 28, n_distinct(d$site_id) == 22, !anyNA(d))
attr(d$site_id, "label") <- "Sampling site (code), Yopougon, 2024 consumer survey"
attr(d$any_bushmeat, "label") <- "Ate any wild meat species in the past 30 days (1 = yes)"
out_dir <- file.path(root, "data_consumer")
dir.create(out_dir, showWarnings = FALSE)
write_dta(d, file.path(out_dir, "yopougon_consumers_2024.dta"))
message("Wrote ", nrow(d), " rows to data_consumer/yopougon_consumers_2024.dta")
