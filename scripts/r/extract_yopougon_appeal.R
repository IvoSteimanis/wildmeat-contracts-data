# extract_yopougon_appeal.R (2026-12-10)
# Extract for the public replication package (IS decision 2026-12-10): the nine wild-meat appeal items
# (factual_belief_bushmeat1-9, 1-5 scale) for the 2024 consumer-survey respondents in Yopougon
# (area_id == 1 and country_id == 1; area_id repeats in Liberia), i.e. the rows tbl_yopougon_appeal.R used.
# No identifiers and no location variables are kept. Reads the restricted raw file; run by the authors only.
# Writes data_consumer/yopougon_appeal_2024.dta and prints the row count only.
suppressMessages({library(haven); library(dplyr)})
if (!exists("maquis_analysis_root")) source("theme_maquis.R")
root <- maquis_analysis_root()
f <- file.path(root, "../../../01_data_raw/civ/consumer_survey_2024/consumers_wide.dta")
items <- paste0("factual_belief_bushmeat", 1:9)
d <- read_dta(f, col_select = all_of(c("area_id", "country_id", items))) %>%
  filter(as.numeric(area_id) == 1, as.numeric(country_id) == 1) %>%
  select(all_of(items))
write_dta(d, file.path(root, "data_consumer", "yopougon_appeal_2024.dta"))
cat("yopougon_appeal_2024.dta rows:", nrow(d), "\n")
