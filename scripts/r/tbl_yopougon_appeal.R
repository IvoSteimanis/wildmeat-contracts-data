# tbl_yopougon_appeal.R (2026-10-23)
# SI table: agreement with nine statements on the appeal of wild meat among 2024 consumer-survey respondents in
# Yopougon (area_id == 1 AND country_id == 1; area_id repeats in Liberia). Items factual_belief_bushmeat1-9, 1-5
# scale, 5 = strongly agree (IS 2026-10-23); "agree" = 4 or 5, shares over respondents answering the item.
# Input: the cleaned wide file the drivers paper reads (01_prep_consumer_2024.do), item columns and location ids only.
# Writes results/estimates/yopougon_appeal.csv and results/tables/yopougon_appeal.tex (aggregates only).
suppressMessages({library(haven); library(dplyr)})
if (!exists("maquis_analysis_root")) source("theme_maquis.R")
root <- maquis_analysis_root()
# 2026-12-10: reads the extract written by extract_yopougon_appeal.R (the same rows and items it read from the
# raw consumer survey before, without identifiers), so the public replication package reproduces this table.
f <- file.path(root, "data_consumer", "yopougon_appeal_2024.dta")
items <- paste0("factual_belief_bushmeat", 1:9)
labs <- c("Wild meat has a special flavour that you cannot find in farm meats",
          "Eating wild meat is better for your health than eating farm meats",
          "Eating wild meat makes you feel strong and healthy",
          "Wild meat is more natural than farm meats",
          "The natural habitat of wild animals ensures a higher quality of meat",
          "Eating wild meat shows you have a good position in your community",
          "Serving wild meat shows that you respect your guests",
          "Your ancestors ate wild meat, so you do too",
          "Eating wild meat is part of who you are")
d <- read_dta(f, col_select = all_of(items))
out <- bind_rows(lapply(seq_along(items), function(i) {
  y <- as.numeric(d[[items[i]]]); y <- y[!is.na(y)]
  data.frame(item = items[i], statement = labs[i], n_answered = length(y), mean = mean(y), share_agree = mean(y >= 4))
}))
out$n_respondents <- nrow(d)
write.csv(out, file.path(root, "results/estimates/yopougon_appeal.csv"), row.names = FALSE)

rnd <- function(x, k) sign(x) * floor(abs(x) * 10^k + 0.5) / 10^k
o <- out[order(-out$share_agree), ]
L <- c("\\begin{tabular}{lccc}", "\\toprule",
       "Statement & Answered & Mean (1--5) & Agree (\\%) \\\\", "\\midrule")
for (i in seq_len(nrow(o)))
  L <- c(L, sprintf("%s & %d & %s & %d \\\\", o$statement[i], o$n_answered[i],
                    formatC(rnd(o$mean[i], 2), format = "f", digits = 2), as.integer(rnd(100 * o$share_agree[i], 0))))
L <- c(L, "\\bottomrule", "\\end{tabular}")
writeLines(L, file.path(root, "results/tables/yopougon_appeal.tex"))
print(o[, c("statement", "n_answered", "mean", "share_agree")], digits = 3)
