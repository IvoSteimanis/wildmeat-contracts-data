# fig_bushmeat_time.R -- SI Figure S3. Daily wild meat outcomes over the study
# period, treatment vs control. Six panels (A-F) of daily means. Ports the old
# Stata six-panel tsline (bushmeat_time_by_treat.png) to the Okabe-Ito style.
# Reads processed/fieldexperiment_daily.dta (maquis_id/date/treat/outcomes only;
# no identifier columns are touched).

if (!exists("theme_maquis")) source("theme_maquis.R")
suppressPackageStartupMessages(library(haven))

d <- as.data.frame(read_dta(file.path(maquis_analysis_root(),
                    "processed", "fieldexperiment_daily.dta")))
# Estimation sample only (2026-10-16): drop maquis without baseline days (279)
# so raw means describe the same 53 maquis as the model estimates.
d <- d[d$est_sample == 1, ]
# display labels follow the paper's arm names (2026-11-02)
d$arm <- factor(ifelse(d$treat == 1, "Poster + compensation", "Poster"),
                levels = c("Poster", "Poster + compensation"))

# Panel definitions: label (with A-F tag + units) and the daily value transform.
panels <- list(
  list(tag = "a  Any wild meat sale (%)",        v = function(x) x$sold_bushmeat_today * 100),
  list(tag = "b  Wild meat dishes per day",      v = function(x) x$total_bushmeat_sold_w),
  list(tag = "c  Wild meat share of dishes (%)", v = function(x) x$bushmeat_sales_share_w),
  list(tag = "d  Wild meat revenue (EUR)", v = function(x) x$total_bushmeat_revenue_w / CFA_PER_EUR),
  list(tag = "e  Wild meat revenue share (%)",   v = function(x) x$bushmeat_revenue_share_w),
  list(tag = "f  Daily profit (EUR)",      v = function(x) x$daily_profit_w / CFA_PER_EUR)
)

# Collapse to daily arm means for each panel, stack into one long frame.
long <- do.call(rbind, lapply(panels, function(p) {
  d$.y <- p$v(d)
  ag <- aggregate(.y ~ sales_date + arm, data = d[is.finite(d$.y), ], FUN = mean)
  ag$panel <- factor(p$tag, levels = vapply(panels, `[[`, "", "tag"))
  ag
}))

p <- ggplot(long, aes(x = sales_date, y = .y, colour = arm)) +
  geom_vline(xintercept = c(divider_contract, divider_endcont),
             linetype = "dashed", colour = "grey55", linewidth = 0.4) +
  geom_line(linewidth = 0.6) +
  facet_wrap(~panel, ncol = 2, scales = "free_y", strip.position = "top") +
  scale_colour_manual(values = c(Poster = col_control, `Poster + compensation` = col_treatment),
                      name = NULL) +
  scale_x_date(date_labels = "%d %b", date_breaks = "2 weeks") +
  scale_y_continuous(expand = expansion(mult = c(0.02, 0.08))) +
  labs(x = NULL, y = NULL) +
  theme_maquis() +
  theme(legend.position = "bottom",
        strip.text = element_text(size = 8, face = "bold", hjust = 0),
        axis.text.x = element_text(size = 7),
        panel.spacing.x = unit(1.1, "lines"),
        panel.spacing.y = unit(0.8, "lines"))

save_fig(p, "bushmeat_time", width = "double", height = 6.4)
