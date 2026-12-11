# fig_power_simulation.R -- Ex-post power simulation (SI Figure S2)
# Simulates power to detect treatment effects of varying magnitudes
# given the realized sample structure.
#
# 2026-10-16: ICC, rho, n_days and the arm sizes are READ from
# results/estimates/power_expost.csv (written by scripts/02_power_expost.do)
# instead of the former unsourced constants (ICC 0.41, rho 0.36, 56 days).
# Outcome: wild-meat dishes/day. ICC = conditional ICC from the main
# specification; rho = AR(1) correlation of its residuals between consecutive
# recorded days; n_days = mean recorded days per maquis, rounded. The
# simulation logic is unchanged. MDES results are written to
# results/estimates/power_simulation_mdes.csv.

if (!exists("theme_maquis")) source("theme_maquis.R")

set.seed(20260706)

pe <- read.csv(file.path(maquis_analysis_root(), "results", "estimates",
                         "power_expost.csv"), stringsAsFactors = FALSE)
pe_get <- function(outcome, quantity) {
  v <- pe$value[pe$outcome == outcome & pe$quantity == quantity]
  stopifnot(length(v) == 1, is.finite(v))
  v
}
sim_outcome <- "Wild-meat dishes/day"

n_treat    <- as.integer(pe_get("All", "n_treat"))
n_control  <- as.integer(pe_get("All", "n_control"))
n_maquis   <- n_treat + n_control
n_days     <- as.integer(round(pe_get("All", "mean_days_per_maquis")))
# 2026-12-07: ICC net of the baseline mean (icc_conditional_premean, 02_power_expost.do). The
# simulation compares restaurant means, so the between-restaurant variance it needs is the one left
# after the baseline adjustment, not the raw one the before/after comparison removes.
icc        <- pe_get(sim_outcome, "icc_conditional_premean")
rho_serial <- pe_get(sim_outcome, "rho_ar1_consecutive_recorded_days")
sd_base    <- pe_get(sim_outcome, "sd_baseline_daylevel")
cat(sprintf("Power simulation inputs: %d maquis (%d T, %d C), n_days = %d, ICC = %.3f, rho = %.3f\n",
            n_maquis, n_treat, n_control, n_days, icc, rho_serial))
n_sims     <- 500
alpha      <- 0.05

effect_sizes <- seq(0, 1.5, by = 0.05)

sigma2_total <- 1
sigma2_between <- icc * sigma2_total
sigma2_within  <- (1 - icc) * sigma2_total

power_vals <- sapply(effect_sizes, function(delta) {
  rejections <- 0
  for (s in seq_len(n_sims)) {
    treat_assign <- c(rep(1, n_treat), rep(0, n_control))
    maquis_re <- rnorm(n_maquis, sd = sqrt(sigma2_between))
    y <- numeric(n_maquis * n_days)
    treat_full <- rep(treat_assign, each = n_days)
    maq_idx <- rep(seq_len(n_maquis), each = n_days)

    for (m in seq_len(n_maquis)) {
      idx <- ((m - 1) * n_days + 1):(m * n_days)
      eps <- arima.sim(list(ar = rho_serial), n = n_days, sd = sqrt(sigma2_within * (1 - rho_serial^2)))
      y[idx] <- maquis_re[m] + treat_assign[m] * delta + eps
    }

    fit <- tryCatch({
      df <- data.frame(y = y, treat = treat_full, maq = factor(maq_idx))
      summary(lm(y ~ treat, data = aggregate(y ~ treat + maq, data = df, FUN = mean)))
    }, error = function(e) NULL)

    if (!is.null(fit)) {
      p_val <- fit$coefficients["treat", "Pr(>|t|)"]
      if (!is.na(p_val) && p_val < alpha) rejections <- rejections + 1
    }
  }
  rejections / n_sims
})

df <- data.frame(effect_size = effect_sizes, power = power_vals)

# --- MDES at 80% power: first grid point reaching 0.80, and linear interpolation
i80 <- which(power_vals >= 0.80)[1]
mdes_grid <- if (is.na(i80)) NA_real_ else effect_sizes[i80]
mdes_interp <- if (is.na(i80) || i80 == 1) mdes_grid else
  approx(power_vals[(i80 - 1):i80], effect_sizes[(i80 - 1):i80], xout = 0.80)$y
mdes_out <- data.frame(
  quantity = c("mdes_sd_grid", "mdes_sd_interpolated", "mdes_dishes_interpolated",
               "icc", "rho", "n_days", "n_treat", "n_control", "n_sims", "sd_baseline_daylevel"),
  value = c(mdes_grid, mdes_interp, mdes_interp * sd_base,
            icc, rho_serial, n_days, n_treat, n_control, n_sims, sd_base),
  outcome = sim_outcome,
  note = "Simulated estimator: OLS of maquis means on treatment (all days, no baseline covariate); SD = total SD of the simulated daily outcome; dishes = SD x day-level baseline SD",
  stringsAsFactors = FALSE
)
write.csv(mdes_out, file.path(maquis_analysis_root(), "results", "estimates",
                              "power_simulation_mdes.csv"), row.names = FALSE)
write.csv(df, file.path(maquis_analysis_root(), "results", "estimates",
                        "power_simulation_curve.csv"), row.names = FALSE)
print(mdes_out[, c("quantity", "value")])

p <- ggplot(df, aes(x = effect_size, y = power)) +
  geom_hline(yintercept = 0.80, linewidth = 0.4, linetype = "dashed", colour = "grey50") +
  geom_line(colour = col_treatment, linewidth = 0.8) +
  geom_point(colour = col_treatment, size = 1.2) +
  annotate("text", x = 1.4, y = 0.83, label = "80% power", size = 2.8, colour = "grey40") +
  scale_y_continuous(labels = scales::percent_format(accuracy = 1), limits = c(0, 1.02)) +
  labs(x = "Treatment effect (standard deviations)",
       y = "Statistical power") +
  theme_maquis()

save_fig(p, "power_simulation", width = "single", height = 3.2)
