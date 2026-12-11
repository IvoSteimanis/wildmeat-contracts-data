# fig_donations_pooled.R -- #fig-donations (single panel, POOLED).
# Replaces the by-treatment raincloud: pooled distribution of donations in the
# companion Prolific experiment. Treatment-arm analysis lives in the companion
# paper; this exhibit only summarizes overall donor support.
#
# Reads data_prolific/prolific_data_rdy.dta (cleaned by Analyze_prolific.do).
# Variable: donation (GBP, 0 to 1.50 in 0.10 increments; endowment 1.50).
# Nothing is hard-coded: all statistics computed from the data below.

if (!exists("theme_maquis")) source("theme_maquis.R")
suppressPackageStartupMessages(library(haven))

ENDOW <- 1.5
FX <- 1.17      # EUR per GBP, April 2025 average (as in the manuscript text); the figure is in EUR

# --- Load data ---------------------------------------------------------------
root <- maquis_analysis_root()
dta  <- read_dta(file.path(root, "data_prolific", "prolific_data_rdy.dta"))
dta  <- as.data.frame(dta)

stopifnot("donation" %in% names(dta))
don <- dta$donation[!is.na(dta$donation)]
n   <- length(don)

# sanity: donations live on the 0.10 grid from 0 to 1.50
don_r <- round(don, 1)
stopifnot(all(don_r >= 0 & don_r <= ENDOW))
if (max(abs(don - don_r)) > 1e-6) {
  message("note: ", sum(abs(don - don_r) > 1e-6),
          " donations off the 0.10 grid were rounded for binning")
}

# --- Statistics (computed, not hard-coded) -----------------------------------
levels_grid <- seq(0, ENDOW, by = 0.1)
share <- sapply(levels_grid, function(l) mean(abs(don_r - l) < 1e-9) * 100)
dist  <- data.frame(level = levels_grid, share = share)

pct_zero   <- dist$share[dist$level == 0]
pct_full   <- dist$share[abs(dist$level - ENDOW) < 1e-9]
pct_donors <- 100 - pct_zero
mean_all    <- mean(don)
mean_donors <- mean(don[don_r > 0])
mean_all_pct    <- mean_all / ENDOW * 100
mean_donors_pct <- mean_donors / ENDOW * 100

cat(sprintf("N                          = %d\n", n))
cat(sprintf("%% donating nothing         = %.1f%%\n", pct_zero))
cat(sprintf("%% donating (any amount)    = %.1f%%\n", pct_donors))
cat(sprintf("%% donating full amount     = %.1f%%\n", pct_full))
cat(sprintf("Unconditional mean         = %.3f GBP (%.1f%% of endowment)\n", mean_all, mean_all_pct))
cat(sprintf("Conditional mean (donors)  = %.3f GBP (%.1f%% of endowment)\n", mean_donors, mean_donors_pct))

# --- Cross-check against companion paper (70.7% donors / 0.74 conditional) ---
flag <- function(label, ours, companion, tol) {
  if (abs(ours - companion) > tol)
    cat(sprintf("DISCREPANCY vs companion: %s ours=%.2f companion=%.2f\n",
                label, ours, companion))
  else
    cat(sprintf("matches companion: %s (%.2f)\n", label, ours))
}
flag("% donors",         pct_donors,  70.7, 0.15)
flag("% zero",           pct_zero,    29.3, 0.15)
flag("conditional mean", mean_donors, 0.74, 0.005)

# --- Figure (vertical raincloud, beeswarm-style rain) --------------------------
# Donations live on a discrete 0.10 grid, so uniform jitter gives every grid
# value the same band width regardless of frequency. The rain instead spreads
# each grid value proportionally to its count, so the dot cloud itself mirrors
# the distribution the half-violin smooths.
col_focal <- col_donor_accent
xc <- 1

poly <- half_violin(don * FX, xc, wscale = 0.55)

set.seed(20260806)
cnt      <- table(factor(don_r, levels = levels_grid))
max_cnt  <- max(cnt)
rain <- do.call(rbind, lapply(levels_grid, function(l) {
  k <- cnt[[as.character(l)]]
  if (k == 0) return(NULL)
  hw <- 0.04 + 0.42 * k / max_cnt          # half-width proportional to count
  data.frame(x = xc - 0.55 + runif(k, -hw, hw),
             y = (l + runif(k, -0.025, 0.025)) * FX)
}))

summ_d <- data.frame(x = xc, m = mean_all * FX)

p <- ggplot() +
  geom_polygon(data = poly, aes(x = x, y = y),
               fill = col_donor_accent, alpha = 0.20, colour = col_donor_accent,
               linewidth = 0.3) +
  geom_point(data = rain, aes(x = x, y = y),
             size = 0.35, alpha = 0.30, stroke = 0, colour = col_donor_accent) +
  # Mean lines spanning cloud + violin
  annotate("segment", x = xc - 1.05, xend = xc + 0.60,
           y = mean_all * FX, yend = mean_all * FX,
           linewidth = 0.5, colour = "black") +
  annotate("segment", x = xc - 1.05, xend = xc + 0.60,
           y = mean_donors * FX, yend = mean_donors * FX,
           linewidth = 0.5, colour = "black", linetype = "dashed") +
  geom_point(data = summ_d, aes(x = x, y = m), shape = 23, size = 2.6,
             fill = col_donor_accent, colour = "white", stroke = 0.7) +
  # Mean labels right of the violin, at line height
  annotate("text", x = xc + 0.66, y = mean_all * FX,
           label = sprintf("All participants:\nEUR %.2f (%.0f%%)", mean_all * FX, mean_all_pct),
           size = SZ_ANNOT, colour = "grey15", hjust = 0, vjust = 0.85,
           lineheight = 0.95) +
  annotate("text", x = xc + 0.66, y = mean_donors * FX,
           label = sprintf("Donors only:\nEUR %.2f (%.0f%%)", mean_donors * FX, mean_donors_pct),
           size = SZ_ANNOT, colour = "grey15", hjust = 0, vjust = 0.15,
           lineheight = 0.95) +
  # Focal shares at the two corner outcomes
  annotate("text", x = xc - 1.10, y = 0.0,
           label = sprintf("%.0f%%\ndonated\nnothing", pct_zero),
           size = SZ_ANNOT, colour = col_focal, hjust = 1, vjust = 0.35,
           lineheight = 0.95, fontface = "bold") +
  annotate("text", x = xc - 1.10, y = ENDOW * FX,
           label = sprintf("%.0f%%\ndonated\nfull amount", pct_full),
           size = SZ_ANNOT, colour = col_focal, hjust = 1, vjust = 0.65,
           lineheight = 0.95, fontface = "bold") +
  scale_x_continuous(breaks = NULL) +
  coord_cartesian(xlim = c(xc - 1.75, xc + 1.55), clip = "off") +
  scale_y_continuous(
    breaks = seq(0, 1.75, by = 0.25),
    sec.axis = sec_axis(~ . / (ENDOW * FX) * 100,
                        name = "Share of endowment (%)",
                        breaks = seq(0, 100, by = 25))
  ) +
  labs(x = NULL, y = "Donation (EUR; endowment = EUR 1.76)") +
  theme_maquis() +
  theme(panel.grid.major = element_blank(),
        panel.grid.minor = element_blank(),
        axis.title.y.right = element_text(colour = "grey35"),
        axis.text.y.right = element_text(colour = "grey45"))

out_png <- save_fig(p, "donations_pooled", width = "single", height = 4.2)
