# fig_ate_phases.R -- main DiD effects: treatment effect during the contract
# period and the post-contract follow-up, for each accounting outcome.
# Small-multiples (facet per outcome, free x) because the outcomes are on
# different scales (percentage points vs dishes vs 1000 CFA).
# Reads results/estimates/phase_effects.csv (see README.md).

if (!exists("theme_maquis")) source("theme_maquis.R")

df <- read_estimates("phase_effects.csv")
df <- df[order(df$order), ]
df$outcome <- factor(df$outcome, levels = unique(df$outcome))
df$phase   <- factor(df$phase, levels = c("Contract", "Follow-up"))

p <- ggplot(df, aes(x = estimate, y = phase, colour = phase)) +
  geom_vline(xintercept = 0, linewidth = 0.4, colour = "grey40", linetype = "dashed") +
  geom_pointrange(aes(xmin = conf_low, xmax = conf_high),
                  linewidth = 0.6, size = 0.4) +
  facet_wrap(~ outcome, scales = "free_x", ncol = 2) +
  scale_colour_manual(values = c("Contract"  = col_contract,
                                 "Follow-up" = col_followup),
                      name = NULL) +
  labs(x = "DiD treatment effect (95% CI)", y = NULL) +
  theme_maquis() +
  theme(strip.text = element_text(size = 8, hjust = 0))

save_fig(p, "ate_phases", width = "double", height = 4.2)
