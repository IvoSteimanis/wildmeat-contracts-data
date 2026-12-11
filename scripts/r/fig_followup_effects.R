# fig_followup_effects.R -- #fig-followup-effects (two-panel).
# Panel A: 3-term coefficient plot per behavioural outcome (follow-up phase).
# Panel B: daily treatment-effect ribbon, baseline through follow-up end.
if (!exists("build_effects_figure")) source("_effects_builder.R")

p <- build_effects_figure(
  phase        = "Follow-up",
  period_label = "Follow-up",
  inter_label  = "Treatment × Follow-up",
  date_max     = 23928,
  ribbon_col   = col_followup)

save_fig(p, "followup_effects", width = "double", height = 4.6)
