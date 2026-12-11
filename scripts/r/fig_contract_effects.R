# fig_contract_effects.R -- #fig-contract-effects (two-panel).
# Panel A: 3-term coefficient plot per behavioural outcome (contract phase).
# Panel B: daily treatment-effect ribbon, baseline through contract end.
if (!exists("build_effects_figure")) source("_effects_builder.R")

p <- build_effects_figure(
  phase        = "Contract",
  period_label = "Contract period",
  inter_label  = "Treatment × Contract",
  date_max     = 23916,
  ribbon_col   = col_contract)

save_fig(p, "contract_effects", width = "double", height = 4.6)
