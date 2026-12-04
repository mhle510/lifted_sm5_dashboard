# Okabe-Ito based, colour-blind safe.
# Depth = light -> dark blue; SM5 truth = black/grey; lifted = the only warm colours.
PAL <- list(
  sm5_obs     = "#1A1A1A",   # native SM5 kept (solid)
  sm5_hidden  = "#8C8C8C",   # native SM5 withheld = truth in the gap (dotted)
  lifted_opt1 = "#D55E00",   # lifted SM5, opt1 (flag 70)
  lifted_opt2 = "#E69F00",   # lifted SM5, opt2 (flag 71)
  lifted_ref  = "rgba(213,94,0,0.35)",  # lifted SM5 with paper coefficients (when changed)
  sm10        = "#56B4E9",
  sm20        = "#0072B2",
  precip      = "#7F9DB9",
  api         = "#009E73",
  gap         = "#F5E6A8",
  station     = "#4D4D4D",
  station_sel = "#D55E00"
)
