# Paper values: Le, Bolten & Cosh (2026), Vadose Zone Journal, e70086, Eqs. 6-10.
PAPER <- list(
  opt1  = c(b10 = 0.07667, b20 = 0.00298, bA = 0.01405, b0 = 0.17474),
  opt2  = c(b10 = 0.07923, bA = 0.01395, b0 = 0.17465),
  scale = c(m10 = 0.206, s10 = 0.096, m20 = 0.230, s20 = 0.106, mA = 20.468, sA = 17.759),
  api   = c(k = 0.91, n = 34)          # API_t = sum_{i=0..33} k^i P_(t-i)
)

UBRMSE_TARGET <- 0.04                    # m3/m3, paper threshold
SEASON_MONTHS <- 5:10                    # May-Oct, as in the paper

# Slider specs: id, label, list name, element name, min, max, step
COEF_SLIDERS <- list(
  opt1 = list(
    list("o1_b10", "SM10 coefficient", "opt1", "b10", 0.00, 0.15, 0.0005),
    list("o1_b20", "SM20 coefficient", "opt1", "b20", -0.05, 0.05, 0.0005),
    list("o1_bA",  "API coefficient",  "opt1", "bA",  0.00, 0.04, 0.0001),
    list("o1_b0",  "Intercept",        "opt1", "b0",  0.10, 0.25, 0.0005)),
  opt2 = list(
    list("o2_b10", "SM10 coefficient", "opt2", "b10", 0.00, 0.15, 0.0005),
    list("o2_bA",  "API coefficient",  "opt2", "bA",  0.00, 0.04, 0.0001),
    list("o2_b0",  "Intercept",        "opt2", "b0",  0.10, 0.25, 0.0005)),
  scale = list(
    list("m10", "SM10 mean", "scale", "m10", 0.10, 0.35, 0.001),
    list("s10", "SM10 SD",   "scale", "s10", 0.03, 0.20, 0.001),
    list("m20", "SM20 mean", "scale", "m20", 0.10, 0.35, 0.001),
    list("s20", "SM20 SD",   "scale", "s20", 0.03, 0.20, 0.001),
    list("mA",  "API mean (mm)", "scale", "mA", 5, 40, 0.1),
    list("sA",  "API SD (mm)",   "scale", "sA", 5, 40, 0.1),
    list("api_k", "API decay k", "api", "k", 0.70, 0.99, 0.01),
    list("api_n", "API window (days, incl. today)", "api", "n", 7, 60, 1))
)

coef_from_input <- function(input) {
  co <- PAPER
  for (grp in COEF_SLIDERS) for (s in grp) {
    v <- input[[s[[1]]]]
    if (!is.null(v)) co[[s[[3]]]][[s[[4]]]] <- v
  }
  co
}

coef_equal <- function(a, b) isTRUE(all.equal(unlist(a), unlist(b), tolerance = 1e-9))
