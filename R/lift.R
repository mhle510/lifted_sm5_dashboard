# Lifted SM5 (multiple linear regression on standardised SM10, SM20, API).
# Same equations as MRB_SM src/insitu/utils/lift_sm5.R (lift_opt1, lift_opt2).
#   option "auto": opt1 where SM20 exists, otherwise opt2 (pipeline "opt1+opt2")
# Returns list(value = lifted SM5, flag = 70 (opt1) / 71 (opt2) / NA)
lift_sm5 <- function(sm10, sm20, api, co = PAPER, option = c("auto", "opt1", "opt2")) {
  option <- match.arg(option)
  s   <- co$scale
  z10 <- (sm10 - s[["m10"]]) / s[["s10"]]
  z20 <- (sm20 - s[["m20"]]) / s[["s20"]]
  zA  <- (api  - s[["mA"]])  / s[["sA"]]
  o1  <- co$opt1
  o2  <- co$opt2
  v1  <- o1[["b10"]] * z10 + o1[["b20"]] * z20 + o1[["bA"]] * zA + o1[["b0"]]
  v2  <- o2[["b10"]] * z10 + o2[["bA"]] * zA + o2[["b0"]]

  n    <- length(sm10)
  none <- rep(FALSE, n)
  use1 <- if (option == "opt2") none else !is.na(v1)
  use2 <- switch(option,
                 auto = !use1 & !is.na(v2),
                 opt1 = none,
                 opt2 = !is.na(v2))
  value <- rep(NA_real_, n)
  flag  <- rep(NA_integer_, n)
  value[use1] <- v1[use1]; flag[use1] <- 70L
  value[use2] <- v2[use2]; flag[use2] <- 71L
  list(value = value, flag = flag)
}
