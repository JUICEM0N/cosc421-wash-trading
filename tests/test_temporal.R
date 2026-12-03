source("R/setup.R")

months <- format(seq(as.Date("2018-07-01"), as.Date("2020-07-01"), by = "month"), "%Y-%m")
t <- month_number(months) - month_number(KYC_MONTH)
control <- data.table(month = months, wash_trade_share = 0.2 + 0.01 * t)
treated <- data.table(month = months, wash_trade_share = 0.3 + 0.01 * t - 0.1 * (t > 0) - 0.02 * pmax(t, 0))
fit <- suppressWarnings(controlled_series(treated, control))
stopifnot(fit$months == 24, isTRUE(all.equal(fit$level_change, -0.1)), isTRUE(all.equal(fit$slope_change, -0.02)))

cat("temporal tests passed\n")
