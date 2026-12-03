source("R/setup.R")

months <- format(seq(as.Date("2018-07-01"), as.Date("2020-07-01"), by = "month"), "%Y-%m")
t <- month_number(months) - month_number(KYC_MONTH)
control <- data.table(month = months, wash_trade_share = 0.2 + 0.01 * t)
treated <- data.table(month = months, wash_trade_share = 0.3 + 0.01 * t - 0.1 * (t > 0) - 0.02 * pmax(t, 0))
fit <- suppressWarnings(controlled_series(treated, control))
stopifnot(fit$months == 24, isTRUE(all.equal(fit$level_change, -0.1)), isTRUE(all.equal(fit$slope_change, -0.02)))

covered <- as.numeric(as.POSIXct(c("2017-10-16 13:10", "2017-12-31 23:00"), tz = "UTC"))
stopifnot(identical(complete_months(c("2017-10", "2017-11", "2017-12", "2017-11"), covered), c("2017-11", "2017-12")))
stopifnot(is.na(interrupted_series(c(5, 1, 2, 4, 3), c(-1, 1, 2, 3, 4))$level_change))

cat("temporal tests passed\n")
