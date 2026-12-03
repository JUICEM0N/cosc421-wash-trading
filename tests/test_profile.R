source("R/setup.R")

accounts <- data.table(trades = c(3, 4, 9, 50, 38, 41, 1000, 2), wash = c(TRUE, FALSE, FALSE, FALSE, TRUE, FALSE, FALSE, FALSE))
matched <- activity_matched(accounts, "trades", controls = 2)
stopifnot(identical(sort(matched$trades), c(2, 3, 4, 38, 41, 50)))

heavy <- data.table(trades = c(1000, 1001, 1100, 5, 6), wash = c(TRUE, TRUE, FALSE, FALSE, FALSE))
stopifnot(identical(sort(activity_matched(heavy, "trades", controls = 1)$trades), c(1000, 1001, 1100, 1100)))

cat("profile tests passed\n")
