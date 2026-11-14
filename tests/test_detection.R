source("R/setup.R")

set.seed(1)
n <- 2000
signal <- c(rnorm(40, 3), rnorm(n - 40))
labels <- c(rep(TRUE, 40), rep(FALSE, n - 40))
x <- cbind(signal = signal, noise = rnorm(n))

folds <- stratified_folds(labels, 5)
stopifnot(all(table(folds[labels]) == 8))

scores <- cv_logit(x, labels, folds = 5, repeats = 2)
stopifnot(dim(scores) == c(n, 2), all(scores > 0 & scores < 1))
stopifnot(evaluate_repeats(scores, labels)$auc > 0.95)

cat("detection tests passed\n")
