source("R/setup.R")

set.seed(1)
n <- 2000
signal <- c(rnorm(40, 3), rnorm(n - 40))
labels <- c(rep(TRUE, 40), rep(FALSE, n - 40))
x <- cbind(signal = signal, noise = rnorm(n))

groups <- rep(seq_len(n / 4), each = 4)
folds <- grouped_folds(groups, labels, 5)
stopifnot(all(table(folds[labels]) == 8), all(tapply(folds, groups, uniqueN) == 1))

scores <- cv_logit(x, labels, groups, folds = 5, repeats = 2)
stopifnot(dim(scores) == c(n, 2), all(scores > 0 & scores < 1))
stopifnot(evaluate_repeats(scores, labels)$auc > 0.95)

unpenalised <- glm.fit(cbind(1, scale(x)), labels, family = binomial())$coefficients
stopifnot(isTRUE(all.equal(unname(fit_logit(x, labels, penalty = 0)$coef), unname(unpenalised), tolerance = 1e-6)))
stopifnot(all(is.finite(fit_logit(cbind(v = 1:10), rep(c(FALSE, TRUE), each = 5))$coef)))

outliers <- cbind(a = c(rep(5, 5), rep(40, 20), rnorm(9975)))
rare <- seq_len(10000) <= 5
unpenalised <- glm.fit(cbind(1, scale(outliers)), rare, family = binomial())$coefficients
stopifnot(isTRUE(all.equal(unname(fit_logit(outliers, rare, penalty = 0)$coef), unname(unpenalised), tolerance = 1e-6)))

stopifnot(identical(account_betweenness(make_graph(c(1, 2), directed = TRUE)), c(0, 0)))

edges <- data.table(seller = c("a", "b", "a", "c", "a"), buyer = c("b", "a", "c", "a", "a"), n_trades = c(5, 4, 3, 1, 50))
top <- counterparties(edges, "a", wash_accounts = "c")
stopifnot(top$top_partner == "b", top$top_partner_share == 9 / 13, top$wash_partner_share == 4 / 13)

path <- tempfile(fileext = ".csv")
fwrite(data.table(account = c("x", "y"), verdict = c("wash", ""), notes = c("same funder", "")), path)
write_checklist(data.table(account = c("y", "x", "z"), score = 3:1, verdict = "", notes = ""), path, "account")
stopifnot(identical(fread(path)$verdict, c("", "wash", "")), identical(fread(path)$notes, c("", "same funder", "")))

cat("detection tests passed\n")
