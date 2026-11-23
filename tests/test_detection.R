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

stopifnot(identical(account_betweenness(make_graph(c(1, 2), directed = TRUE)), c(0, 0)))

edges <- data.table(seller = c("a", "b", "a", "c", "a"), buyer = c("b", "a", "c", "a", "a"), n_trades = c(5, 4, 3, 1, 50))
top <- counterparties(edges, "a", wash_accounts = "c")
stopifnot(top$top_partner == "b", top$top_partner_share == 9 / 13, top$wash_partner_share == 4 / 13)

path <- tempfile(fileext = ".csv")
fwrite(data.table(account = c("x", "y"), verdict = c("wash", ""), notes = c("same funder", "")), path)
write_checklist(data.table(account = c("y", "x", "z"), score = 3:1, verdict = "", notes = ""), path, "account")
stopifnot(identical(fread(path)$verdict, c("", "wash", "")), identical(fread(path)$notes, c("", "same funder", "")))

cat("detection tests passed\n")
