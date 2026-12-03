DETECTION_FEATURES <- c(trades_per_partner = 1, isolation = 1, coreness = 1, betweenness = -1,
                        reciprocity = 1, in_largest_scc = 1)
LABEL_DERIVED_FEATURES <- c("reciprocity", "in_largest_scc")

# partners is left out: log(trades_per_partner) = log(trades) - log(partners) makes the three collinear
LOGIT_FEATURES <- c("trades_per_partner", "trades", "usd_volume", "tokens", "betweenness", "pagerank",
                    "coreness", "community_size", "isolation", "reciprocity", "in_largest_scc")
LOGIT_VARIANTS <- list(
  logit_full = LOGIT_FEATURES,
  logit_no_label_derived = setdiff(LOGIT_FEATURES, LABEL_DERIVED_FEATURES),
  # a candidate SCC must recur SCC_THRESHOLD times, so labelled accounts trade a lot with few partners by construction
  logit_no_label_derived_or_tpp = setdiff(LOGIT_FEATURES, c(LABEL_DERIVED_FEATURES, "trades_per_partner")),
  # neither set holds both trade and partner counts, so neither can rebuild trades per partner
  logit_activity_only = c("trades", "usd_volume", "tokens"),
  logit_structure_only = c("isolation", "coreness", "betweenness")
)
HEADLINE_LOGIT <- "logit_no_label_derived"
CV_FOLDS <- 5
CV_REPEATS <- 5
# keeps coefficients finite when a few wash accounts are perfectly separated from everyone else
RIDGE_PENALTY <- 10

account_features <- function(exchange) {
  accounts <- read_fst(accounts_path(exchange), as.data.table = TRUE)
  communities <- read_fst(isolation_path(exchange), columns = c("account", "community", "isolation", "community_size"),
                          as.data.table = TRUE)
  features <- communities[accounts, on = "account"]
  features[, `:=`(betweenness = fcoalesce(betweenness, 0), in_largest_scc = as.numeric(in_largest_scc))]
  features[self_trader == FALSE | wash == TRUE]
}

detection_score <- function(features, exclude = character()) {
  chosen <- setdiff(names(DETECTION_FEATURES), exclude)
  ranks <- vapply(chosen, function(feature) {
    frank(DETECTION_FEATURES[[feature]] * features[[feature]], ties.method = "average", na.last = "keep")
  }, numeric(nrow(features)))
  rowMeans(matrix(ranks, nrow = nrow(features)), na.rm = TRUE) / nrow(features)
}

evaluate <- function(scores, labels, top_k = sum(labels)) {
  positives <- sum(labels)
  negatives <- length(labels) - positives
  ranks <- frank(scores, ties.method = "average")
  ordered <- labels[order(scores, decreasing = TRUE)]
  hits <- sum(ordered[seq_len(top_k)])
  data.table(
    accounts = length(labels),
    wash_accounts = positives,
    auc = (sum(ranks[labels]) - positives * (positives + 1) / 2) / (positives * negatives),
    average_precision = mean((cumsum(ordered) / seq_along(ordered))[ordered]),
    top_k = top_k,
    precision_at_k = hits / top_k,
    recall_at_k = hits / positives
  )
}

counterparties <- function(edges, accounts, wash_accounts) {
  pairs <- rbind(edges[seller %chin% accounts, .(account = seller, partner = buyer, n_trades)],
                 edges[buyer %chin% accounts, .(account = buyer, partner = seller, n_trades)])
  pairs <- pairs[account != partner, .(n_trades = sum(n_trades)), by = .(account, partner)]
  pairs[order(-n_trades), .(top_partner = partner[1], top_partner_share = n_trades[1] / sum(n_trades),
                            wash_partner_share = sum(n_trades[partner %chin% wash_accounts]) / sum(n_trades)), by = account]
}

new_candidates <- function(features, scores, labels, edges, top_k = 20) {
  ranked <- features[, score := scores][labels == FALSE][order(-score)][seq_len(min(top_k, .N))]
  ranked <- counterparties(edges, ranked$account, features$account[labels])[ranked, on = "account"]
  ranked[, .(account, score, trades, partners, trades_per_partner, reciprocity, isolation, coreness, betweenness, tokens,
             usd_volume, top_partner, top_partner_share, wash_partner_share,
             etherscan_url = paste0("https://etherscan.io/address/", account), verdict = "", notes = "")]
}

etherscan_trade_sample <- function(exchange, n = 20, seed = RANDOM_SEED) {
  trades <- load_trades(exchange, c("trade_id", "tx_hash", "block", "timestamp", "token", "seller", "buyer",
                                    "amount_token", "amount_eth", "usd"))
  set.seed(seed)
  trades[sort(sample(.N, n)), .(trade_id, tx_hash, block, time_utc = format(as.POSIXct(timestamp, tz = "UTC"), "%F %T"),
                               token, seller, buyer, amount_token, amount_eth, usd,
                               etherscan_url = paste0("https://etherscan.io/tx/", tx_hash), verdict = "", notes = "")]
}

write_checklist <- function(table, path, key) {
  old <- if (file.exists(path)) fread(path, colClasses = list(character = c("verdict", "notes")))
  if ("verdict" %in% names(old)) table[old, on = key, `:=`(verdict = i.verdict, notes = i.notes)]
  fwrite(table, path)
}

logit_matrix <- function(features, chosen) {
  x <- as.matrix(features[, ..chosen])
  heavy <- intersect(colnames(x), c("trades_per_partner", "trades", "partners", "usd_volume", "tokens", "coreness",
                                    "community_size"))
  x[, heavy] <- log1p(x[, heavy])
  if ("betweenness" %in% chosen) x[, "betweenness"] <- log1p(x[, "betweenness"] * 1e6)
  if ("pagerank" %in% chosen) x[, "pagerank"] <- log(x[, "pagerank"] * nrow(x))
  x
}

fit_logit <- function(x, y, penalty = RIDGE_PENALTY) {
  centre <- colMeans(x)
  spread <- apply(x, 2, sd)
  spread[spread == 0] <- 1
  z <- cbind(1, scale(x, centre, spread))
  shrink <- c(0, rep(penalty, ncol(x)))
  objective <- function(coef) {
    eta <- drop(z %*% coef)
    sum(plogis(ifelse(y, eta, -eta), log.p = TRUE)) - sum(shrink * coef^2) / 2
  }
  coef <- c(qlogis(mean(y)), numeric(ncol(x)))
  for (i in 1:50) {
    p <- plogis(drop(z %*% coef))
    step <- drop(solve(crossprod(z, z * (p * (1 - p))) + diag(shrink), crossprod(z, y - p) - shrink * coef))
    # halve Newton steps that overshoot, as glm.fit does; outliers among rare positives otherwise diverge
    while (objective(coef + step) < objective(coef) && max(abs(step)) > 1e-8) step <- step / 2
    coef <- coef + step
    if (max(abs(step)) < 1e-8) break
  }
  list(coef = coef, centre = centre, spread = spread)
}

predict_logit <- function(model, x) {
  plogis(drop(cbind(1, scale(x, model$centre, model$spread)) %*% model$coef))
}

stratified_folds <- function(labels, k) {
  folds <- integer(length(labels))
  for (class in c(TRUE, FALSE)) {
    rows <- which(labels == class)
    folds[rows] <- sample(rep_len(seq_len(k), length(rows)))
  }
  folds
}

# whole Louvain communities go to one fold, so members of a wash ring never sit on both sides of a split
grouped_folds <- function(groups, labels, k) {
  ids <- unique(groups)
  stratified_folds(ids %in% groups[labels], k)[match(groups, ids)]
}

cv_logit <- function(x, y, groups, folds = CV_FOLDS, repeats = CV_REPEATS) {
  vapply(seq_len(repeats), function(r) {
    fold <- grouped_folds(groups, y, folds)
    scores <- numeric(length(y))
    for (f in seq_len(folds)) {
      test <- fold == f
      scores[test] <- predict_logit(fit_logit(x[!test, , drop = FALSE], y[!test]), x[test, , drop = FALSE])
    }
    scores
  }, numeric(length(y)))
}

evaluate_repeats <- function(scores, labels) {
  runs <- rbindlist(lapply(seq_len(ncol(scores)), function(r) evaluate(scores[, r], labels)))
  metrics <- c("auc", "average_precision", "precision_at_k", "recall_at_k")
  cbind(runs[1, .(accounts, wash_accounts)], runs[, lapply(.SD, mean), .SDcols = metrics], top_k = runs$top_k[1],
        runs[, setNames(lapply(.SD, sd), paste0(metrics, "_sd")), .SDcols = metrics], repeats = ncol(scores))
}

# unpenalised fit on every account, for coefficients and p-values; scoring uses the ridge fit above
logit_coefficients <- function(features, chosen) {
  x <- scale(logit_matrix(features, chosen))
  warning <- NA_character_
  fit <- withCallingHandlers(glm(features$wash ~ x, family = binomial()),
                             warning = function(w) { warning <<- conditionMessage(w); invokeRestart("muffleWarning") })
  table <- as.data.table(coef(summary(fit)), keep.rownames = "feature")
  setnames(table, c("feature", "estimate", "std_error", "z", "p"))
  table[, feature := sub("^x", "", feature)][, warning := warning][]
}

score_variants <- function() {
  features <- names(DETECTION_FEATURES)
  c(
    list(all_features = character(), without_label_derived = LABEL_DERIVED_FEATURES),
    setNames(lapply(features, function(feature) setdiff(features, feature)), paste0("only_", features))
  )
}

detection_results <- function(exchange) {
  set.seed(RANDOM_SEED)
  headline <- NULL
  features <- account_features(exchange)
  populations <- list(all_accounts = features, active_accounts = features[active == TRUE])
  variants <- score_variants()

  evaluation <- rbindlist(lapply(names(populations), function(population) {
    pool <- populations[[population]]
    scored <- lapply(names(variants), function(variant) {
      cbind(population = population, score = variant, evaluate(detection_score(pool, variants[[variant]]), pool$wash))
    })
    baseline <- cbind(population = population, score = "trade_count_baseline", evaluate(pool$trades, pool$wash))
    logits <- lapply(names(LOGIT_VARIANTS), function(variant) {
      scores <- cv_logit(logit_matrix(pool, LOGIT_VARIANTS[[variant]]), pool$wash, pool$community)
      if (population == "active_accounts" && variant == HEADLINE_LOGIT) headline <<- rowMeans(scores)
      cbind(population = population, score = variant, evaluate_repeats(scores, pool$wash))
    })
    rbindlist(c(scored, list(baseline), logits), fill = TRUE)
  }))

  coefficients <- rbindlist(lapply(names(populations), function(population) {
    rbindlist(lapply(names(LOGIT_VARIANTS), function(variant) {
      cbind(population = population, model = variant,
            logit_coefficients(populations[[population]], LOGIT_VARIANTS[[variant]]))
    }))
  }))

  pool <- copy(populations$active_accounts)
  candidates <- new_candidates(pool, headline, pool$wash, load_edges(exchange, "account"))
  list(evaluation = evaluation, coefficients = coefficients, candidates = candidates)
}

cross_exchange_evaluation <- function(exchanges = EXCHANGES) {
  pools <- setNames(lapply(exchanges, function(exchange) account_features(exchange)[active == TRUE]), exchanges)
  rbindlist(lapply(exchanges, function(train) {
    rbindlist(lapply(setdiff(exchanges, train), function(test) {
      rbindlist(lapply(names(LOGIT_VARIANTS), function(variant) {
        chosen <- LOGIT_VARIANTS[[variant]]
        model <- fit_logit(logit_matrix(pools[[train]], chosen), pools[[train]]$wash)
        scores <- predict_logit(model, logit_matrix(pools[[test]], chosen))
        cbind(train = train, test = test, population = "active_accounts", score = variant,
              evaluate(scores, pools[[test]]$wash))
      }))
    }))
  }))
}
