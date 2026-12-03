ITS_WINDOW_MONTHS <- 12
TEMPORAL_METRICS <- c("nodes", "trades", "average_partners", "density", "reciprocity", "largest_scc_share",
                      "clustering", "modularity", "wash_trade_share", "wash_usd_share", "self_trade_share")

monthly_metrics <- function(snapshots) {
  rbindlist(lapply(names(snapshots), function(month) {
    g <- snapshots[[month]]
    cbind(month = month, graph_summary(g), modularity = community_modularity(g, louvain(g)))
  }))
}

monthly_wash_share <- function(labelled) {
  labelled[, .(
    wash_trade_share = mean(wash),
    wash_usd_share = sum(usd[wash]) / sum(usd),
    self_trade_share = mean(self_trade),
    self_trade_usd_share = sum(usd[self_trade]) / sum(usd)
  ), by = month]
}

month_number <- function(month) 12 * as.integer(substr(month, 1, 4)) + as.integer(substr(month, 6, 7))

segment_fit <- function(formula, data, level_term, slope_term) {
  coefficients <- tryCatch(summary(lm(formula, data = data))$coefficients, error = function(e) NULL)
  pick <- function(term, column) if (!is.null(coefficients) && term %in% rownames(coefficients)) coefficients[term, column] else NA_real_
  list(level_change = pick(level_term, 1), level_change_p = pick(level_term, 4),
       slope_change = pick(slope_term, 1), slope_change_p = pick(slope_term, 4))
}

interrupted_series <- function(y, index) {
  data <- data.frame(y = y, t = index, post = as.numeric(index > 0), t_post = pmax(index, 0))
  segment_fit(y ~ t + post + t_post, data, "post", "t_post")
}

# difference in differences on the segmented trend: the treated:post and treated:t_post terms are the
# level and slope changes on the treated exchange beyond whatever the control exchange did in the same months
controlled_series <- function(treated, control, event_month = KYC_MONTH, its_window = ITS_WINDOW_MONTHS) {
  months <- intersect(treated$month, control$month)
  stacked <- rbind(treated[month %chin% months][, group := 1], control[month %chin% months][, group := 0], fill = TRUE)
  stacked[, t := month_number(month) - month_number(event_month)]
  stacked <- stacked[t != 0 & abs(t) <= its_window]
  stacked[, `:=`(post = as.numeric(t > 0), t_post = pmax(t, 0))]
  rbindlist(lapply(intersect(TEMPORAL_METRICS, intersect(names(treated), names(control))), function(metric) {
    data <- data.frame(y = stacked[[metric]], t = stacked$t, post = stacked$post, t_post = stacked$t_post,
                       treated = stacked$group)
    c(list(metric = metric, months = uniqueN(stacked$month)),
      segment_fit(y ~ (t + post + t_post) * treated, data, "post:treated", "t_post:treated"))
  }))
}

before_after <- function(monthly, event_month = KYC_MONTH, window = KYC_WINDOW_MONTHS,
                         its_window = ITS_WINDOW_MONTHS) {
  monthly <- monthly[order(month)]
  monthly[, index := seq_len(.N) - match(event_month, month)]
  near <- monthly[index != 0 & abs(index) <= its_window]
  rbindlist(lapply(intersect(TEMPORAL_METRICS, names(monthly)), function(metric) {
    y <- monthly[[metric]]
    before <- mean(y[monthly$index %between% c(-window, -1)])
    after <- mean(y[monthly$index %between% c(1, window)])
    c(list(metric = metric, before_mean = before, after_mean = after, change = after - before,
           relative_change = (after - before) / abs(before)),
      interrupted_series(near[[metric]], near$index))
  }))
}

temporal_table <- function(exchange) {
  metrics <- monthly_metrics(monthly_snapshots(load_edges(exchange, "monthly")))
  wash <- monthly_wash_share(load_labels(exchange, c("month", "usd", "wash", "self_trade")))
  wash[metrics, on = "month"][order(month)]
}

sensitivity_setting <- function(exchange, threshold, margin, baseline) {
  labelled <- label_exchange(exchange, threshold = threshold, margin = margin)
  accounts <- wash_accounts(labelled$trades)
  summary <- validation_summary(labelled$trades, exchange, labelled$candidates)
  kyc <- before_after(monthly_wash_share(labelled$trades))[metric == "wash_trade_share"]
  cbind(threshold = threshold, margin = margin,
        summary[, .(candidate_sccs, wash_trades, wash_trade_share, wash_usd_share, wash_accounts)],
        account_jaccard = length(intersect(accounts, baseline)) / length(union(accounts, baseline)),
        kyc_wash_level_change = kyc$level_change, kyc_wash_level_change_p = kyc$level_change_p)
}

# each setting relabels the whole exchange, so the grid costs about nine labelling runs per exchange
label_sensitivity <- function(exchange, thresholds = SENSITIVITY_THRESHOLDS, margins = SENSITIVITY_MARGINS) {
  baseline <- wash_accounts(load_labels(exchange, c("seller", "buyer", "wash")))
  grid <- CJ(threshold = thresholds, margin = margins)
  rbindlist(Map(sensitivity_setting, exchange, grid$threshold, grid$margin, list(baseline)))
}
