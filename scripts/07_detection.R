source("R/setup.R")

dir.create(TABLES_DIR, recursive = TRUE, showWarnings = FALSE)
exchanges <- exchange_args("RQ4: network-metric detection score")
for (exchange in exchanges) {
  result <- detection_results(exchange)
  fwrite(result$evaluation, table_path(exchange, "detection_evaluation"))
  fwrite(result$coefficients, table_path(exchange, "detection_coefficients"))
  write_checklist(result$candidates, table_path(exchange, "new_candidates"), "account")
  write_checklist(etherscan_trade_sample(exchange), table_path(exchange, "etherscan_trade_sample"), "trade_id")
  cat(exchange, "\n")
  print(result$evaluation[, .(population, score, wash_accounts, auc, average_precision, precision_at_k)])
}
if (length(exchanges) > 1) {
  transfer <- cross_exchange_evaluation(exchanges)
  fwrite(transfer, file.path(TABLES_DIR, "detection_cross_exchange.csv"))
  print(transfer[, .(train, test, score, auc, average_precision, precision_at_k)])
}
