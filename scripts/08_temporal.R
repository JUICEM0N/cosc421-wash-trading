source("R/setup.R")

dir.create(TABLES_DIR, recursive = TRUE, showWarnings = FALSE)
for (exchange in exchange_args("RQ5: monthly network metrics, the IDEX KYC and late 2017 boom comparisons, and label sensitivity")) {
  monthly <- temporal_table(exchange)
  fwrite(monthly, table_path(exchange, "monthly_metrics"))
  comparison <- before_after(monthly)
  fwrite(comparison, table_path(exchange, "kyc_before_after"))
  cat(exchange, if (exchange != KYC_CONTROL[["treated"]]) "(control, no KYC change)", "\n")
  print(comparison[, .(metric, before_mean, after_mean, relative_change, level_change_p)])

  boom <- before_after(monthly, event_month = BOOM_MONTH)
  fwrite(boom, table_path(exchange, "boom_before_after"))
  cat(exchange, "around the", BOOM_MONTH, "boom\n")
  print(boom[, .(metric, before_mean, after_mean, relative_change, level_change_p)])

  sensitivity <- label_sensitivity(exchange)
  fwrite(sensitivity, table_path(exchange, "label_sensitivity"))
  cat(exchange, "label sensitivity\n")
  print(sensitivity)
}

monthly_paths <- vapply(KYC_CONTROL, table_path, "", name = "monthly_metrics")
if (all(file.exists(monthly_paths))) {
  series <- lapply(monthly_paths, fread, colClasses = list(character = "month"))
  controlled <- controlled_series(series$treated, series$control)
  fwrite(controlled, file.path(TABLES_DIR, "kyc_controlled_its.csv"))
  cat(KYC_CONTROL[["treated"]], "KYC with", KYC_CONTROL[["control"]], "as control\n")
  print(controlled)
}
