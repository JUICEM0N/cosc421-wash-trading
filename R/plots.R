INK <- list(primary = "#0b0b0b", secondary = "#52514e", muted = "#898781", grid = "#e1e0d9",
            axis = "#c3c2b7", surface = "#fcfcfb")
GROUP_COLOURS <- c("Other accounts" = "#2a78d6", "Wash-trading accounts" = "#eb6834")
TOKEN_COLOURS <- c("Tokens without wash trades" = "#2a78d6", "Tokens with wash trades" = "#eb6834")
DENSITY_RAMP <- c("#cde2fb", "#104281")
KYC_PANELS <- c(
  reciprocity = "Reciprocity",
  clustering = "Clustering coefficient",
  modularity = "Modularity (Louvain)",
  wash_trade_share = "Wash trade share of trades"
)
MATCHED_PANELS <- c(
  trades_per_partner = "Trades per partner",
  reciprocity = "Reciprocity",
  coreness = "Coreness",
  pagerank = "PageRank",
  betweenness = "Betweenness (max over tokens)",
  isolation = "Community isolation (mean)"
)
MONTHLY_PANELS <- c(
  trades = "Trades",
  density = "Density",
  reciprocity = "Reciprocity",
  largest_scc_share = "Largest SCC share of accounts",
  modularity = "Modularity (Louvain)",
  clustering = "Clustering coefficient",
  wash_usd_share = "Wash trade share of USD volume",
  self_trade_usd_share = "Self-trade share of USD volume"
)
SCORE_COLOURS <- c("Uses trades per partner or label-derived features" = "#eb6834", "Other features" = "#2a78d6",
                   "Baseline" = "#898781")
DETECTION_SCORES <- data.table(
  score = c("logit_full", "logit_no_label_derived", "only_trades_per_partner", "logit_no_label_derived_or_tpp",
            "logit_activity_only", "logit_structure_only", "trade_count_baseline"),
  label = c("All features", "Without reciprocity and SCC membership", "Trades per partner alone",
            "Without those and trades per partner", "Trades, volume and tokens", "Isolation, coreness and betweenness",
            "Trade count"),
  group = names(SCORE_COLOURS)[c(1, 1, 1, 2, 2, 2, 3)]
)

theme_report <- function() {
  theme_minimal(base_size = 9) +
    theme(
      plot.background = element_rect(fill = INK$surface, colour = NA),
      panel.grid.major = element_line(colour = INK$grid, linewidth = 0.25),
      panel.grid.minor = element_blank(),
      axis.line = element_line(colour = INK$axis, linewidth = 0.3),
      axis.text = element_text(colour = INK$muted),
      axis.title = element_text(colour = INK$secondary),
      plot.title = element_text(colour = INK$primary, face = "bold"),
      plot.subtitle = element_text(colour = INK$secondary),
      plot.caption = element_text(colour = INK$muted, hjust = 0),
      legend.position = "top",
      legend.justification = "left",
      legend.title = element_blank(),
      legend.text = element_text(colour = INK$secondary),
      strip.text = element_text(colour = INK$primary, face = "bold", hjust = 0)
    )
}

save_figure <- function(plot, path, width = 6.5, height = 4) {
  ggsave(path, plot, width = width, height = height, dpi = 200, bg = INK$surface)
  path
}

label_share <- function(x) paste0(trimws(formatC(x * 100, format = "fg", digits = 2)), "%")

account_group <- function(wash)factor(ifelse(wash, "Wash-trading accounts", "Other accounts"), levels = names(GROUP_COLOURS))

complementary_cdf <- function(values) {
  sorted <- sort(values)
  levels <- unique(sorted)
  data.table(value = levels, share = 1 - (match(levels, sorted) - 1) / length(sorted))
}

degree_distribution <- function(accounts, path, exchange) {
  ccdf <- accounts[, complementary_cdf(partners), by = .(group = account_group(wash))]
  plot <- ggplot(ccdf, aes(value, share, colour = group)) +
    geom_step(linewidth = 0.7) +
    scale_x_log10(labels = scales::label_comma()) +
    scale_y_log10(labels = label_share) +
    scale_colour_manual(values = GROUP_COLOURS) +
    labs(title = paste(exchange, "trading partners per account"),
         subtitle = "Share of accounts with at least this many distinct partners",
         x = "Distinct trading partners", y = "Share of accounts") +
    theme_report()
  save_figure(plot, path)
}

strength_vs_degree <- function(accounts, path, exchange) {
  organic <- accounts[wash == FALSE]
  wash <- accounts[wash == TRUE]
  plot <- ggplot(mapping = aes(partners, trades)) +
    geom_bin_2d(data = organic, bins = 60) +
    scale_fill_gradient(low = DENSITY_RAMP[1], high = DENSITY_RAMP[2], trans = "log10",
                        labels = scales::label_comma(), name = "Other accounts") +
    geom_abline(slope = 1, intercept = 0, colour = INK$muted, linewidth = 0.3) +
    geom_point(data = wash, aes(shape = "Wash-trading accounts"), fill = GROUP_COLOURS[["Wash-trading accounts"]],
               colour = INK$surface, size = 2, stroke = 0.5) +
    scale_shape_manual(values = 21, name = NULL) +
    scale_x_log10(labels = scales::label_comma()) +
    scale_y_log10(labels = scales::label_comma()) +
    annotate("text", x = 300, y = 120, label = "1 trade per partner", hjust = 0, vjust = 1,
             colour = INK$muted, size = 2.6) +
    labs(title = paste(exchange, "trades against trading partners"),
         subtitle = "Wash traders make many trades with few partners",
         x = "Distinct trading partners", y = "Trades") +
    theme_report() +
    theme(legend.title = element_text(colour = INK$secondary, size = 8))
  save_figure(plot, path)
}

reciprocity_vs_null <- function(tokens, path, exchange) {
  data <- tokens[!is.na(reciprocity_null_mean)]
  data[, group := factor(ifelse(has_wash, "Tokens with wash trades", "Tokens without wash trades"),
                         levels = names(TOKEN_COLOURS))]
  plot <- ggplot(data[order(group)], aes(reciprocity_null_mean, reciprocity, fill = group)) +
    geom_abline(slope = 1, intercept = 0, colour = INK$muted, linewidth = 0.3) +
    geom_point(shape = 21, colour = INK$surface, size = 1.8, stroke = 0.4) +
    scale_fill_manual(values = TOKEN_COLOURS) +
    scale_x_sqrt(labels = scales::label_percent()) +
    scale_y_sqrt(labels = scales::label_percent()) +
    labs(title = paste(exchange, "reciprocity against degree-preserving random networks"),
         subtitle = paste0("One point per token with at least ", NULL_MODEL_MIN_TRADES,
                           " trades; points above the line are more reciprocal than chance"),
         x = paste("Mean reciprocity of", NULL_MODEL_COPIES, "rewired copies"), y = "Observed reciprocity") +
    theme_report()
  save_figure(plot, path)
}

wash_neighbourhood <- function(graph, wash_members, max_partners = 20) {
  wash <- intersect(V(graph)$name, wash_members)
  edges <- as.data.table(as_data_frame(graph))[from %chin% wash | to %chin% wash]
  edges[, partner := fifelse(from %chin% wash, to, from)]
  partners <- edges[!partner %chin% wash, .(trades = sum(weight)), by = partner][order(-trades)]
  kept <- edges[partner %chin% c(wash, head(partners$partner, max_partners))]
  graph_from_data_frame(kept[, !"partner"], directed = TRUE)
}

token_network <- function(graph, wash_members, path, exchange, token, max_partners = 20) {
  g <- wash_neighbourhood(graph, wash_members, max_partners)
  wash <- V(g)$name %chin% wash_members
  V(g)$group <- account_group(wash)
  pairs <- ends(g, E(g), names = FALSE)
  E(g)$internal <- wash[pairs[, 1]] & wash[pairs[, 2]]
  set.seed(RANDOM_SEED)
  plot <- ggraph(g, layout = "stress") +
    geom_edge_fan(aes(edge_width = log10(weight + 1), edge_colour = internal), alpha = 0.8,
                  arrow = arrow(length = unit(1.3, "mm"), type = "closed"), end_cap = circle(2, "mm"),
                  show.legend = FALSE) +
    scale_edge_width(range = c(0.2, 2.4)) +
    scale_edge_colour_manual(values = c("TRUE" = GROUP_COLOURS[["Wash-trading accounts"]], "FALSE" = INK$axis)) +
    geom_node_point(aes(fill = group), shape = 21, size = 3.4, colour = INK$surface, stroke = 0.5) +
    scale_fill_manual(values = GROUP_COLOURS) +
    labs(title = paste(exchange, "wash-trading accounts and their trading partners"),
         subtitle = paste0("Token ", substr(token, 1, 10), "..., edge width shows trades, orange edges join two ",
                           "wash-trading accounts"),
         caption = paste("Only trades that involve a wash-trading account are shown, and only the", max_partners,
                         "partners that trade most with them")) +
    theme_report() +
    theme(axis.line = element_blank(), axis.text = element_blank(), axis.title = element_blank(),
          panel.grid.major = element_blank()) +
    guides(fill = guide_legend(override.aes = list(size = 3)))
  save_figure(plot, path, width = 6.5, height = 5.5)
}

monthly_metrics_plot <- function(monthly, path, exchange) {
  data <- melt(monthly, id.vars = "month", measure.vars = names(MONTHLY_PANELS), variable.name = "metric")
  data[, `:=`(date = as.IDate(paste0(month, "-01")), metric = factor(MONTHLY_PANELS[as.character(metric)], levels = MONTHLY_PANELS))]
  kyc <- as.IDate(paste0(KYC_MONTH, "-01"))
  boom <- as.Date(paste0(BOOM_MONTH, "-01"))
  boom <- as.IDate(c(seq(boom, by = "-1 month", length.out = 2)[2], seq(boom, by = "2 months", length.out = 2)[2] - 1))
  plot <- ggplot(data, aes(date, value)) +
    annotate("rect", xmin = boom[1], xmax = boom[2], ymin = -Inf, ymax = Inf, fill = INK$grid, alpha = 0.7) +
    geom_vline(xintercept = kyc, colour = INK$muted, linewidth = 0.3) +
    geom_line(colour = GROUP_COLOURS[["Other accounts"]], linewidth = 0.7) +
    facet_wrap(~metric, ncol = 2, scales = "free_y") +
    scale_x_date(date_breaks = "1 year", date_labels = "%Y") +
    scale_y_continuous(labels = scales::label_number(big.mark = ",", drop0trailing = TRUE)) +
    labs(title = paste(exchange, "network structure by month"),
         subtitle = paste0("Shaded: late-2017 market peak, Nov 2017 to Jan 2018\nLine: IDEX identity checks (KYC), July 2019",
                           if (exchange != KYC_CONTROL[["treated"]]) ", shown for comparison"),
         x = NULL, y = NULL) +
    theme_report()
  save_figure(plot, path, width = 6.5, height = 7.5)
}

kyc_comparison_plot <- function(series, path) {
  data <- rbindlist(lapply(names(series), function(role) {
    melt(series[[role]][, c("month", names(KYC_PANELS)), with = FALSE], id.vars = "month",
         variable.name = "metric")[, exchange := paste0(KYC_CONTROL[[role]], if (role == "control") " (control)")]
  }))
  data <- data[month %chin% intersect(series$treated$month, series$control$month)]
  data[, `:=`(date = as.IDate(paste0(month, "-01")), metric = factor(KYC_PANELS[as.character(metric)], levels = KYC_PANELS))]
  colours <- setNames(c(GROUP_COLOURS[["Other accounts"]], INK$muted), unique(data$exchange))
  kyc <- as.IDate(paste0(KYC_MONTH, "-01"))
  window <- as.IDate(c(seq(as.Date(kyc), by = paste(-ITS_WINDOW_MONTHS, "months"), length.out = 2)[2],
                       seq(as.Date(kyc), by = paste(ITS_WINDOW_MONTHS, "months"), length.out = 2)[2]))
  plot <- ggplot(data, aes(date, value, colour = exchange, linetype = exchange)) +
    annotate("rect", xmin = window[1], xmax = window[2], ymin = -Inf, ymax = Inf, fill = INK$grid, alpha = 0.5) +
    geom_vline(xintercept = kyc, colour = INK$muted, linewidth = 0.3) +
    geom_line(linewidth = 0.7) +
    facet_wrap(~metric, ncol = 2, scales = "free_y") +
    scale_colour_manual(values = colours) +
    scale_linetype_manual(values = setNames(c("solid", "22"), names(colours))) +
    scale_x_date(date_breaks = "1 year", date_labels = "%Y") +
    labs(title = paste(KYC_CONTROL[["treated"]], "KYC rollout against", KYC_CONTROL[["control"]]),
         subtitle = paste0("Vertical line marks July 2019; the shaded ", ITS_WINDOW_MONTHS,
                           " months either side are the ones the controlled time series uses"),
         x = NULL, y = NULL) +
    theme_report()
  save_figure(plot, path, width = 6.5, height = 5)
}

label_sensitivity_plot <- function(sensitivity, path, exchange) {
  data <- copy(sensitivity)[, `:=`(
    threshold = factor(threshold),
    margin = factor(label_share(margin), levels = label_share(sort(unique(margin)))),
    label = paste0(scales::label_comma()(wash_accounts), " accounts\n", label_share(account_jaccard), " overlap"),
    ink = ifelse(account_jaccard > 0.4, INK$surface, INK$primary)
  )]
  plot <- ggplot(data, aes(margin, threshold, fill = account_jaccard)) +
    geom_tile(colour = INK$surface, linewidth = 1.5) +
    geom_text(aes(label = label, colour = ink), size = 2.6, lineheight = 0.95) +
    scale_colour_identity() +
    scale_fill_gradient(low = DENSITY_RAMP[1], high = DENSITY_RAMP[2], limits = c(0, 1), labels = scales::label_percent(),
                        name = "Overlap with the baseline wash accounts") +
    labs(title = paste(exchange, "wash-trading accounts under other labelling settings"),
         subtitle = paste0("Baseline is an SCC threshold of ", SCC_THRESHOLD, " and a position margin of ",
                           label_share(POSITION_MARGIN), ";\noverlap is the Jaccard index of the two account sets"),
         x = "Position margin", y = "SCC threshold") +
    theme_report() +
    theme(panel.grid.major = element_blank(), axis.line = element_blank(),
          legend.title = element_text(colour = INK$secondary, size = 8)) +
    guides(fill = guide_colourbar(barwidth = 8, barheight = 0.5, title.position = "top"))
  save_figure(plot, path, width = 6.5, height = 4)
}

matched_comparison_plot <- function(profile, isolation, path, exchange) {
  matched <- "accounts matched on trades"
  medians <- profile[level == "account" & population == matched & metric %chin% names(MATCHED_PANELS),
                     .(metric, wash = median_wash, organic = median_organic)]
  means <- isolation[population == matched, .(metric = "isolation", wash = wash_isolation, organic = organic_isolation)]
  data <- melt(rbind(medians, means), id.vars = "metric", variable.name = "group")
  data[, `:=`(metric = factor(MATCHED_PANELS[metric], levels = MATCHED_PANELS),
              group = account_group(group == "wash"))]
  counts <- profile[level == "account" & population == matched][1]
  plot <- ggplot(data, aes(value, 0)) +
    geom_line(aes(group = metric), colour = INK$axis, linewidth = 0.6) +
    geom_point(aes(fill = group), shape = 21, colour = INK$surface, size = 3, stroke = 0.5) +
    facet_wrap(~metric, ncol = 2, scales = "free_x") +
    scale_fill_manual(values = GROUP_COLOURS) +
    scale_x_continuous(labels = scales::label_number(drop0trailing = TRUE, scale_cut = scales::cut_short_scale()),
                       expand = expansion(mult = 0.15)) +
    labs(title = paste(exchange, "wash traders against organic accounts with as many trades"),
         subtitle = paste0("Medians unless noted; each of the ", counts$n_wash, " wash-trading accounts is compared\nwith its ",
                           MATCHED_CONTROLS, " nearest organic accounts by trade count"),
         x = NULL, y = NULL) +
    theme_report() +
    theme(axis.text.y = element_blank(), panel.grid.major.y = element_blank())
  save_figure(plot, path, width = 6.5, height = 4.5)
}

detection_plot <- function(evaluation, path, exchange) {
  data <- DETECTION_SCORES[evaluation[population == "active_accounts"], on = "score", nomatch = NULL]
  data[, `:=`(label = factor(label, levels = rev(DETECTION_SCORES$label)),
              group = factor(group, levels = names(SCORE_COLOURS)))]
  plot <- ggplot(data, aes(average_precision, label, fill = group)) +
    geom_col(width = 0.7) +
    geom_text(aes(label = formatC(average_precision, format = "f", digits = 2)), hjust = -0.2, size = 2.6,
              colour = INK$secondary) +
    scale_fill_manual(values = SCORE_COLOURS) +
    scale_x_continuous(limits = c(0, 1), expand = expansion(mult = c(0, 0.02))) +
    labs(title = paste(exchange, "detection scores"),
         subtitle = paste("Accounts with at least", ACTIVE_ACCOUNT_MIN_TRADES, "trades"),
         x = "Average precision", y = NULL,
         caption = "Logistic models are cross-validated. A random ranking scores below 0.01.") +
    theme_report() +
    guides(fill = guide_legend(nrow = 2))
  save_figure(plot, path, height = 3.8)
}

make_figures <- function(exchange) {
  dir.create(FIGURES_DIR, recursive = TRUE, showWarnings = FALSE)
  accounts <- read_fst(accounts_path(exchange), as.data.table = TRUE)[self_trader == FALSE | wash == TRUE]
  tokens <- fread(table_path(exchange, "token_profiles"))
  monthly <- fread(table_path(exchange, "monthly_metrics"), colClasses = list(character = "month", numeric = "trades"))

  labelled <- load_labels(exchange, c("token", "seller", "buyer", "wash"))
  members <- wash_members_by_token(labelled)
  busiest <- labelled[wash == TRUE, .N, by = token][order(-N)]$token[1]

  c(
    degree_distribution(accounts, figure_path(exchange, "degree_distribution"), exchange),
    strength_vs_degree(accounts, figure_path(exchange, "strength_vs_degree"), exchange),
    reciprocity_vs_null(tokens, figure_path(exchange, "reciprocity_vs_null"), exchange),
    token_network(token_graph(load_edges(exchange, "token"), busiest), members[[busiest]],
                  figure_path(exchange, "token_network"), exchange, busiest),
    monthly_metrics_plot(monthly, figure_path(exchange, "monthly_metrics"), exchange),
    label_sensitivity_plot(fread(table_path(exchange, "label_sensitivity")), figure_path(exchange, "label_sensitivity"), exchange),
    matched_comparison_plot(fread(table_path(exchange, "profile_comparison")), fread(table_path(exchange, "community_isolation")),
                            figure_path(exchange, "matched_comparison"), exchange),
    detection_plot(fread(table_path(exchange, "detection_evaluation")), figure_path(exchange, "detection_scores"), exchange)
  )
}

make_shared_figures <- function() {
  paths <- vapply(KYC_CONTROL, table_path, "", name = "monthly_metrics")
  if (!all(file.exists(paths))) return(character())
  series <- lapply(paths, fread, colClasses = list(character = "month"))
  kyc_comparison_plot(series, file.path(FIGURES_DIR, "kyc_comparison.png"))
}
