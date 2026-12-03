undirected_weighted <- function(g) {
  as_undirected(g, mode = "collapse", edge.attr.comb = list(weight = "sum", "ignore"))
}

louvain <- function(g, seed = RANDOM_SEED) {
  set.seed(seed)
  membership(cluster_louvain(undirected_weighted(g)))
}

infomap <- function(g, seed = RANDOM_SEED) {
  set.seed(seed)
  membership(cluster_infomap(g, e.weights = E(g)$weight, modularity = FALSE))
}

community_modularity <- function(g, membership) {
  ug <- undirected_weighted(g)
  modularity(ug, membership, weights = E(ug)$weight)
}

normalized_mutual_information <- function(membership, labels) {
  compare(as.integer(membership), as.integer(labels) + 1L, method = "nmi")
}

purity <- function(membership, labels) {
  sum(tapply(labels, membership, function(x) max(sum(x), sum(!x)))) / length(labels)
}

wash_share_of_community <- function(membership, labels) ave(as.numeric(labels), membership)

community_isolation <- function(g, membership) {
  ug <- undirected_weighted(g)
  ends <- ends(ug, E(ug), names = FALSE)
  internal <- membership[ends[, 1]] == membership[ends[, 2]]
  inside <- tapply(E(ug)$weight[internal], factor(membership[ends[internal, 1]], levels = unique(membership)), sum)
  total <- tapply(strength(ug), factor(membership, levels = unique(membership)), sum)
  isolation <- fcoalesce(as.numeric(2 * inside / total), 0)
  isolation[match(membership, unique(membership))]
}

partition_summary <- function(g, membership, labels) {
  share <- wash_share_of_community(membership, labels)
  isolation <- community_isolation(g, membership)
  data.table(
    communities = uniqueN(membership),
    modularity = community_modularity(g, membership),
    nmi = normalized_mutual_information(membership, labels),
    purity = purity(membership, labels),
    wash_purity = mean(share[labels]),
    wash_majority_share = mean(share[labels] >= 0.5),
    wash_communities = uniqueN(membership[labels]),
    wash_isolation = mean(isolation[labels]),
    organic_isolation = mean(isolation[!labels])
  )
}

LABEL_SETS <- c(multi_account = FALSE, with_self_trades = TRUE)

token_communities <- function(g, member_sets) {
  partitions <- list(louvain = louvain(g), infomap = infomap(g))
  rbindlist(lapply(names(member_sets), function(set) {
    labels <- V(g)$name %chin% member_sets[[set]]
    rbindlist(lapply(names(partitions), function(method) {
      cbind(labels = set, method = method, wash_accounts = sum(labels), partition_summary(g, partitions[[method]], labels))
    }))
  }))
}

wash_members_by_token <- function(labelled, include_self_trades = FALSE) {
  chosen <- if (include_self_trades) labelled[wash | self_trade] else labelled[wash == TRUE]
  members <- chosen[, .(account = c(seller, buyer)), by = token]
  split(members$account, members$token)
}

isolation_comparison <- function(accounts, population) {
  wash <- accounts[wash == TRUE]
  organic <- accounts[wash == FALSE]
  data.table(
    population = population, n_wash = nrow(wash), n_organic = nrow(organic),
    wash_isolation = mean(wash$isolation), organic_isolation = mean(organic$isolation),
    median_wash_community_size = median(wash$community_size),
    median_organic_community_size = median(organic$community_size),
    wilcoxon_p = suppressWarnings(wilcox.test(wash$isolation, organic$isolation)$p.value)
  )
}

account_communities <- function(g) {
  membership <- louvain(g)
  data.table(
    account = V(g)$name,
    community = membership,
    community_size = as.vector(table(membership)[as.character(membership)]),
    isolation = community_isolation(g, membership)
  )
}

# token graphs are the ones with multi-account wash trades; tokens with only self-trades are not partitioned
community_table <- function(exchange) {
  labelled <- load_labels(exchange, c("token", "seller", "buyer", "wash", "self_trade"))
  member_sets <- lapply(LABEL_SETS, wash_members_by_token, labelled = labelled)
  edges <- load_edges(exchange, "token")
  tokens <- rbindlist(lapply(names(member_sets$multi_account), function(token) {
    g <- token_graph(edges, token)
    cbind(token = token, nodes = vcount(g), token_communities(g, lapply(member_sets, `[[`, token)))
  }))

  g <- account_graph(load_edges(exchange, "account"))
  accounts <- account_communities(g)
  overall <- rbindlist(lapply(names(LABEL_SETS), function(set) {
    wash <- accounts$account %chin% wash_accounts(labelled, include_self_trades = LABEL_SETS[[set]])
    cbind(scope = "account graph", labels = set, method = "louvain", partition_summary(g, accounts$community, wash))
  }))

  scored <- copy(accounts)[, `:=`(
    trades = strength(g, mode = "all", loops = FALSE),
    wash = account %chin% wash_accounts(labelled),
    self_trader = account %chin% labelled[self_trade == TRUE, seller]
  )]
  multi <- scored[self_trader == FALSE | wash == TRUE]
  isolation <- rbind(
    isolation_comparison(multi, "all accounts"),
    isolation_comparison(multi[trades >= ACTIVE_ACCOUNT_MIN_TRADES], paste0("accounts with >= ", ACTIVE_ACCOUNT_MIN_TRADES, " trades")),
    isolation_comparison(activity_matched(multi, "trades"), "accounts matched on trades"),
    isolation_comparison(copy(scored)[, wash := wash | self_trader], "all accounts with self-trades")
  )
  list(tokens = tokens, accounts = accounts, overall = overall, isolation = isolation)
}
