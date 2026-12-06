# 03 - Q1: Which centrality metrics best identify waypoint hubs?
# Degree, PageRank, HITS, eigenvector, Katz, betweenness, closeness.
# Does routing through top hubs shorten paths?
#
# A "waypoint hub" is measured from the human games: how often an article is
# clicked through on the way to a target (excluding the start and target).
#
# Outputs:
#   output/tables/centrality.csv               every measure for every article
#   output/tables/centrality_top10.csv         top 10 articles per measure
#   output/tables/centrality_vs_usage.csv      Spearman correlation with waypoint usage
#   output/tables/q1_hub_routing_observed.csv  hub routing through different measures observed in human tests
#   output/tables/q1_hub_routing_detour.csv    hub routing through different measures on shortest paths
#   output/figures/q1_hub-detour_by_k.png      shows pct on shortest path, mean detour through shortest hub, and games where there is a hub route
#   output/figures/q1_centrality_spearman_bar  shows spearman correlation on a bar chart
source(here::here("R/helpers.R"))
g     <- load_graph()
paths <- load_paths()

# ---- Centrality measures ----
ev  <- eigen_centrality(g, directed = TRUE)
lambda_max <- ev$value

katz_alpha <- 0.85 / lambda_max

hits <- hits_scores(g)

cent <- data.table(
  article     = V(g)$name,
  title       = V(g)$title,
  topic       = V(g)$topic,
  in_degree   = degree(g, mode = "in"),
  out_degree  = degree(g, mode = "out"),
  pagerank    = page_rank(g)$vector,
  hub         = hits$hub,
  authority   = hits$authority,
  eigenvector = ev$vector,
  katz        = alpha_centrality(g, alpha = katz_alpha, exo = 1),
  betweenness = betweenness(g, directed = TRUE),
  closeness_out = harmonic_centrality(g, mode = "out", normalized = TRUE),
  closeness_in  = harmonic_centrality(g, mode = "in",  normalized = TRUE)
)
measures <- setdiff(names(cent), c("article", "title", "topic"))

# ---- Waypoint usage from human games ----
# Count each article's appearances between start and target in finished games.
# Back-clicks ("<") are dropped.
fin <- paths[finished == TRUE]
waypoints <- unlist(lapply(fin$steps, function(s) {
  s <- s[s != "<"]
  if (length(s) > 2) s[2:(length(s) - 1)] else character(0)
}))
usage <- data.table(article = waypoints)[, .(usage = .N), by = article]
cent <- merge(cent, usage, by = "article", all.x = TRUE)
cent[is.na(usage), usage := 0L]

fwrite(cent[order(-usage)], table_path("centrality.csv"))

# ---- Top 10 per measure ----
top10 <- rbindlist(lapply(c(measures, "usage"), function(m) {
  cent[order(-get(m))][1:10, .(measure = m, rank = 1:10, title, value = get(m))]
}))
fwrite(top10, table_path("centrality_top10.csv"))

# ---- Which measure best predicts waypoint usage? ----
# Spearman correlation with usage, plus how many of each measure's
# top 50 are also in the top 50 most-used waypoints.
top_usage <- cent[order(-usage)][1:50, article]
compare <- rbindlist(lapply(measures, function(m) data.table(
  measure       = m,
  spearman      = cor(cent[[m]], cent$usage, method = "spearman"),
  top50_overlap = length(intersect(cent[order(-get(m))][1:50, article], top_usage))
)))[order(-spearman)]
fwrite(compare, table_path("centrality_vs_usage.csv"))
print(compare)

# ---- Does routing through top hubs shorten paths? ----
# A) Observed: do games that pass through a top-k hub finish in fewer clicks?
# B) Structural: how much longer is the best route via a top-k hub than the
#    shortest route? (No human behaviour involved.)
#
# Hubs are defined from graph measures only, NOT from usage, because usage
# comes from these same games and would make the comparison circular.

# Per-game table (finished games, back-clicks removed)
fin   <- paths[finished == TRUE]
clean <- lapply(fin$steps, function(s) s[s != "<"])
clean <- clean[lengths(clean) >= 2]

games <- data.table(
  start    = vapply(clean, function(s) s[1], character(1)),
  target   = vapply(clean, function(s) s[length(s)], character(1)),
  n_clicks = lengths(clean) - 1L,   # forward clicks only; back-clicks not counted
  mid      = lapply(clean, function(s)   # articles strictly between start and target
    if (length(s) > 2) s[2:(length(s) - 1)] else character(0))
)

# Shortest possible path for each game's start -> target pair
starts  <- unique(games$start)
targets <- unique(games$target)
D <- distances(g, v = starts, to = targets, mode = "out")
games[, shortest := D[cbind(start, target)]]

# Keep reachable pairs where at least one intermediate article is possible,
# otherwise a game can't pass through a hub by construction
games <- games[is.finite(shortest) & shortest >= 2]
games[, excess := n_clicks - shortest]   # clicks beyond the optimum

hub_measures <- c("pagerank", "in_degree", "betweenness")
ks   <- c(10, 25, 50, 100)
grid <- CJ(measure = hub_measures, k = ks, sorted = FALSE)

# ---- A) Observed: games through a hub vs. games that avoid all hubs ----
observed <- rbindlist(lapply(seq_len(nrow(grid)), function(i) {
  m <- grid$measure[i]; k <- grid$k[i]
  hubs <- cent[order(-get(m))][1:k, article]
  thru <- vapply(games$mid, function(x) any(x %in% hubs), logical(1))
  
  # Adjust for how far apart start and target are
  fit  <- lm(n_clicks ~ thru + shortest, data = games)
  wt   <- wilcox.test(games$n_clicks[thru], games$n_clicks[!thru], exact = FALSE)
  
  data.table(
    measure          = m,
    k                = k,
    n_through        = sum(thru),
    n_avoid          = sum(!thru),
    median_clicks_through = median(games$n_clicks[thru]),
    median_clicks_avoid   = median(games$n_clicks[!thru]),
    mean_excess_through   = mean(games$excess[thru]),
    mean_excess_avoid     = mean(games$excess[!thru]),
    adj_diff_clicks  = unname(coef(fit)["thruTRUE"]),  # clicks, after controlling for shortest path
    wilcox_p         = wt$p.value
  )
}))
fwrite(observed, table_path("q1_hub_routing_observed.csv"))
print(observed)

# ---- B) Structural: detour cost of forcing a route through a hub ----
# For each game: min over hubs h of d(start, h) + d(h, target), compared with
# the unconstrained shortest path. Hubs that are the start/target are skipped.
detour <- rbindlist(lapply(seq_len(nrow(grid)), function(i) {
  m <- grid$measure[i]; k <- grid$k[i]
  hubs <- cent[order(-get(m))][1:k, article]
  S2H  <- distances(g, v = starts, to = hubs,    mode = "out")  # start -> hub
  H2T  <- distances(g, v = hubs,   to = targets, mode = "out")  # hub -> target
  
  via <- vapply(seq_len(nrow(games)), function(j) {
    ok <- hubs != games$start[j] & hubs != games$target[j]
    min(S2H[games$start[j], ok] + H2T[ok, games$target[j]])
  }, numeric(1))
  
  d <- via - games$shortest
  data.table(
    measure         = m,
    k               = k,
    pct_reachable   = mean(is.finite(d)),
    pct_on_shortest = mean(d == 0, na.rm = TRUE),   # a hub already sits on a shortest path
    mean_detour     = mean(d[is.finite(d)]),
    median_detour   = median(d[is.finite(d)])
  )
}))
fwrite(detour, table_path("q1_hub_routing_detour.csv"))
print(detour)

# ---- Plot: hub detour by k ----
detour <- fread(table_path("q1_hub_routing_detour.csv"))

# Show the share columns as percentages
detour[, `:=`(pct_on_shortest = 100 * pct_on_shortest,
              pct_reachable   = 100 * pct_reachable)]

plot_dt <- melt(detour,
                id.vars       = c("measure", "k"),
                measure.vars  = c("pct_on_shortest", "mean_detour", "pct_reachable"),
                variable.name = "metric",
                value.name    = "value")
plot_dt[, metric := factor(metric,
                           levels = c("pct_on_shortest", "mean_detour", "pct_reachable"),
                           labels = c("Games with a hub on a shortest path (%)",
                                      "Mean detour through a hub (extra clicks)",
                                      "Games where a hub route exists (%)"))]

p_detour <- ggplot(plot_dt, aes(x = k, y = value, colour = measure)) +
  geom_line(linewidth = 0.9) +
  geom_point(size = 2) +
  facet_wrap(~metric, ncol = 1, scales = "free_y") +
  scale_x_continuous(breaks = sort(unique(detour$k))) +
  labs(title  = "Does routing through top hubs cost extra clicks?",
       x      = "Number of top hubs (k)",
       y      = NULL,
       colour = "Hub measure") +
  theme_minimal(base_size = 12) +
  theme(legend.position = "bottom")

ggsave(figure_path("q1_hub_detour_by_k.png"), p_detour,
       width = 7, height = 8, dpi = 300)

# --- Plot: spearman correlation by measure ---

cmp <- fread(table_path("centrality_vs_usage.csv"))
cmp[, tier := fifelse(measure %in% c("out_degree", "closeness_out", "hub"),
                      "Outgoing-focused", "Incoming-focused")]

p_spear <- ggplot(cmp, aes(x = reorder(measure, spearman), y = spearman, fill = tier)) +
  geom_col() +
  geom_text(aes(label = round(spearman, 2)), hjust = -0.15, size = 3.5) +
  coord_flip() +
  scale_y_continuous(limits = c(0, 1), expand = expansion(mult = c(0, 0.05))) +
  scale_fill_manual(values = c("Incoming-focused" = "#4F81BD",
                               "Outgoing-focused" = "#C0504D")) +
  labs(title = "How well each centrality measure predicts waypoint usage",
       x = NULL,
       y = "Spearman correlation with waypoint usage",
       fill = NULL) +
  theme_minimal(base_size = 12) +
  theme(legend.position = "bottom")

ggsave(figure_path("q1_centrality_spearman_bar.png"), p_spear,
       width = 7, height = 4.5, dpi = 300)