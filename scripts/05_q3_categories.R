# 05 - Q3: Do some article categories connect to other categories more than others?
# Is that enough to give players a heuristic for finding their target, and are
# there categories they should avoid?
#
# "Connected" here means links that leave a category: an edge A -> B counts as
# a cross-category link when topic(A) != topic(B).
#
# Outputs:
#   output/tables/q3_category_connectivity.csv     every metric for every category
#   output/tables/q3_category_least_connected.csv  the N least connected categories
#   output/tables/q3_category_link_matrix.csv      links from each category to each other
#   output/tables/q3_category_heuristic.csv        connectivity + how games through each category went
#   output/figures/q3_category_least_connected.png bar chart
#   output/figures/q3_category_most_connected.png  bar chart
source(here::here("R/helpers.R"))
g     <- load_graph()
paths <- load_paths()

N_SHOW <- 5   # how many categories to show in the "most" / "least" charts

#some summary statistics for categories
unique(V(g)$topic)
sum(is.na(V(g)$topic))

dir.create(figure_path(), recursive = TRUE, showWarnings = FALSE)
dir.create(table_path(),  recursive = TRUE, showWarnings = FALSE)

# ---- Article -> category lookup ----
arts <- data.table(article = V(g)$name, topic = V(g)$topic)
arts <- arts[!is.na(topic) & nzchar(topic)]
cat("Articles with a category:", nrow(arts), "of", vcount(g), "\n")

# ---- Edge list with the category at each end ----
el <- as.data.table(as_edgelist(g, names = TRUE))
setnames(el, c("from", "to"))
el[, from_topic := arts$topic[match(from, arts$article)]]
el[, to_topic   := arts$topic[match(to,   arts$article)]]
el <- el[!is.na(from_topic) & !is.na(to_topic)]
el[, cross := from_topic != to_topic]

# Category-to-category link counts (rows = source, columns = destination)
link_mat <- el[, .N, by = .(from_topic, to_topic)]
fwrite(dcast(link_mat, from_topic ~ to_topic, value.var = "N", fill = 0),
       table_path("q3_category_link_matrix.csv"))

# ---- Connectivity per category ----
n_art <- arts[, .(n_articles = .N), by = topic]

out_stats <- el[, .(out_links = .N, cross_out = sum(cross)), by = .(topic = from_topic)]
in_stats  <- el[, .(in_links  = .N, cross_in  = sum(cross)), by = .(topic = to_topic)]

# How many other categories does each category link out to?
partners <- el[cross == TRUE, .N, by = .(topic = from_topic, to_topic)]
partners[, share := N / sum(N), by = topic]
partner_stats <- partners[, .(n_partner_cats  = .N,
                              n_major_partners = sum(share >= 0.05)), by = topic]

cat_stats <- Reduce(function(a, b) merge(a, b, by = "topic", all.x = TRUE),
                    list(n_art, out_stats, in_stats, partner_stats))
for (col in c("out_links", "cross_out", "in_links", "cross_in",
              "n_partner_cats", "n_major_partners")) {
  set(cat_stats, which(is.na(cat_stats[[col]])), col, 0)
}

cat_stats[, `:=`(
  # Per article, so large categories don't win just by being large
  cross_per_article  = (cross_out + cross_in) / n_articles,
  pct_cross_out      = cross_out / out_links,
  pct_cross_in       = cross_in  / in_links,
  # If links ignored categories, this share of links would leave the category
  expected_pct_cross = 1 - n_articles / sum(n_articles)
)]
# > 1: links leave the category more often than chance; < 1: category is insular
cat_stats[, cross_ratio := pct_cross_out / expected_pct_cross]

# ---- Most / least connected ----
# Main ranking: cross-category links (in + out) per article
setorder(cat_stats, -cross_per_article)
most  <- head(cat_stats, N_SHOW)
least <- tail(cat_stats, N_SHOW)[order(cross_per_article)]

fwrite(cat_stats, table_path("q3_category_connectivity.csv"))
fwrite(least[, .(topic, n_articles, cross_out, cross_in, cross_per_article,
                 pct_cross_out, cross_ratio, n_major_partners)],
       table_path("q3_category_least_connected.csv"))
print(cat_stats[, .(topic, n_articles, cross_per_article, pct_cross_out,
                    cross_ratio, n_major_partners)])

bar_plot <- function(d, title, fill, descending = FALSE) {
  d <- copy(d)
  d[, ord := if (descending) -cross_per_article else cross_per_article]
  ggplot(d, aes(x = reorder(topic, ord), y = cross_per_article)) +
    geom_col(fill = fill) +
    coord_flip() +
    labs(title = title,
         x = NULL,
         y = "Cross-category links per article (in + out)") +
    theme_minimal(base_size = 12)
}
ggsave(figure_path("q3_category_least_connected.png"),
       bar_plot(least, paste("The", N_SHOW, "least connected categories"),
                "#C0504D", descending = TRUE),
       width = 7, height = 4, dpi = 300)
ggsave(figure_path("q3_category_most_connected.png"),
       bar_plot(most, paste("The", N_SHOW, "most connected categories"), "#4F81BD"),
       width = 7, height = 4, dpi = 300)

# ---- Games: where do players go, and does it help? ----
fin   <- paths[finished == TRUE]
clean <- lapply(fin$steps, function(s) s[s != "<"])
clean <- clean[lengths(clean) >= 2]

games <- data.table(
  start    = vapply(clean, function(s) s[1], character(1)),
  target   = vapply(clean, function(s) s[length(s)], character(1)),
  n_clicks = lengths(clean) - 1L,
  mid      = lapply(clean, function(s)
    if (length(s) > 2) s[2:(length(s) - 1)] else character(0))
)

# Where players actually spend their clicks (waypoints only), per category
mid_topic <- arts$topic[match(unlist(games$mid), arts$article)]
cat_use <- data.table(topic = mid_topic)[!is.na(topic), .(waypoint_visits = .N), by = topic]
cat_stats <- merge(cat_stats, cat_use, by = "topic", all.x = TRUE)
cat_stats[is.na(waypoint_visits), waypoint_visits := 0L]
cat_stats[, visits_per_article := waypoint_visits / n_articles]
# > 1: players visit this category more than its share of articles would suggest
cat_stats[, use_ratio := (waypoint_visits / sum(waypoint_visits)) /
            (n_articles / sum(n_articles))]

rho <- cor(cat_stats$cross_per_article, cat_stats$visits_per_article,
           method = "spearman")
cat("\nSpearman: connectivity vs waypoint visits per article =", round(rho, 3), "\n")

# Shortest possible path for each game (same setup as Q1)
starts  <- unique(games$start)
targets <- unique(games$target)
D <- distances(g, v = starts, to = targets, mode = "out")
games[, shortest := D[cbind(start, target)]]
games <- games[is.finite(shortest) & shortest >= 2]
games[, excess := n_clicks - shortest]

# Categories each game passed through (excluding start and target)
games[, mid_topics := lapply(mid, function(x) unique(na.omit(arts$topic[match(x, arts$article)])))]

# ---- Games through each category vs games that avoid it ----
cat_effect <- rbindlist(lapply(cat_stats$topic, function(tp) {
  thru <- vapply(games$mid_topics, function(x) tp %in% x, logical(1))
  fit  <- lm(n_clicks ~ thru + shortest, data = games)
  data.table(
    topic               = tp,
    n_through           = sum(thru),
    mean_excess_through = mean(games$excess[thru]),
    mean_excess_avoid   = mean(games$excess[!thru]),
    # clicks gained (-) or lost (+) by passing through, after controlling
    # for how far apart start and target are
    adj_diff_clicks     = unname(coef(fit)["thruTRUE"])
  )
}))
heuristic <- merge(cat_stats, cat_effect, by = "topic")[order(-cross_per_article)]
fwrite(heuristic, table_path("q3_category_heuristic.csv"))
print(heuristic[, .(topic, cross_per_article, use_ratio, n_through,
                    mean_excess_through, mean_excess_avoid, adj_diff_clicks)])

# Do more connected categories lead to shorter games? (few categories, so low power)
print(cor.test(heuristic$cross_per_article, heuristic$adj_diff_clicks,
               method = "spearman", exact = FALSE))

