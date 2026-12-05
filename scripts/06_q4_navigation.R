# 06 - Q4: Two-phase (hub-first) greedy vs. standard greedy navigation
# Compare path length / success rate between strategies, with humans as the
# baseline, then check whether humans themselves "zoom out" to hubs.
#
# Similarity to the target = depth of the deepest shared category prefix, e.g.
#   subject.Science.Biology.Birds  vs  subject.Science.Biology.Mammals  -> 2
#   (Science, Biology). Articles with several categories take the max.
#
# Standard greedy: if the target is linked, click it; otherwise click the
#   unvisited out-link most similar to the target.
# Hub-first greedy (two-phase, "zoom out then home in"):
#   Phase 1: climb to the unvisited out-link with the highest PageRank until
#            the walker stands on a top-k PageRank hub (or can't climb higher).
#   Phase 2: standard greedy from there.
# Ties in similarity are broken at random.
# A walk fails if it reaches a dead end (no unvisited out-links) or exceeds
# MAX_STEPS clicks.
#
# Test set: SAMPLE_N (source, target) pairs sampled from the human games,
# finished and abandoned, so the human success rate is directly comparable.
#
# Outputs:
#   output/tables/q4_navigation_games.csv    one row per game x strategy
#   output/tables/q4_navigation_summary.csv  success rate, path length, stretch
#   output/tables/q4_paired_tests.csv        hub-first vs greedy, paired tests
#   output/tables/q4_hub_k_sweep.csv         hub-first sensitivity to k
#   output/tables/q4_zoom_out.csv            hub-climbing summary per walker
#   output/figures/q4_success_rate.png
#   output/figures/q4_path_length.png
#   output/figures/q4_zoom_out.png
source(here::here("R/helpers.R"))
g     <- load_graph()
paths <- load_paths()
cats  <- readRDS(processed_path("categories.rds"))

set.seed(421)
SAMPLE_N    <- 5000
MAX_STEPS   <- 50
HUB_K       <- 50
HUB_K_SWEEP <- c(10, 20, 50, 100, 200)
ZOOM_LENGTHS <- 4:7

n       <- vcount(g)
vnames  <- V(g)$name
adj     <- lapply(as_adj_list(g, mode = "out"), as.integer)
out_deg <- degree(g, mode = "out")
pr      <- page_rank(g)$vector
pr_rank <- rank(-pr, ties.method = "first")
pr_pct  <- 100 * rank(pr) / n      # PageRank percentile, 100 = top

# Category similarity:
# For every category prefix (e.g. "Science.Biology") keep the vertex ids that
# have it
cats <- cats[article %in% vnames]
cats[, vid := match(article, vnames)]
prefixes <- cats[, {
  parts <- strsplit(category, ".", fixed = TRUE)[[1]][-1]   # drop "subject"
  .(prefix = vapply(seq_along(parts),
                    function(d) paste(parts[1:d], collapse = "."), character(1)),
    depth  = seq_along(parts))
}, by = .(vid, category)]
prefix_members  <- split(prefixes$vid, prefixes$prefix)
vertex_prefixes <- split(prefixes[, .(prefix, depth)], prefixes$vid)

similarity_to <- function(t) {
  sim <- numeric(n)
  tp <- vertex_prefixes[[as.character(t)]]
  if (is.null(tp)) return(sim)
  for (j in order(tp$depth)) {           # shallow first, deeper overwrites
    sim[prefix_members[[tp$prefix[j]]]] <- tp$depth[j]
  }
  sim
}

# Navigation
# Pick the best neighbour by `score`, with ties broken at random or by out-degree
best_next <- function(nbrs, score, ties) {
  tiebreak <- if (ties == "random") runif(length(nbrs)) else out_deg[nbrs]
  nbrs[order(-score[nbrs], -tiebreak)[1]]
}

navigate <- function(s, t, strategy = c("greedy", "hub_first"),
                     hub_k = HUB_K, ties = c("random", "degree")) {
  strategy <- match.arg(strategy)
  ties <- match.arg(ties)
  sim <- similarity_to(t)
  visited <- logical(n)
  path <- integer(MAX_STEPS + 1)
  cur <- s
  visited[cur] <- TRUE
  path[1] <- cur
  steps <- 0L
  phase1_steps <- 0L
  climbing <- strategy == "hub_first" && pr_rank[s] > hub_k
  done <- function(success, fail = NA_character_) list(
    success = success, steps = steps, phase1 = phase1_steps, fail = fail,
    path = path[seq_len(steps + 1)])

  while (cur != t) {
    if (steps >= MAX_STEPS) return(done(FALSE, "max_steps"))
    nbrs <- adj[[cur]]
    if (t %in% nbrs) {
      nxt <- t
    } else {
      nbrs <- nbrs[!visited[nbrs]]
      if (length(nbrs) == 0) return(done(FALSE, "dead_end"))
      if (climbing) {
        nxt <- best_next(nbrs, pr, ties)
        if (pr[nxt] <= pr[cur]) {        # can't climb, switch to phase 2
          climbing <- FALSE
          nxt <- best_next(nbrs, sim, ties)
        } else {
          phase1_steps <- phase1_steps + 1L
        }
      } else {
        nxt <- best_next(nbrs, sim, ties)
      }
    }
    cur <- nxt
    visited[cur] <- TRUE
    steps <- steps + 1L
    path[steps + 1] <- cur
    if (climbing && pr_rank[cur] <= hub_k) climbing <- FALSE
  }
  done(TRUE)
}

# Route actually taken by a human: undo each back-click ("<")
effective_path <- function(s) {
  stack <- character(length(s))
  top <- 0L
  for (x in s) {
    if (x == "<") top <- top - 1L else { top <- top + 1L; stack[top] <- x }
  }
  stack[seq_len(top)]
}

games <- paths[source %in% vnames & target %in% vnames & source != target]
games <- games[sample(.N, min(SAMPLE_N, .N))]
games[, `:=`(game = .I, s = match(source, vnames), t = match(target, vnames))]

# Shortest path length (optimal) for each pair
uniq_s <- unique(games$s)
uniq_t <- unique(games$t)
dist_mat <- distances(g, v = uniq_s, to = uniq_t, mode = "out")
games[, shortest := dist_mat[cbind(match(s, uniq_s), match(t, uniq_t))]]

# Human clicks: forward clicks only
games[, human_steps := n_clicks - n_backtrack]

message(sprintf("Test set: %d games (%d finished by humans), %d unreachable pairs",
                nrow(games), sum(games$finished), sum(!is.finite(games$shortest))))

run_strategy <- function(strategy, ties = "random", hub_k = HUB_K) {
  res <- lapply(seq_len(nrow(games)), function(i) {
    navigate(games$s[i], games$t[i], strategy, hub_k, ties)
  })
  data.table(game    = games$game,
             success = vapply(res, `[[`, logical(1), "success"),
             steps   = vapply(res, `[[`, integer(1), "steps"),
             phase1  = vapply(res, `[[`, integer(1), "phase1"),
             fail    = vapply(res, `[[`, character(1), "fail"),
             path    = lapply(res, `[[`, "path"))
}

human_runs <- games[, .(game, success = finished, steps = human_steps,
                        phase1 = NA_integer_,
                        fail = fifelse(finished, NA_character_, type),
                        path = lapply(steps, function(s) match(effective_path(s), vnames)))]

runs <- list(
  "Human"                  = human_runs,
  "Greedy"                 = run_strategy("greedy",    "random"),
  "Hub-first greedy"       = run_strategy("hub_first", "random"),
  "Greedy (degree ties)"   = run_strategy("greedy",    "degree"),
  "Hub-first (degree ties)" = run_strategy("hub_first", "degree")
)
strategy_levels <- names(runs)
main_levels <- strategy_levels[1:3]
results <- rbindlist(runs, idcol = "strategy")
results[, strategy := factor(strategy, levels = strategy_levels)]
results <- merge(results, games[, .(game, source, target, shortest)], by = "game")
results[, stretch := fifelse(success & shortest > 0, steps / shortest, NA_real_)]
# Does the route pass through a top-k hub between start and target?
results[, via_hub := vapply(path, function(p) {
  length(p) > 2 && any(pr_rank[p[-c(1, length(p))]] <= HUB_K, na.rm = TRUE)
}, logical(1))]

fwrite(results[order(game, strategy), !"path"], table_path("q4_navigation_games.csv"))

summarise_runs <- function(dt) dt[, .(
  games          = .N,
  success_rate   = mean(success),
  mean_steps     = mean(steps[success]),
  median_steps   = as.numeric(median(steps[success])),
  mean_stretch   = mean(stretch, na.rm = TRUE),
  via_hub_rate   = mean(via_hub[success]),
  dead_end_rate  = mean(fail %in% "dead_end"),
  max_steps_rate = mean(fail %in% "max_steps")
), by = strategy][order(strategy)]

summary_all <- summarise_runs(results)[, subset := "all games"]
# Path-length comparison: only games every strategy finished
solved_by_all <- results[, .(all_ok = all(success)), by = game][all_ok == TRUE, game]
summary_common <- summarise_runs(results[game %in% solved_by_all])[, subset := "solved by all"]
summary_tbl <- rbind(summary_all, summary_common)
fwrite(summary_tbl, table_path("q4_navigation_summary.csv"))
print(summary_tbl)

paired_test <- function(greedy_name, hub_name, label) {
  a <- results[strategy == greedy_name, .(game, ok_g = success, steps_g = steps)]
  b <- results[strategy == hub_name,    .(game, ok_h = success, steps_h = steps)]
  p <- merge(a, b, by = "game")
  both <- p[ok_g & ok_h]
  data.table(
    tie_break          = label,
    games_both_solved  = nrow(both),
    mean_diff_clicks   = mean(both$steps_h - both$steps_g),   # negative = hub-first shorter
    wilcoxon_p         = wilcox.test(both$steps_h, both$steps_g, paired = TRUE)$p.value,
    greedy_only_solved = sum(p$ok_g & !p$ok_h),
    hub_only_solved    = sum(!p$ok_g & p$ok_h),
    mcnemar_p          = mcnemar.test(table(p$ok_g, p$ok_h))$p.value
  )
}
paired_tbl <- rbind(
  paired_test("Greedy", "Hub-first greedy", "random"),
  paired_test("Greedy (degree ties)", "Hub-first (degree ties)", "out-degree")
)
fwrite(paired_tbl, table_path("q4_paired_tests.csv"))
print(paired_tbl)

sweep <- rbindlist(lapply(HUB_K_SWEEP, function(k) {
  r <- run_strategy("hub_first", "random", hub_k = k)
  r <- merge(r, games[, .(game, shortest)], by = "game")
  r[, .(hub_k = k, success_rate = mean(success),
        mean_steps = mean(steps[success]),
        mean_phase1 = mean(phase1),
        mean_stretch = mean((steps / shortest)[success]))]
}))
fwrite(sweep, table_path("q4_hub_k_sweep.csv"))
print(sweep)

# Zoom-out: PageRank along the path
# Humans: every finished game (not just the sample). Algorithms: their
# successful walks on the sample. Only paths of 3+ clicks have an interior.
human_all <- paths[finished == TRUE, .(path = lapply(steps, function(s) {
  match(effective_path(s), vnames)
}))]
zoom_paths <- rbind(
  human_all[, .(walker = "Human", path)],
  results[strategy %in% main_levels[-1] & success == TRUE,
          .(walker = as.character(strategy), path)]
)
zoom_paths <- zoom_paths[vapply(path, function(p) length(p) >= 4 && !anyNA(p), logical(1))]
zoom_paths[, walker := factor(walker, levels = main_levels)]
zoom_paths[, clicks := lengths(path) - 1L]

zoom_tbl <- zoom_paths[, {
  peak <- vapply(path, function(p) which.max(pr[p]), integer(1))
  len  <- lengths(path)
  .(paths              = .N,
    interior_peak_rate = mean(peak > 1 & peak < len),
    peak_rel_position  = mean((peak - 1) / (len - 1)),
    start_pct          = mean(vapply(path, function(p) pr_pct[p[1]], numeric(1))),
    peak_pct           = mean(vapply(path, function(p) max(pr_pct[p]), numeric(1))),
    target_pct         = mean(vapply(path, function(p) pr_pct[p[length(p)]], numeric(1))))
}, by = walker][order(walker)]
fwrite(zoom_tbl, table_path("q4_zoom_out.csv"))
print(zoom_tbl)

profile <- zoom_paths[clicks %in% ZOOM_LENGTHS]
profile[, id := .I]
profile <- profile[, .(position = seq_along(path[[1]]) - 1L, pct = pr_pct[path[[1]]]),
                   by = .(walker, clicks, id)]
profile <- profile[, .(pct = mean(pct), n = .N), by = .(walker, clicks, position)]

pal <- c("Human" = "#257de0", "Greedy" = "#f47230", "Hub-first greedy" = "#00b894")
theme_q4 <- theme_minimal(base_size = 11) +
  theme(panel.grid.minor = element_blank(), panel.grid.major.x = element_blank(),
        legend.position = "bottom")

summary_main <- summary_all[strategy %in% main_levels]
summary_main[, strategy := factor(strategy, levels = main_levels)]
p1 <- ggplot(summary_main, aes(strategy, success_rate, fill = strategy)) +
  geom_col(width = 0.6) +
  geom_text(aes(label = scales::percent(success_rate, accuracy = 0.1)),
            vjust = -0.5, size = 3.5, colour = "grey20") +
  scale_y_continuous(labels = scales::percent, limits = c(0, 1),
                     expand = expansion(mult = c(0, 0.02))) +
  scale_fill_manual(values = pal, guide = "none") +
  labs(x = NULL, y = "Games reaching the target",
       title = "Success rate by navigation strategy",
       subtitle = sprintf("%s (source, target) pairs from human Wikispeedia games",
                          format(nrow(games), big.mark = ","))) +
  theme_q4
ggsave(figure_path("q4_success_rate.png"), p1, width = 6, height = 4.5, dpi = 300)

solved_main <- results[strategy %in% main_levels, .(ok = all(success)), by = game][ok == TRUE, game]
len_dt <- results[strategy %in% main_levels & game %in% solved_main]
len_dt <- rbind(len_dt[, .(strategy = as.character(strategy), steps)],
                unique(len_dt[, .(game, steps = shortest)])[, .(strategy = "Shortest path", steps)])
len_dt[, strategy := factor(strategy, levels = c("Shortest path", main_levels))]
p2 <- ggplot(len_dt, aes(steps, colour = strategy)) +
  stat_ecdf(linewidth = 0.8, pad = FALSE) +
  coord_cartesian(xlim = c(1, 15)) +
  scale_x_continuous(breaks = 1:15) +
  scale_colour_manual(values = c(pal, "Shortest path" = "grey55")) +
  labs(x = "Clicks to reach target", y = "Share of games",
       colour = NULL, title = "Path length distribution",
       subtitle = sprintf("%s games solved by humans and both algorithms",
                          format(length(solved_main), big.mark = ","))) +
  theme_q4 + theme(panel.grid.major.x = element_line(colour = "grey92"))
ggsave(figure_path("q4_path_length.png"), p2, width = 6, height = 4.5, dpi = 300)

len_pal <- setNames(c("#84b9f3", "#338ced", "#1b64be", "#0e3d7e"), ZOOM_LENGTHS)
p3 <- ggplot(profile, aes(position, pct, colour = factor(clicks), group = clicks)) +
  geom_line(linewidth = 0.8) +
  geom_point(size = 1.8) +
  facet_wrap(~walker, nrow = 1) +
  scale_x_continuous(breaks = 0:max(ZOOM_LENGTHS)) +
  scale_y_continuous(limits = c(0, 100)) +
  scale_colour_manual(values = len_pal) +
  labs(x = "Click number (0 = start article)", y = "Mean PageRank percentile",
       colour = "Path length (clicks)",
       title = "Do walkers zoom out to hubs, then home in?",
       subtitle = "Humans: all finished games. Algorithms: successful walks on the 5,000-pair sample.") +
  theme_q4 + theme(panel.grid.major.x = element_line(colour = "grey92"),
                   panel.spacing = unit(1.2, "lines"))
ggsave(figure_path("q4_zoom_out.png"), p3, width = 9, height = 4.5, dpi = 300)
