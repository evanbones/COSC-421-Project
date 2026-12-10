# 04 - Q2: Terminal sinks and component boundaries
# Out-degree-0 articles, strong/weak components, k-cores / k-edge components.
source(here::here("R/helpers.R"))

g     <- load_graph()
paths <- load_paths()

# part 1: sinks
out_degree <- degree(g, mode = "out")
in_degree <- degree(g, mode = "in")
is_sink <- out_degree == 0
sink_names <- V(g)$name[is_sink]
print("Number of Sinks")
print(length(sink_names))
print("Percentage of Sinks")
print(mean(is_sink)*100)
print("Names of Sinks")
print(sink_names)
print("In-degree of Sinks")
print(sort(in_degree[is_sink], decreasing = TRUE))

visited_sink <- logical(nrow(paths))

for (i in 1:nrow(paths)) {
  s <- paths$steps[[i]]
  
  if (paths$finished[i]) {
    s <- s[-length(s)]
   }
  
  visited_sink[i] <- any(s %in% sink_names)
}

paths$visited_sink <- visited_sink

print(paths[, .(games = .N, proportion_visited = mean(visited_sink)), by = finished])
visited_sink_count <- (table(visited_sink = paths$visited_sink, finished = paths$finished))
fwrite(visited_sink_count, table_path("visited_sink_count.csv"))
print(visited_sink_count)
#part 2: K centrality

all_core <- coreness(g, mode = "all")
in_core  <- coreness(g, mode = "in")
out_core <- coreness(g, mode = "out")

print("Max cores")
print(c(max(all_core), max(in_core), max(out_core)))

print("Number of articles at each coreness (out_core)")
print(table(out_core))

max_k <- max(out_core)
top_core <- V(g)$name[out_core == max_k]

print("some names of articles at top core(out core)")
print(head(top_core, 30))

print("average coreness of an article (out core)")
print(mean(out_core))


# coreness of the articles in each human game
core_lookup <- setNames(out_core, V(g)$name)   # article name -> out-coreness
step_cores <- lapply(paths$steps, function(s) core_lookup[s])   # back-clicks become NA

paths[, mean_core  := vapply(step_cores, function(x) mean(x, na.rm = TRUE), numeric(1))]
paths[, max_core   := vapply(step_cores, function(x)
  if (all(is.na(x))) NA_real_ else max(x, na.rm = TRUE), numeric(1))]
paths[, start_core := vapply(step_cores, function(x) as.numeric(x[1]), numeric(1))]
paths[, hit_top_core := max_core == max(out_core)]

core_summary <- paths[, .(games = .N,
                          mean_start_core = mean(start_core, na.rm = TRUE),
                          mean_path_core  = mean(mean_core,  na.rm = TRUE),
                          mean_max_core   = mean(max_core,   na.rm = TRUE),
                          prop_hit_top_core = mean(hit_top_core, na.rm = TRUE)),
                      by = finished]
print(core_summary)
fwrite(core_summary, table_path("core_vs_finished.csv"))

print(wilcox.test(start_core ~ finished, data = paths))
print(wilcox.test(mean_core  ~ finished, data = paths))
print(wilcox.test(max_core   ~ finished, data = paths))

# do finished games move through high cores? (coreness by position in path)
profile <- rbindlist(lapply(seq_len(nrow(paths)), function(i) {
  x <- as.numeric(step_cores[[i]])
  data.table(game = i, finished = paths$finished[i], step = seq_along(x), core = x)
}))
profile[, n_steps := .N, by = game]
profile[, stage := cut((step - 1) / pmax(n_steps - 1, 1),
                       breaks = c(-Inf, 1/3, 2/3, Inf),
                       labels = c("first third", "middle third", "last third"))]

stage_summary <- profile[, .(mean_core = mean(core, na.rm = TRUE)), by = .(finished, stage)]
print(stage_summary)
fwrite(stage_summary, table_path("core_by_path_stage.csv"))

# does the start article's coreness predict finishing?
fit_core <- glm(finished ~ start_core, data = paths, family = binomial)
print(summary(fit_core))