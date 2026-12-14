arguments <- commandArgs(trailingOnly = TRUE)
if (!length(arguments) %in% c(2L, 3L)) {
  stop("Usage: Rscript plot-thematic-evolution-website.R CORPUS_RDS OUTPUT_PNG [R_LIBRARY]",
       call. = FALSE)
}
if (length(arguments) == 3L) .libPaths(c(arguments[[3L]], .libPaths()))
suppressPackageStartupMessages(library(bibliometrix))

corpus <- readRDS(arguments[[1L]])
result <- bibliometrix::thematicEvolution(
  corpus, field = "DE", years = 2022, n = 100, minFreq = 2,
  cluster = "louvain", repel = FALSE, seed = 1234
)
stopifnot(isTRUE(result$check))
nodes <- result$Nodes
edges <- result$Edges
source <- match(edges$from, nodes$id)
target <- match(edges$to, nodes$id)
stopifnot(!anyNA(source), !anyNA(target), all(edges$lineage_strength > 0),
          identical(unique(nodes$group), c("2017-2022", "2023-2024")))
nodes$slice <- as.integer(nodes$slice)
edge_width <- edges$lineage_strength
node_height <- vapply(nodes$id, function(id) {
  sum(edge_width[edges$from == id | edges$to == id])
}, numeric(1L))
stopifnot(all(node_height > 0))
gap <- 0.13
panel_height <- max(vapply(split(node_height, nodes$slice), function(heights) {
  sum(heights) + gap * (length(heights) - 1L)
}, numeric(1L)))
node_top <- numeric(nrow(nodes))
for (slice in unique(nodes$slice)) {
  indices <- which(nodes$slice == slice)
  heights <- node_height[indices]
  margin <- (panel_height - sum(heights) - gap * (length(indices) - 1L)) / 2
  node_top[indices] <- panel_height - margin - c(0, head(cumsum(heights + gap), -1L))
}

grDevices::png(arguments[[2L]], width = 1680, height = 720, res = 175, bg = "white")
graphics::par(mar = rep(0.5, 4))
graphics::plot.new()
graphics::plot.window(xlim = c(0, 1), ylim = c(-0.2, panel_height + 0.35),
                      xaxs = "i", yaxs = "i")
source_offset <- target_offset <- numeric(nrow(nodes))
curve <- seq(0, 1, length.out = 120)
blend <- curve^2 * (3 - 2 * curve)
left <- 0.24
right <- 0.72
for (index in order(source, target)) {
  origin <- source[index]
  destination <- target[index]
  start <- node_top[origin] - source_offset[origin]
  end <- node_top[destination] - target_offset[destination]
  top <- start + (end - start) * blend
  graphics::polygon(c(left + (right - left) * curve, rev(left + (right - left) * curve)),
                    c(top, rev(top - edge_width[index])), col = edges$color[index], border = NA)
  source_offset[origin] <- source_offset[origin] + edge_width[index]
  target_offset[destination] <- target_offset[destination] + edge_width[index]
}
for (index in seq_len(nrow(nodes))) {
  is_left <- nodes$slice[index] == 1L
  bar_x <- if (is_left) left - 0.017 else right
  graphics::rect(bar_x, node_top[index] - node_height[index], bar_x + 0.017,
                 node_top[index], col = substr(nodes$color[index], 1, 7), border = NA)
  graphics::text(if (is_left) bar_x - 0.008 else bar_x + 0.026,
                 node_top[index] - node_height[index] / 2, labels = nodes$name[index],
                 adj = c(if (is_left) 1 else 0, 0.5), cex = 0.86, col = "#183048")
}
graphics::text(c(left, right), panel_height + 0.19, c("2017–2022", "2023–2024"),
               font = 2, col = "#183048", cex = 1.15)
invisible(grDevices::dev.off())
message(nrow(nodes), " themes and ", nrow(edges), " flows across two periods.")
