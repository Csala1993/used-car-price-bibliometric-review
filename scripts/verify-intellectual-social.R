arguments <- commandArgs(trailingOnly = TRUE)
if (length(arguments) != 4L) {
  stop(paste("Usage: Rscript --vanilla scripts/verify-intellectual-social.R",
             "CORPUS_RDS ORIGINAL_RESULTS OUTPUT_DIR R_LIBRARY"), call. = FALSE)
}

.libPaths(c(arguments[[4L]], .libPaths()))
suppressPackageStartupMessages(library(bibliometrix))
corpus <- readRDS(arguments[[1L]])
intellectual <- file.path(arguments[[2L]], "13_Intellectual_Structure", "Biblioshiny")
social <- file.path(arguments[[2L]], "14_Social_Structure", "Biblioshiny")
output <- arguments[[3L]]
dir.create(output, recursive = TRUE, showWarnings = FALSE)
if (!dir.exists(output) || length(list.files(output, all.files = TRUE, no.. = TRUE))) {
  stop("Choose a new or empty private output directory.", call. = FALSE)
}

match_rows <- function(expected, observed) {
  stopifnot(!anyNA(expected), !anyNA(observed), !anyDuplicated(expected),
            !anyDuplicated(observed), setequal(expected, observed))
  match(expected, observed)
}

same_partition <- function(expected, observed) {
  if (anyNA(expected) || anyNA(observed)) return(FALSE)
  overlap <- table(expected, observed) > 0
  all(rowSums(overlap) == 1L) && all(colSums(overlap) == 1L)
}

draw_network <- function(matrix, label) {
  grDevices::pdf(file.path(output, paste0(label, ".pdf")), width = 10, height = 8)
  on.exit(grDevices::dev.off())
  bibliometrix::networkPlot(matrix, cluster = "louvain", edges.min = 1,
                            remove.multiple = FALSE, remove.isolates = TRUE,
                            verbose = FALSE, seed = 123)
}

node_table <- function(model) {
  data <- model$cluster_res
  names(data) <- c("Node", "Cluster", "Betweenness", "Closeness", "PageRank")
  data$Node <- trimws(data$Node)
  data
}

compare_network <- function(expected, observed) {
  aligned <- observed[match_rows(trimws(expected$Node), observed$Node), ]
  stopifnot(same_partition(expected$Cluster, aligned$Cluster))
  fields <- c("Betweenness", "Closeness", "PageRank")
  errors <- vapply(fields, function(field) {
    max(abs(expected[[field]] - aligned[[field]]))
  }, numeric(1L))
  data.frame(indicator = fields, maximum_absolute_difference = unname(errors))
}

countries_corpus <- bibliometrix::metaTagExtraction(corpus, Field = "AU_CO", sep = ";")
countries_matrix <- bibliometrix::biblioNetwork(countries_corpus, analysis = "collaboration",
                                              network = "countries", n = 30)
institutions_matrix <- bibliometrix::biblioNetwork(corpus, analysis = "collaboration",
                                                 network = "universities", n = 109)
for (label in c("country", "institution")) {
  matrix <- if (label == "country") countries_matrix else institutions_matrix
  archive_file <- if (label == "country") "Country_Collaboration_B_Table.csv" else
    "Institution_Collaboration_B_109Nodes_Table.csv"
  model <- draw_network(matrix, paste0(label, "-collaboration"))
  generated <- node_table(model)
  graph <- model$graph
  order <- match(generated$Node, trimws(igraph::V(graph)$name))
  stopifnot(!anyNA(order), !anyDuplicated(order))
  generated$Closeness <- unname(igraph::closeness(graph, weights = NA)[order])
  generated$PageRank <- unname(igraph::page_rank(graph, weights = NA)$vector[order])
  differences <- compare_network(read.csv(file.path(social, archive_file)), generated)
  stopifnot(all(differences$maximum_absolute_difference <= 1e-8))
  write.csv(generated, file.path(output, paste0(label, "-collaboration.csv")), row.names = FALSE)
  message(label, ": matched ", nrow(generated), " nodes and their indicators")
}

pair_key <- function(from, to) {
  paste(pmin(from, to), pmax(from, to), sep = "\t")
}
dense_countries <- as.matrix(countries_matrix)
pairs <- which(upper.tri(dense_countries) & dense_countries > 0, arr.ind = TRUE)
country_edges <- data.frame(From = rownames(dense_countries)[pairs[, 1L]],
                            To = colnames(dense_countries)[pairs[, 2L]],
                            Frequency = dense_countries[pairs])
reference_edges <- read.csv(file.path(social, "Countries_Collaboration_Table.csv"))
edge_order <- match_rows(pair_key(reference_edges$From, reference_edges$To),
                         pair_key(country_edges$From, country_edges$To))
stopifnot(all(reference_edges$Frequency == country_edges$Frequency[edge_order]))
write.csv(country_edges, file.path(output, "country-pairs.csv"), row.names = FALSE)
message("country collaboration: matched ", nrow(country_edges), " international pairs")

history <- bibliometrix::histNetwork(corpus, min.citations = 0, verbose = FALSE)
history$histData <- tibble::rownames_to_column(history$histData, var = "SR")
grDevices::pdf(file.path(output, "historiograph.pdf"))
historiograph <- tryCatch(
  bibliometrix::histPlot(history, n = 10, remove.isolates = TRUE, verbose = FALSE),
  finally = grDevices::dev.off()
)
history_reference <- read.csv(file.path(intellectual, "Historiograph_C_10Nodes_Table.csv"))
history_data <- historiograph$graph.data
history_order <- match_rows(tolower(history_reference$DOI), tolower(history_data$DOI))
layout_order <- match(history_data$Label, historiograph$layout$name)
if (anyNA(layout_order)) layout_order <- match(history_data$SR, historiograph$layout$name)
stopifnot(!anyNA(layout_order), !anyDuplicated(layout_order),
          same_partition(history_reference$cluster, historiograph$layout$cluster[layout_order][history_order]))
for (field in c("Year", "LCS", "GCS")) {
  stopifnot(all(history_reference[[field]] == history_data[[field]][history_order]))
}
write.csv(history_data[c("DOI", "Year", "LCS", "GCS")],
          file.path(output, "historiograph.csv"), row.names = FALSE)
message("historiograph: matched ", nrow(history_data), " documents and citation counts")

reference_matrix <- bibliometrix::biblioNetwork(corpus, analysis = "co-citation",
                                              network = "references", n = 30)
cocitation <- node_table(draw_network(reference_matrix, "reference-cocitation"))
reference_cocitation <- readxl::read_excel(file.path(intellectual, "Cocitation_D_30Nodes_Louvain_Table.xlsx"))
differences <- compare_network(reference_cocitation, cocitation)
stopifnot(differences$maximum_absolute_difference[differences$indicator == "Betweenness"] <= 1e-8)
write.csv(cocitation, file.path(output, "reference-cocitation.csv"), row.names = FALSE)
write.csv(differences, file.path(output, "reference-cocitation-differences.csv"), row.names = FALSE)
message("co-citation: matched ", nrow(cocitation), " nodes, their clusters and betweenness")
print(differences, row.names = FALSE)
