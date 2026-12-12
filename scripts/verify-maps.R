arguments <- commandArgs(trailingOnly = TRUE)
if (length(arguments) != 4L) {
  stop("Usage: Rscript --vanilla scripts/verify-maps.R CORPUS_RDS ORIGINAL_RESULTS OUTPUT_DIR R_LIBRARY",
       call. = FALSE)
}

.libPaths(c(arguments[[4L]], .libPaths()))
suppressPackageStartupMessages(library(bibliometrix))
corpus <- readRDS(arguments[[1L]])
archive <- file.path(arguments[[2L]], "12_Conceptual_Structure", "Biblioshiny")
output <- arguments[[3L]]
dir.create(output, recursive = TRUE, showWarnings = FALSE)
if (!dir.exists(output) || length(list.files(output, all.files = TRUE, no.. = TRUE))) {
  stop("Choose a new or empty output directory.", call. = FALSE)
}

verify_table <- function(generated, expected, key, label, tolerance = 1e-8) {
  generated_key <- do.call(paste, c(generated[key], sep = "\t"))
  expected_key <- do.call(paste, c(expected[key], sep = "\t"))
  if (anyDuplicated(generated_key) || anyDuplicated(expected_key) ||
      !setequal(generated_key, expected_key)) {
    stop(label, ": keys differ from archive.", call. = FALSE)
  }
  aligned <- generated[match(expected_key, generated_key), names(expected), drop = FALSE]
  for (field in names(expected)) {
    observed <- aligned[[field]]
    reference <- expected[[field]]
    matches <- if (is.numeric(observed) && is.numeric(reference)) {
      identical(is.na(observed), is.na(reference)) &&
        all(abs(observed[!is.na(reference)] - reference[!is.na(reference)]) <= tolerance)
    } else {
      identical(observed, reference)
    }
    if (!isTRUE(matches)) {
      stop(label, ": ", field, " differs from archive.", call. = FALSE)
    }
  }
  message(label, ": matched ", nrow(aligned), " rows")
  write.csv(aligned, file.path(output, paste0(label, ".csv")), row.names = FALSE)
}

keyword_matrix <- bibliometrix::biblioNetwork(
  corpus, analysis = "co-occurrences", network = "author_keywords", n = 30
)
grDevices::pdf(file.path(output, "keyword-network.pdf"))
keyword_network <- tryCatch(
  bibliometrix::networkPlot(keyword_matrix, normalize = "association", cluster = "walktrap",
                            remove.multiple = FALSE, remove.isolates = TRUE, edges.min = 2,
                            seed = 123, verbose = FALSE),
  finally = grDevices::dev.off()
)
network_metrics <- keyword_network$cluster_res
names(network_metrics) <- c("Node", "Cluster", "Betweenness", "Closeness", "PageRank")
verify_table(network_metrics, readxl::read_excel(file.path(
  archive, "Cooccurrence_D_30Nodes_Walktrap_Indicators.xlsx"
)), "Node", "keyword-network")

thematic <- bibliometrix::thematicMap(corpus, field = "DE", n = 100, minfreq = 5,
                                     cluster = "walktrap", repel = FALSE, seed = 1234)
themes <- thematic$clusters[c("name", "centrality", "density", "rcentrality", "rdensity", "freq")]
names(themes) <- c("Cluster", "CallonCentrality", "CallonDensity", "RankCentrality",
                   "RankDensity", "ClusterFrequency")
verify_table(themes, readxl::read_excel(file.path(
  archive, "ThematicMap_D_100Words_Walktrap_Clusters.xlsx"
)), "Cluster", "thematic-map")
reference_assignments <- read.csv(file.path(
  archive, "ThematicMap_D_100Words_Walktrap_Documents.csv"
))
assignments <- thematic$documentToClusters
title_key <- function(title) tolower(trimws(title))
assignment_rows <- match(title_key(reference_assignments$Title), title_key(assignments$TI))
archived_labels <- trimws(reference_assignments$Assigned_cluster)
generated_labels <- trimws(assignments$Assigned_cluster[assignment_rows])
archived_labels[!is.na(archived_labels) & archived_labels == ""] <- NA_character_
generated_labels[!is.na(generated_labels) & generated_labels == ""] <- NA_character_
if (anyNA(assignment_rows) || anyDuplicated(assignment_rows) ||
    nrow(reference_assignments) != nrow(assignments) ||
    !identical(archived_labels, generated_labels)) {
  stop("Thematic map: document assignments differ from archive.", call. = FALSE)
}
message("Thematic map document assignments: matched ", length(assignment_rows), " rows")
ggplot2::ggsave(file.path(output, "thematic-map.pdf"), thematic$map, width = 9, height = 6)

term_frequencies <- getFromNamespace("tableTag", "bibliometrix")(corpus, "DE", ngrams = 1)
set.seed(123)
factorial <- bibliometrix::conceptualStructure(
  corpus, field = "DE", method = "MDS", minDegree = as.numeric(term_frequencies[30L]),
  clust = 3, k.max = 8, graph = FALSE
)
coordinates <- data.frame(word = row.names(factorial$res), round(factorial$res, 2),
                          cluster = factorial$km.res$cluster)
verify_table(coordinates, read.csv(file.path(
  archive, "Factorial_E_MDS_30Terms_3Clusters_Table.csv"
)), "word", "factorial-mds")

evolution <- bibliometrix::thematicEvolution(
  corpus, field = "DE", years = c(2022, 2023), n = 100, minFreq = 2,
  cluster = "louvain", repel = FALSE, seed = 1234
)
flow <- evolution$Data[evolution$Data$Inc_index > 0, ]
flow <- flow[c("CL1", "CL2", "Words", "Inc_Weighted", "Inc_index", "Occ", "Stability",
               "PageRank1", "PageRank2", "PageRankXYTot", "PageRankIndex")]
reference_flow <- read.csv(file.path(archive, "ThematicEvolution_C_Table.csv"),
                           check.names = FALSE)
flow_names <- c("From", "To", "Words", "Weighted Inclusion Index", "Inclusion Index",
                "Occurrences", "Stability Index", "PageRank1", "PageRank2",
                "PageRankXYTot", "PageRankIndex")
names(flow) <- names(reference_flow) <- flow_names
verify_table(flow, reference_flow, c("From", "To"), "thematic-evolution")
