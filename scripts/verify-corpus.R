arguments <- commandArgs(trailingOnly = TRUE)
if (length(arguments) != 1L || !file.exists(arguments[[1L]])) {
  stop("Usage: Rscript --vanilla scripts/verify-corpus.R /path/to/author-corrected-corpus.rds",
       call. = FALSE)
}

corpus <- readRDS(arguments[[1L]])
required_fields <- c("AU", "AU_UN", "CR", "DB", "DE", "ID", "PY", "SO", "TC")
if (!is.data.frame(corpus) || !all(required_fields %in% names(corpus))) {
  stop("Expected the archived author-corrected bibliometric corpus.", call. = FALSE)
}

present <- function(values) !is.na(values) & nzchar(trimws(values))

tokens <- function(values) {
  split_values <- trimws(unlist(strsplit(values[present(values)], ";", fixed = TRUE)))
  split_values[nzchar(split_values)]
}

authors <- tokens(corpus$AU)
metrics <- c(
  publications = nrow(corpus),
  scopus = sum(corpus$DB == "SCOPUS", na.rm = TRUE),
  ieee_xplore = sum(corpus$DB == "IEEE Xplore", na.rm = TRUE),
  sources = length(unique(corpus$SO[present(corpus$SO)])),
  first_year = min(corpus$PY),
  last_year = max(corpus$PY),
  distinct_author_labels = length(unique(authors)),
  author_appearances = length(authors),
  institutions = length(unique(tokens(corpus$AU_UN))),
  author_keywords = length(unique(tokens(corpus$DE))),
  indexed_keywords = length(unique(tokens(corpus$ID))),
  records_with_author_keywords = sum(present(corpus$DE)),
  records_with_indexed_keywords = sum(present(corpus$ID)),
  citations = sum(corpus$TC, na.rm = TRUE),
  records_with_citation_counts = sum(!is.na(corpus$TC)),
  records_with_references = sum(present(corpus$CR)),
  mean_available_citations = round(mean(corpus$TC, na.rm = TRUE), 2),
  median_available_citations = median(corpus$TC, na.rm = TRUE)
)
expected <- c(73, 61, 12, 65, 2017, 2024, 291, 292, 109, 135, 346, 70, 59, 738, 71, 61, 10.39, 4)
years <- 2016:2024
annual_counts <- as.integer(table(factor(corpus$PY, levels = years)))
annual_expected <- c(0, 1, 2, 1, 0, 5, 18, 28, 18)
comparison <- rbind(
  data.frame(indicator = names(metrics), observed = unname(metrics), expected = expected),
  data.frame(indicator = paste0("publications_", years),
             observed = annual_counts, expected = annual_expected)
)
print(comparison, row.names = FALSE)
if (!isTRUE(all(comparison$observed == comparison$expected))) {
  stop("At least one indicator differs from the manuscript.", call. = FALSE)
}
