arguments <- commandArgs(trailingOnly = TRUE)
if (!length(arguments) %in% c(3L, 4L) ||
    (length(arguments) == 4L && arguments[[4L]] != "--with-archived-maps")) {
  stop("Usage: Rscript --vanilla scripts/replay-original.R ORIGINAL_DIR OUTPUT_DIR R_LIBRARY [--with-archived-maps]",
       call. = FALSE)
}
.libPaths(c(arguments[[3L]], .libPaths()))
original <- normalizePath(arguments[[1L]], mustWork = TRUE)
entrypoint <- sub("^--file=", "", grep("^--file=", commandArgs(), value = TRUE))
analysis_dir <- file.path(dirname(normalizePath(entrypoint, mustWork = TRUE)), "analysis")
dir.create(arguments[[2L]], recursive = TRUE, showWarnings = FALSE)
if (!dir.exists(arguments[[2L]]) || length(list.files(arguments[[2L]], all.files = TRUE,
                                                     no.. = TRUE))) {
  stop("Choose a new or empty output directory for the private replay.", call. = FALSE)
}
setwd(arguments[[2L]])
input_files <- c("Dataset_init.csv", "Dataset_beforeScreening_2026.csv",
                 "Dataset_Final_ScreeningDone.csv", "scopus_clean.csv",
                 "Scopus_Export_Complete.csv", "IEEE_Export.csv", "IEEE_Export.bib",
                 "Results/09_Corpus_Preparation/Institution_Thesaurus.csv",
                 "Results/00_IEEE_Data_Preparation/Screening/IEEE_ASReview_Screening_Complete.csv")
for (input_file in input_files) {
  dir.create(dirname(input_file), recursive = TRUE, showWarnings = FALSE)
  stopifnot(file.copy(file.path(original, input_file), input_file, overwrite = TRUE))
}
local_log <- file("replay.log", "wt", encoding = "UTF-8")
scripts <- c("bibliometric_analysis.R", "ieee_data_preparation.R", "ieee_screening.R",
             "dataset_integration.R", "quantitative_analysis.R")
if (length(arguments) == 4L) {
  map_dirs <- file.path("Results", c("12_Conceptual_Structure",
                                      "13_Intellectual_Structure", "14_Social_Structure"))
  stopifnot(all(file.copy(file.path(original, map_dirs), "Results", recursive = TRUE)))
  scripts <- c(scripts, "synthesis_analysis.R")
}
for (script in scripts) {
  message("Running ", script)
  sink(local_log)
  tryCatch(source(file.path(analysis_dir, script), local = new.env(), encoding = "UTF-8"),
           finally = sink())
  if (script %in% c("dataset_integration.R", "quantitative_analysis.R")) {
    corpus_file <- if (script == "dataset_integration.R") "bibliometrix_final.rds" else
      "bibliometrix_final_author_corrected.rds"
    corpus_path <- file.path("Results/10_Final_Corpus", corpus_file)
    archive_path <- file.path(original, corpus_path)
    if (file.exists(archive_path)) {
      matches <- identical(readRDS(archive_path), readRDS(corpus_path))
      message(corpus_file, " exactly matches archive: ", matches)
      stopifnot(matches)
    }
  }
}
close(local_log)
