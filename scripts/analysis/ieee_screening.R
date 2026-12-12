# IEEE Xplore Screening - ASReview

# Load new IEEE candidate publications

ieee_new <- readRDS(
  "Results/00_IEEE_Data_Preparation/Deduplication/ieee_new_candidates.rds"
)

# Create screening directory

dir.create(
  "Results/00_IEEE_Data_Preparation/Screening",
  recursive = TRUE,
  showWarnings = FALSE
)

# Prepare dataset for ASReview

ieee_asreview <- data.frame(
  title = ieee_new$TI,
  abstract = ieee_new$AB,
  authors = ieee_new$AU,
  year = ieee_new$PY,
  doi = ieee_new$DI,
  keywords = ieee_new$DE,
  journal = ieee_new$SO,
  url = ieee_new$URL,
  stringsAsFactors = FALSE
)

# Verify dataset

# Export dataset for ASReview

write.csv(
  ieee_asreview,
  "Results/00_IEEE_Data_Preparation/Screening/IEEE_ASReview.csv",
  row.names = FALSE,
  na = "",
  fileEncoding = "UTF-8"
)

# Verify exported file

# 7.5 Import ASReview screening results

ieee_screening_results <- read.csv(
  "Results/00_IEEE_Data_Preparation/Screening/IEEE_ASReview_Screening_Complete.csv",
  check.names = FALSE,
  stringsAsFactors = FALSE
)

table(
  ieee_screening_results$asreview_label,
  useNA = "ifany"
)

ieee_relevant <- ieee_screening_results[
  ieee_screening_results$asreview_label == 1,
]

ieee_irrelevant <- ieee_screening_results[
  ieee_screening_results$asreview_label == 0,
]

ieee_irrelevant[, c("title", "doi")]

sum(is.na(ieee_screening_results$doi))
sum(duplicated(ieee_screening_results$doi))

# 7.6 Recover original bibliographic metadata

normalize_doi <- function(x) {
  x <- tolower(trimws(as.character(x)))
  x <- sub("^https?://(dx\\.)?doi\\.org/", "", x)
  x <- sub("^doi:\\s*", "", x)
  x[x == ""] <- NA_character_
  return(x)
}

ieee_screening_results$DOI_normalized <-
  normalize_doi(ieee_screening_results$doi)

ieee_relevant$DOI_normalized <-
  normalize_doi(ieee_relevant$doi)

ieee_new$DOI_normalized <-
  normalize_doi(ieee_new$DI)

stopifnot(
  !anyNA(ieee_new$DOI_normalized),
  !anyNA(ieee_screening_results$DOI_normalized),
  anyDuplicated(ieee_new$DOI_normalized) == 0,
  anyDuplicated(ieee_screening_results$DOI_normalized) == 0
)

setequal(
  ieee_screening_results$DOI_normalized,
  ieee_new$DOI_normalized
)

matched_indices <- match(
  ieee_relevant$DOI_normalized,
  ieee_new$DOI_normalized
)

sum(is.na(matched_indices))

stopifnot(!anyNA(matched_indices))

M_ieee_relevant <- ieee_new[matched_indices, ]

rownames(M_ieee_relevant) <- NULL

M_ieee_relevant[, c("TI", "PY", "DI")]

identical(
  M_ieee_relevant$DOI_normalized,
  ieee_relevant$DOI_normalized
)

table(M_ieee_relevant$PY)

table(M_ieee_relevant$DT)

table(M_ieee_relevant$DB)

# 7.7 Save title and abstract screening results

write.csv(
  M_ieee_relevant,
  "Results/00_IEEE_Data_Preparation/Screening/IEEE_Relevant_Metadata.csv",
  row.names = FALSE
)

saveRDS(
  M_ieee_relevant,
  "Results/00_IEEE_Data_Preparation/Screening/bibliometrix_ieee_relevant.rds"
)

ieee_screening_summary <- data.frame(
  Indicator = c(
    "Documents submitted to screening",
    "Relevant documents",
    "Irrelevant documents",
    "Unscreened documents"
  ),
  Documents = c(
    nrow(ieee_screening_results),
    nrow(ieee_relevant),
    nrow(ieee_irrelevant),
    sum(is.na(ieee_screening_results$asreview_label))
  )
)

ieee_screening_summary$Percentage <- round(
  ieee_screening_summary$Documents /
    nrow(ieee_screening_results) * 100,
  2
)

write.csv(
  ieee_screening_summary,
  "Results/00_IEEE_Data_Preparation/Screening/IEEE_Screening_Summary.csv",
  row.names = FALSE
)

ieee_excluded <- ieee_irrelevant[, c(
  "title",
  "year",
  "doi"
)]

ieee_excluded$Exclusion_Reason <-
  "The study focuses on car recommendation using classification rather than used car price prediction using regression."

write.csv(
  ieee_excluded,
  "Results/00_IEEE_Data_Preparation/Screening/IEEE_Excluded_Documents.csv",
  row.names = FALSE
)

