# Dataset Integration - Scopus and IEEE Xplore

library(bibliometrix)

# 8.1 Load datasets

M_scopus <- readRDS(
  "Results/01_Data_Preparation/bibliometrix_original.rds"
)

M_ieee <- readRDS(
  "Results/00_IEEE_Data_Preparation/Screening/bibliometrix_ieee_relevant.rds"
)

# 8.2 Compare dataset structures

# Common fields

common_fields <- intersect(
  names(M_scopus),
  names(M_ieee)
)

length(common_fields)

# Fields available only in Scopus

scopus_only_fields <- setdiff(
  names(M_scopus),
  names(M_ieee)
)

# Fields available only in IEEE Xplore

ieee_only_fields <- setdiff(
  names(M_ieee),
  names(M_scopus)
)

# 8.3 Create integration directory

dir.create(
  "Results/08_Dataset_Integration",
  recursive = TRUE,
  showWarnings = FALSE
)

# 8.4 Harmonize metadata fields

# 8.4.1 Create working copies

M_scopus_harmonized <- M_scopus
M_ieee_harmonized <- M_ieee

# 8.4.2 Rename equivalent fields

names(M_ieee_harmonized)[
  names(M_ieee_harmonized) == "BP"
] <- "Page.start"

names(M_ieee_harmonized)[
  names(M_ieee_harmonized) == "EP"
] <- "Page.end"

names(M_ieee_harmonized)[
  names(M_ieee_harmonized) == "SN"
] <- "ISSN"

# 8.4.3 Remove auxiliary deduplication fields

deduplication_fields <- c(
  "DOI_normalized",
  "Title_normalized",
  "Match_DOI_Final",
  "Match_DOI_BeforeScreening",
  "Match_Title_Final",
  "Match_Title_BeforeScreening",
  "Match_Final",
  "Match_BeforeScreening",
  "Status"
)

M_ieee_harmonized <- M_ieee_harmonized[
  , !names(M_ieee_harmonized) %in%
    deduplication_fields,
  drop = FALSE
]

# 8.4.4 Verify harmonized structures

common_fields_harmonized <- intersect(
  names(M_scopus_harmonized),
  names(M_ieee_harmonized)
)

length(common_fields_harmonized)

setdiff(
  names(M_ieee_harmonized),
  names(M_scopus_harmonized)
)

# 8.4.5 Validate harmonization

stopifnot(
  nrow(M_scopus_harmonized) == 61,
  nrow(M_ieee_harmonized) == 12,
  ncol(M_scopus_harmonized) == 56,
  ncol(M_ieee_harmonized) == 20,
  all(
    names(M_ieee_harmonized) %in%
      names(M_scopus_harmonized)
  )
)

cat("\nMetadata field harmonization completed successfully.\n")

# 8.5 Standardize metadata formats

# 8.5.1 Compare data types

metadata_types <- data.frame(
  Field = common_fields_harmonized,
  Scopus_Type = sapply(
    M_scopus_harmonized[common_fields_harmonized],
    function(x) paste(class(x), collapse = ", ")
  ),
  IEEE_Type = sapply(
    M_ieee_harmonized[common_fields_harmonized],
    function(x) paste(class(x), collapse = ", ")
  )
)

metadata_types$Same_Type <-
  metadata_types$Scopus_Type ==
  metadata_types$IEEE_Type

rownames(metadata_types) <- NULL

print(metadata_types)

# Display fields with different data types

metadata_types[
  !metadata_types$Same_Type,
]

# 8.5.2 Inspect author formats

M_ieee_harmonized$AU

# 8.5.3 Inspect other metadata formats

# Document types

table(M_scopus_harmonized$DT)
table(M_ieee_harmonized$DT)

# Database identifiers

table(M_scopus_harmonized$DB)
table(M_ieee_harmonized$DB)

# Author keywords

# Indexed keywords

# Affiliations

# DOI

# 8.5.4 Save metadata compatibility report

write.csv(
  metadata_types,
  "Results/08_Dataset_Integration/Metadata_Types_Comparison.csv",
  row.names = FALSE
)

# 8.5.5 Standardize data types

numeric_fields <- c(
  "PY",
  "TC"
)

character_fields <- c(
  "VL",
  "IS",
  "Page.start",
  "Page.end"
)

for (field in numeric_fields) {
  M_ieee_harmonized[[field]] <-
    as.numeric(M_ieee_harmonized[[field]])
}

for (field in character_fields) {
  M_ieee_harmonized[[field]] <-
    as.character(M_ieee_harmonized[[field]])
}

# 8.5.6 Verify standardized data types

metadata_types_after <- data.frame(
  Field = common_fields_harmonized,
  Scopus_Type = sapply(
    M_scopus_harmonized[common_fields_harmonized],
    function(x) paste(class(x), collapse = ", ")
  ),
  IEEE_Type = sapply(
    M_ieee_harmonized[common_fields_harmonized],
    function(x) paste(class(x), collapse = ", ")
  )
)

metadata_types_after$Same_Type <-
  metadata_types_after$Scopus_Type ==
  metadata_types_after$IEEE_Type

rownames(metadata_types_after) <- NULL

print(metadata_types_after)

all(metadata_types_after$Same_Type)

# 8.5.7 Standardize keyword formatting

standardize_keywords <- function(x) {
  if (is.na(x) || trimws(x) == "") {
    return(NA_character_)
  }
  terms <- unlist(strsplit(x, ";"))
  terms <- toupper(trimws(terms))
  terms <- terms[terms != ""]
  terms <- unique(terms)
  paste(terms, collapse = ";")
}

keyword_fields <- c("DE", "ID")

for (field in keyword_fields) {
  M_scopus_harmonized[[field]] <- vapply(
    M_scopus_harmonized[[field]],
    standardize_keywords,
    FUN.VALUE = character(1)
  )
  M_ieee_harmonized[[field]] <- vapply(
    M_ieee_harmonized[[field]],
    standardize_keywords,
    FUN.VALUE = character(1)
  )
}

# 8.5.8 Standardize DOI formatting

normalize_doi <- function(x) {
  x <- tolower(trimws(as.character(x)))
  x <- sub("^https?://(dx\\.)?doi\\.org/", "", x)
  x <- sub("^doi:\\s*", "", x)
  x[x == ""] <- NA_character_
  return(x)
}

M_scopus_harmonized$DI <- normalize_doi(
  M_scopus_harmonized$DI
)

M_ieee_harmonized$DI <- normalize_doi(
  M_ieee_harmonized$DI
)

sum(is.na(M_scopus_harmonized$DI))
sum(is.na(M_ieee_harmonized$DI))

# 8.5.9 Save updated compatibility report

write.csv(
  metadata_types_after,
  "Results/08_Dataset_Integration/Metadata_Types_After_Standardization.csv",
  row.names = FALSE
)

stopifnot(
  all(metadata_types_after$Same_Type),
  nrow(M_scopus_harmonized) == 61,
  nrow(M_ieee_harmonized) == 12
)

# 8.5.10 Standardize affiliation formatting

# Preserve original affiliations

M_scopus_harmonized$C1_original <-
  M_scopus_harmonized$C1

M_ieee_harmonized$C1_original <-
  M_ieee_harmonized$C1

standardize_affiliations <- function(x) {
  if (is.na(x) || trimws(x) == "") {
    return(NA_character_)
  }
  affiliations <- unlist(strsplit(x, ";"))
  affiliations <- trimws(affiliations)
  affiliations <- gsub(
    "[[:space:]]+",
    " ",
    affiliations
  )
  affiliations <- toupper(affiliations)
  affiliations <- affiliations[affiliations != ""]
  affiliations <- unique(affiliations)
  if (length(affiliations) == 0) {
    return(NA_character_)
  }
  paste(affiliations, collapse = ";")
}

M_scopus_harmonized$C1 <- vapply(
  M_scopus_harmonized$C1,
  standardize_affiliations,
  FUN.VALUE = character(1)
)

M_ieee_harmonized$C1 <- vapply(
  M_ieee_harmonized$C1,
  standardize_affiliations,
  FUN.VALUE = character(1)
)

# Inspect Scopus affiliations

# Inspect IEEE affiliations

# Check missing affiliations

sum(is.na(M_scopus_harmonized$C1))

sum(is.na(M_ieee_harmonized$C1))

# Check dataset dimensions

affiliation_comparison <- rbind(
  data.frame(
    Database = "Scopus",
    Title = M_scopus_harmonized$TI,
    Original = M_scopus_harmonized$C1_original,
    Standardized = M_scopus_harmonized$C1
  ),
  data.frame(
    Database = "IEEE Xplore",
    Title = M_ieee_harmonized$TI,
    Original = M_ieee_harmonized$C1_original,
    Standardized = M_ieee_harmonized$C1
  )
)

affiliation_comparison$Modified <- with(
  affiliation_comparison,
  ifelse(
    is.na(Original) & is.na(Standardized),
    FALSE,
    ifelse(
      is.na(Original) | is.na(Standardized),
      TRUE,
      Original != Standardized
    )
  )
)

table(
  affiliation_comparison$Database,
  affiliation_comparison$Modified
)

write.csv(
  affiliation_comparison,
  "Results/08_Dataset_Integration/Affiliation_Standardization.csv",
  row.names = FALSE,
  fileEncoding = "UTF-8"
)

common_fields_harmonized <- intersect(
  names(M_scopus_harmonized),
  names(M_ieee_harmonized)
)

length(common_fields_harmonized)

setdiff(
  names(M_ieee_harmonized),
  names(M_scopus_harmonized)
)

stopifnot(
  nrow(M_scopus_harmonized) == 61,
  nrow(M_ieee_harmonized) == 12,
  ncol(M_scopus_harmonized) == 57,
  ncol(M_ieee_harmonized) == 21,
  all(
    names(M_ieee_harmonized) %in%
      names(M_scopus_harmonized)
  )
)

cat("\nMetadata standardization completed successfully.\n")

# 8.6 Dataset integration

# 8.6.1 Create working copies

M_scopus_integration <- M_scopus_harmonized

M_ieee_integration <- M_ieee_harmonized

# 8.6.2 Identify missing metadata fields

missing_fields_ieee <- setdiff(
  names(M_scopus_integration),
  names(M_ieee_integration)
)

length(missing_fields_ieee)

# 8.6.3 Add missing metadata fields

for (field in missing_fields_ieee) {
  M_ieee_integration[[field]] <-
    M_scopus_integration[[field]][
      rep(NA_integer_, nrow(M_ieee_integration))
    ]
}

# 8.6.4 Align metadata field order

M_ieee_integration <- M_ieee_integration[
  , names(M_scopus_integration),
  drop = FALSE
]

identical(
  names(M_scopus_integration),
  names(M_ieee_integration)
)

# 8.6.5 Verify metadata compatibility

integration_types <- data.frame(
  Field = names(M_scopus_integration),
  Scopus_Type = sapply(
    M_scopus_integration,
    function(x) paste(class(x), collapse = ", ")
  ),
  IEEE_Type = sapply(
    M_ieee_integration,
    function(x) paste(class(x), collapse = ", ")
  )
)

integration_types$Same_Type <-
  integration_types$Scopus_Type ==
  integration_types$IEEE_Type

rownames(integration_types) <- NULL

print(integration_types)

all(integration_types$Same_Type)

stopifnot(
  identical(
    names(M_scopus_integration),
    names(M_ieee_integration)
  ),
  all(integration_types$Same_Type)
)

# 8.6.6 Merge Scopus and IEEE Xplore datasets

M_combined <- rbind(
  M_scopus_integration,
  M_ieee_integration
)

rownames(M_combined) <- NULL

table(M_combined$DB)

table(M_combined$DT)

table(M_combined$PY)

# 8.6.7 Validate dataset integration

stopifnot(
  nrow(M_combined) == 73,
  ncol(M_combined) == 57,
  sum(M_combined$DB == "SCOPUS") == 61,
  sum(M_combined$DB == "IEEE Xplore") == 12,
  all(!is.na(M_combined$PY)),
  all(M_combined$PY >= 2016),
  all(M_combined$PY <= 2024)
)

cat("\nDataset integration completed successfully.\n")

# 8.7 Integrated dataset validation

# 8.7.1 Normalize titles for duplicate detection

normalize_title <- function(x) {
  x <- tolower(as.character(x))
  x <- gsub("[[:punct:]]", " ", x)
  x <- gsub("[[:space:]]+", " ", x)
  x <- trimws(x)
  x[x == ""] <- NA_character_
  return(x)
}

combined_doi <- normalize_doi(
  M_combined$DI
)

combined_title <- normalize_title(
  M_combined$TI
)

# 8.7.2 Detect duplicate DOIs

duplicate_doi <- M_combined[
  !is.na(combined_doi) &
    (
      duplicated(combined_doi) |
      duplicated(combined_doi, fromLast = TRUE)
    ),
  c("TI", "DI", "PY", "DB")
]

nrow(duplicate_doi)

# 8.7.3 Detect duplicate titles

duplicate_title <- M_combined[
  !is.na(combined_title) &
    (
      duplicated(combined_title) |
      duplicated(combined_title, fromLast = TRUE)
    ),
  c("TI", "DI", "PY", "DB")
]

nrow(duplicate_title)

# 8.7.4 Assess metadata completeness

essential_fields <- c(
  "AU",
  "TI",
  "PY",
  "SO",
  "AB",
  "DE",
  "ID",
  "CR",
  "TC",
  "C1",
  "DI",
  "DT",
  "DB"
)

missing_values <- sapply(
  M_combined[essential_fields],
  function(x) {
    sum(
      is.na(x) |
        trimws(as.character(x)) == ""
    )
  }
)

combined_metadata_completeness <- data.frame(
  Field = essential_fields,
  Total_Documents = nrow(M_combined),
  Available = nrow(M_combined) -
    as.integer(missing_values),
  Missing = as.integer(missing_values),
  Missing_Percentage = round(
    as.integer(missing_values) /
      nrow(M_combined) * 100,
    2
  )
)

print(combined_metadata_completeness)

# 8.7.5 Metadata completeness by database

metadata_by_database <- do.call(
  rbind,
  lapply(
    unique(M_combined$DB),
    function(database) {
      subset_data <- M_combined[
        M_combined$DB == database,
        ,
        drop = FALSE
      ]
      missing <- sapply(
        subset_data[essential_fields],
        function(x) {
          sum(
            is.na(x) |
              trimws(as.character(x)) == ""
          )
        }
      )
      data.frame(
        Database = database,
        Field = essential_fields,
        Total_Documents = nrow(subset_data),
        Available = nrow(subset_data) -
          as.integer(missing),
        Missing = as.integer(missing),
        Missing_Percentage = round(
          as.integer(missing) /
            nrow(subset_data) * 100,
          2
        )
      )
    }
  )
)

rownames(metadata_by_database) <- NULL

print(metadata_by_database)

# 8.7.6 Validate integrated corpus

stopifnot(
  nrow(M_combined) == 73,
  ncol(M_combined) == 57,
  nrow(duplicate_doi) == 0,
  nrow(duplicate_title) == 0,
  all(!is.na(combined_title)),
  all(!is.na(M_combined$PY)),
  all(M_combined$PY %in% 2016:2024)
)

cat(
  "\nIntegrated dataset validation completed successfully.\n"
)

file.exists("IEEE_Export.bib")

# 8.8 Save integrated dataset and reports

# 8.8.1 Save integrated bibliometric dataset

saveRDS(
  M_combined,
  "Results/08_Dataset_Integration/bibliometrix_combined.rds"
)

write.csv(
  M_combined,
  "Results/08_Dataset_Integration/Combined_Dataset.csv",
  row.names = FALSE,
  fileEncoding = "UTF-8"
)

# 8.8.2 Save metadata completeness reports

write.csv(
  combined_metadata_completeness,
  "Results/08_Dataset_Integration/Combined_Metadata_Completeness.csv",
  row.names = FALSE
)

write.csv(
  metadata_by_database,
  "Results/08_Dataset_Integration/Metadata_Completeness_By_Database.csv",
  row.names = FALSE
)

write.csv(
  integration_types,
  "Results/08_Dataset_Integration/Integration_Metadata_Types.csv",
  row.names = FALSE
)

# 8.8.3 Create integration summary

integration_summary <- data.frame(
  Indicator = c(
    "Scopus publications",
    "Additional IEEE Xplore publications",
    "Total integrated publications",
    "Metadata fields",
    "Duplicate DOI records",
    "Duplicate title records",
    "Missing DOI",
    "Missing author keywords",
    "Missing cited references",
    "Missing citation counts",
    "First publication year",
    "Last publication year"
  ),
  Value = c(
    nrow(M_scopus),
    nrow(M_ieee),
    nrow(M_combined),
    ncol(M_combined),
    nrow(duplicate_doi),
    nrow(duplicate_title),
    sum(is.na(M_combined$DI)),
    sum(is.na(M_combined$DE)),
    sum(is.na(M_combined$CR) |
          trimws(M_combined$CR) == ""),
    sum(is.na(M_combined$TC)),
    min(M_combined$PY),
    max(M_combined$PY)
  )
)

print(integration_summary)

write.csv(
  integration_summary,
  "Results/08_Dataset_Integration/Integration_Summary.csv",
  row.names = FALSE
)

# 8.8.4 Publications by database

database_distribution <- as.data.frame(
  table(M_combined$DB)
)

names(database_distribution) <- c(
  "Database",
  "Publications"
)

database_distribution$Percentage <- round(
  database_distribution$Publications /
    nrow(M_combined) * 100,
  2
)

print(database_distribution)

write.csv(
  database_distribution,
  "Results/08_Dataset_Integration/Database_Distribution.csv",
  row.names = FALSE
)

# 8.8.5 Publications by document type

document_type_distribution <- as.data.frame(
  table(M_combined$DT)
)

names(document_type_distribution) <- c(
  "Document_Type",
  "Publications"
)

document_type_distribution$Percentage <- round(
  document_type_distribution$Publications /
    nrow(M_combined) * 100,
  2
)

print(document_type_distribution)

write.csv(
  document_type_distribution,
  "Results/08_Dataset_Integration/Document_Type_Distribution.csv",
  row.names = FALSE
)

# 8.8.6 Annual scientific production

combined_annual_production <- as.data.frame(
  table(
    factor(
      M_combined$PY,
      levels = 2016:2024
    )
  )
)

names(combined_annual_production) <- c(
  "Year",
  "Publications"
)

print(combined_annual_production)

write.csv(
  combined_annual_production,
  "Results/08_Dataset_Integration/Combined_Annual_Production.csv",
  row.names = FALSE
)

# 8.8.7 Verify saved files

M_combined_check <- readRDS(
  "Results/08_Dataset_Integration/bibliometrix_combined.rds"
)

identical(
  M_combined,
  M_combined_check
)

stopifnot(
  identical(M_combined, M_combined_check)
)

cat("\nDataset integration stage completed successfully.\n")

# Bibliometric Corpus Preparation

library(bibliometrix)

# 9.1 Load integrated dataset

M_combined <- readRDS(
  "Results/08_Dataset_Integration/bibliometrix_combined.rds"
)

table(M_combined$DB)

# 9.2 Create working copy

M_prepared <- M_combined

stopifnot(
  nrow(M_prepared) == 73,
  ncol(M_prepared) == 57
)

# 9.3 Create corpus preparation directory

dir.create(
  "Results/09_Corpus_Preparation",
  recursive = TRUE,
  showWarnings = FALSE
)

# 9.4 Author name standardization

# 9.4.1 Verify BibTeX file availability

file.exists("IEEE_Export.bib")

# 9.4.2 Read BibTeX file

ieee_bib_lines <- readLines(
  "IEEE_Export.bib",
  encoding = "UTF-8",
  warn = FALSE
)

length(ieee_bib_lines)

# 9.4.3 Inspect current IEEE author names

ieee_authors_before <- M_prepared[
  M_prepared$DB == "IEEE Xplore",
  c("TI", "DI", "AU")
]

print(ieee_authors_before)

# 9.4.4 Prepare IEEE BibTeX file

library(bibtex)

# Ensure output directory exists

dir.create(
  "Results/09_Corpus_Preparation",
  recursive = TRUE,
  showWarnings = FALSE
)

# Read original file

ieee_bib_lines <- readLines(
  "IEEE_Export.bib",
  encoding = "UTF-8",
  warn = FALSE
)

ieee_bib_text <- paste(
  ieee_bib_lines,
  collapse = "\n"
)

# Separate concatenated entries

ieee_bib_fixed <- gsub(
  "}\\s*@",
  "}\n\n@",
  ieee_bib_text,
  perl = TRUE
)

# Define output path

fixed_bib_path <- paste0(
  "Results/09_Corpus_Preparation/",
  "IEEE_Export_Fixed.bib"
)

# Save corrected file

writeLines(
  ieee_bib_fixed,
  fixed_bib_path,
  useBytes = TRUE
)

# Verify file creation

file.exists(fixed_bib_path)

file.info(fixed_bib_path)$size

stopifnot(
  file.exists(fixed_bib_path)
)

# 9.4.5 Import corrected BibTeX file

# Remove previous import

if (exists("ieee_bib")) {
  rm(ieee_bib)
}

# Import corrected file

ieee_bib <- bibtex::read.bib(
  fixed_bib_path
)

length(ieee_bib)

stopifnot(
  length(ieee_bib) == 54
)

# 9.4.6 Extract DOI and author metadata

extract_bib_field <- function(value) {
  if (is.null(value) || length(value) == 0) {
    return(NA_character_)
  }
  result <- paste(
    as.character(value),
    collapse = ";"
  )
  if (trimws(result) == "") {
    return(NA_character_)
  }
  return(result)
}

ieee_bib_metadata <- data.frame(
  DOI = vapply(
    seq_along(ieee_bib),
    function(i) {
      extract_bib_field(ieee_bib[i]$doi)
    },
    FUN.VALUE = character(1)
  ),
  Title = vapply(
    seq_along(ieee_bib),
    function(i) {
      extract_bib_field(ieee_bib[i]$title)
    },
    FUN.VALUE = character(1)
  ),
  Authors = vapply(
    seq_along(ieee_bib),
    function(i) {
      extract_bib_field(ieee_bib[i]$author)
    },
    FUN.VALUE = character(1)
  ),
  stringsAsFactors = FALSE
)

rownames(ieee_bib_metadata) <- NULL

sum(is.na(ieee_bib_metadata$DOI))

sum(is.na(ieee_bib_metadata$Authors))

stopifnot(
  nrow(ieee_bib_metadata) == 54,
  all(!is.na(ieee_bib_metadata$Authors))
)

# 9.4.7 Match IEEE publications by DOI

ieee_bib_metadata$DOI_normalized <- normalize_doi(
  ieee_bib_metadata$DOI
)

ieee_target_doi <- normalize_doi(
  ieee_authors_before$DI
)

# Check duplicate DOI values

anyDuplicated(
  na.omit(ieee_bib_metadata$DOI_normalized)
)

# Match selected publications

bib_matched_indices <- match(
  ieee_target_doi,
  ieee_bib_metadata$DOI_normalized
)

# Number of matched publications

sum(!is.na(bib_matched_indices))

# Number of unmatched publications

sum(is.na(bib_matched_indices))

# Identify unmatched publications

ieee_authors_before[
  is.na(bib_matched_indices),
]

# Validate matching

stopifnot(
  length(bib_matched_indices) == 12,
  all(!is.na(ieee_target_doi)),
  all(!is.na(bib_matched_indices)),
  anyDuplicated(
    na.omit(ieee_bib_metadata$DOI_normalized)
  ) == 0
)

# 9.4.8 Compare author metadata

ieee_bib_selected <- ieee_bib_metadata[
  bib_matched_indices,
  ,
  drop = FALSE
]

rownames(ieee_bib_selected) <- NULL

author_comparison <- data.frame(
  DOI = ieee_target_doi,
  Title = ieee_authors_before$TI,
  Authors_CSV = ieee_authors_before$AU,
  Authors_BibTeX = ieee_bib_selected$Authors,
  stringsAsFactors = FALSE
)

print(author_comparison)

# Verify DOI alignment

identical(
  ieee_target_doi,
  ieee_bib_selected$DOI_normalized
)

# 9.4.9 Standardize author names

# 9.4.9.1 Inspect structured author information

first_ieee_entry <- ieee_bib[bib_matched_indices[1]]

first_ieee_authors <- first_ieee_entry$author

print(first_ieee_authors)

length(first_ieee_authors)

# Inspect individual author components

for (i in seq_along(first_ieee_authors)) {
  cat("\nAuthor", i, "\n")
  print(first_ieee_authors[i]$given)
  print(first_ieee_authors[i]$family)
}

# 9.4.9.2 Define author standardization function

standardize_author <- function(author) {
  family <- paste(author$family, collapse = " ")
  given <- paste(author$given, collapse = " ")
  given <- gsub("\\.", " ", given)
  given_parts <- unlist(
    strsplit(trimws(given), "[[:space:]]+")
  )
  given_parts <- given_parts[given_parts != ""]
  initials <- paste(
    substr(given_parts, 1, 1),
    collapse = ""
  )
  standardized <- toupper(
    trimws(paste(family, initials))
  )
  return(standardized)
}

# 9.4.9.3 Test author standardization

first_authors_standardized <- vapply(
  seq_along(first_ieee_authors),
  function(i) {
    standardize_author(first_ieee_authors[i])
  },
  FUN.VALUE = character(1)
)

print(first_authors_standardized)

paste(
  first_authors_standardized,
  collapse = ";"
)

# 9.4.9.4 Standardize all IEEE authors

ieee_authors_standardized <- vapply(
  bib_matched_indices,
  function(index) {
    authors <- ieee_bib[index]$author
    standardized_authors <- vapply(
      seq_along(authors),
      function(i) {
        standardize_author(authors[i])
      },
      FUN.VALUE = character(1)
    )
    paste(standardized_authors, collapse = ";")
  },
  FUN.VALUE = character(1)
)

print(ieee_authors_standardized)

length(ieee_authors_standardized)

sum(is.na(ieee_authors_standardized))

# 9.4.9.5 Compare original and standardized authors

author_standardization <- data.frame(
  DOI = ieee_authors_before$DI,
  Original_Authors = ieee_authors_before$AU,
  Standardized_Authors = ieee_authors_standardized,
  stringsAsFactors = FALSE
)

print(author_standardization)

count_authors <- function(x) {
  length(strsplit(x, ";", fixed = TRUE)[[1]])
}

author_standardization$Count_Before <- vapply(
  author_standardization$Original_Authors,
  count_authors,
  FUN.VALUE = integer(1)
)

author_standardization$Count_After <- vapply(
  author_standardization$Standardized_Authors,
  count_authors,
  FUN.VALUE = integer(1)
)

author_standardization$Same_Count <-
  author_standardization$Count_Before ==
  author_standardization$Count_After

print(author_standardization)

all(author_standardization$Same_Count)

# 9.4.9.6 Detect ambiguous author names

# Create individual author records

ieee_author_details <- do.call(
  rbind,
  lapply(seq_along(bib_matched_indices), function(i) {
    authors <- ieee_bib[bib_matched_indices[i]]$author
    standardized <- strsplit(
      ieee_authors_standardized[i],
      ";",
      fixed = TRUE
    )[[1]]
    data.frame(
      DOI = ieee_authors_before$DI[i],
      Full_Name = vapply(
        seq_along(authors),
        function(j) as.character(authors[j]),
        FUN.VALUE = character(1)
      ),
      Standardized_Name = standardized,
      stringsAsFactors = FALSE
    )
  })
)

rownames(ieee_author_details) <- NULL

print(ieee_author_details)

# Identify different full names sharing
# the same standardized name

author_name_mapping <- unique(
  ieee_author_details[
    , c("Full_Name", "Standardized_Name")
  ]
)

ambiguous_names <- names(
  which(
    table(author_name_mapping$Standardized_Name) > 1
  )
)

ambiguous_authors <- ieee_author_details[
  ieee_author_details$Standardized_Name %in%
    ambiguous_names,
]

print(ambiguous_authors)

length(ambiguous_names)

# Extract Scopus authors

scopus_author_names <- unique(
  trimws(
    unlist(
      strsplit(
        M_prepared$AU[M_prepared$DB == "SCOPUS"],
        ";",
        fixed = TRUE
      )
    )
  )
)

# Identify overlapping author names

cross_database_matches <- ieee_author_details[
  ieee_author_details$Standardized_Name %in%
    scopus_author_names,
]

print(cross_database_matches)

length(
  unique(cross_database_matches$Standardized_Name)
)

print(ambiguous_authors)

length(ambiguous_names)

print(cross_database_matches)

length(unique(cross_database_matches$Standardized_Name))

# 9.4.9.7 Verify cross-database author matches

# Identify Scopus publications containing WANG Q

scopus_wang <- M_prepared[
  M_prepared$DB == "SCOPUS" &
    vapply(
      M_prepared$AU,
      function(x) {
        "WANG Q" %in%
          trimws(strsplit(x, ";", fixed = TRUE)[[1]])
      },
      FUN.VALUE = logical(1)
    ),
  c("TI", "PY", "DI", "AU", "AF", "C1")
]

print(scopus_wang)

nrow(scopus_wang)

# 9.4.9.8 Resolve author name ambiguities

author_corrections <- data.frame(
  Database = c(
    "IEEE Xplore",
    "IEEE Xplore",
    "IEEE Xplore",
    "SCOPUS"
  ),
  Full_Name = c(
    "Zhimin Yang",
    "Zhengqi Yang",
    "Qiang Wang",
    "Qing Wang"
  ),
  Original_Name = c(
    "YANG Z",
    "YANG Z",
    "WANG Q",
    "WANG Q"
  ),
  Corrected_Name = c(
    "YANG ZHIMIN",
    "YANG Z ZHENGQI",
    "WANG QIANG",
    "WANG QING"
  ),
  stringsAsFactors = FALSE
)

author_corrections$Corrected_Name[2] <- "YANG ZHENGQI"

print(author_corrections)

# Create a corrected copy of IEEE author details

ieee_author_details_corrected <- ieee_author_details

# Apply IEEE author corrections

for (i in which(author_corrections$Database == "IEEE Xplore")) {
  matching_rows <-
    ieee_author_details_corrected$Full_Name ==
    author_corrections$Full_Name[i]
  stopifnot(sum(matching_rows) == 1)
  ieee_author_details_corrected$Standardized_Name[
    matching_rows
  ] <- author_corrections$Corrected_Name[i]
}

# Inspect corrected authors

ieee_author_details_corrected[
  ieee_author_details_corrected$Full_Name %in%
    author_corrections$Full_Name,
]

# Verify that no authors were removed

nrow(ieee_author_details_corrected)

length(unique(
  ieee_author_details_corrected$Standardized_Name
))

write.csv(
  author_corrections,
  "Results/09_Corpus_Preparation/Author_Disambiguation.csv",
  row.names = FALSE,
  fileEncoding = "UTF-8"
)

# 9.4.10 Update author metadata in the integrated dataset

# 9.4.10.1 Preserve original author metadata

M_prepared$AU_original <- M_prepared$AU
M_prepared$AF_original <- M_prepared$AF

# 9.4.10.2 Update IEEE author names

ieee_rows <- which(M_prepared$DB == "IEEE Xplore")

for (i in ieee_rows) {
  document_doi <- M_prepared$DI[i]
  document_authors <- ieee_author_details_corrected[
    ieee_author_details_corrected$DOI == document_doi,
    ,
    drop = FALSE
  ]
  stopifnot(nrow(document_authors) > 0)
  M_prepared$AU[i] <- paste(
    document_authors$Standardized_Name,
    collapse = ";"
  )
  M_prepared$AF[i] <- paste(
    document_authors$Full_Name,
    collapse = ";"
  )
}

# 9.4.10.3 Apply Scopus author correction

scopus_wang_row <- which(
  M_prepared$DB == "SCOPUS" &
    M_prepared$DI == "10.1117/12.2638739"
)

stopifnot(length(scopus_wang_row) == 1)

authors <- strsplit(
  M_prepared$AU[scopus_wang_row],
  ";",
  fixed = TRUE
)[[1]]

stopifnot(sum(authors == "WANG Q") == 1)

authors[authors == "WANG Q"] <- "WANG QING"

M_prepared$AU[scopus_wang_row] <- paste(
  authors,
  collapse = ";"
)

# 9.4.10.4 Verify updated author metadata

author_metadata_comparison <- M_prepared[
  c(ieee_rows, scopus_wang_row),
  c("DB", "DI", "AU_original", "AU", "AF")
]

print(author_metadata_comparison)

table(M_prepared$DB)

sum(is.na(M_prepared$AU))

sum(is.na(M_prepared$AF))

# 9.4.11 Final validation and export

# 9.4.11.1 Validate author counts

author_counts_before <- vapply(
  M_prepared$AU_original,
  count_authors,
  FUN.VALUE = integer(1)
)

author_counts_after <- vapply(
  M_prepared$AU,
  count_authors,
  FUN.VALUE = integer(1)
)

sum(author_counts_before)

sum(author_counts_after)

identical(
  author_counts_before,
  author_counts_after
)

# 9.4.11.3 Create author standardization summary

author_summary <- data.frame(
  Indicator = c(
    "Number of documents",
    "Total author occurrences",
    "Documents with missing AU",
    "Documents with missing AF",
    "Distinct author labels"
  ),
  Before = c(
    nrow(M_combined),
    sum(author_counts_before),
    sum(is.na(M_combined$AU)),
    sum(is.na(M_combined$AF)),
    length(unique(trimws(
      unlist(strsplit(M_combined$AU, ";"))
    )))
  ),
  After = c(
    nrow(M_prepared),
    sum(author_counts_after),
    sum(is.na(M_prepared$AU)),
    sum(is.na(M_prepared$AF)),
    length(unique(trimws(
      unlist(strsplit(M_prepared$AU, ";"))
    )))
  )
)

print(author_summary)

# 9.4.11.4 Export author standardization results

write.csv(
  author_metadata_comparison,
  "Results/09_Corpus_Preparation/Author_Metadata_Comparison.csv",
  row.names = FALSE,
  fileEncoding = "UTF-8"
)

write.csv(
  ieee_author_details_corrected,
  "Results/09_Corpus_Preparation/IEEE_Author_Details.csv",
  row.names = FALSE,
  fileEncoding = "UTF-8"
)

write.csv(
  author_summary,
  "Results/09_Corpus_Preparation/Author_Standardization_Summary.csv",
  row.names = FALSE
)

saveRDS(
  M_prepared,
  "Results/09_Corpus_Preparation/bibliometrix_authors_standardized.rds"
)

# 9.4.11.5 Verify exported files

M_authors_check <- readRDS(
  "Results/09_Corpus_Preparation/bibliometrix_authors_standardized.rds"
)

identical(M_prepared, M_authors_check)

identical(
  unname(author_counts_before),
  unname(author_counts_after)
)

all(author_counts_before == author_counts_after)

which(author_counts_before != author_counts_after)

# 9.4.11.1 Validate author counts

author_counts_before <- vapply(
  M_prepared$AU_original,
  count_authors,
  FUN.VALUE = integer(1),
  USE.NAMES = FALSE
)

author_counts_after <- vapply(
  M_prepared$AU,
  count_authors,
  FUN.VALUE = integer(1),
  USE.NAMES = FALSE
)

sum(author_counts_before)

sum(author_counts_after)

identical(
  author_counts_before,
  author_counts_after
)

# 9.4.11.2 Validate dataset integrity

unchanged_fields <- setdiff(
  names(M_combined),
  c("AU", "AF")
)

identical(
  M_combined[, unchanged_fields, drop = FALSE],
  M_prepared[, unchanged_fields, drop = FALSE]
)

identical(M_combined$TI, M_prepared$TI)

identical(M_combined$DI, M_prepared$DI)

identical(M_combined$DB, M_prepared$DB)

stopifnot(
  nrow(M_prepared) == 73,
  identical(author_counts_before, author_counts_after),
  identical(
    M_combined[, unchanged_fields, drop = FALSE],
    M_prepared[, unchanged_fields, drop = FALSE]
  )
)

cat("\nAuthor standardization completed successfully.\n")

# 9.5 Institution name standardization

# 9.5.1 Inspect existing affiliation metadata

affiliation_fields <- c(
  "C1",
  "C1_original",
  "C1_raw",
  "C1raw",
  "AU_UN",
  "AU1_UN",
  "AU_UN_NR"
)

affiliation_fields %in% names(M_prepared)

affiliation_metadata <- data.frame(
  Field = affiliation_fields,
  Missing_Scopus = sapply(
    M_prepared[
      M_prepared$DB == "SCOPUS",
      affiliation_fields
    ],
    function(x) {
      sum(is.na(x) | trimws(as.character(x)) == "")
    }
  ),
  Missing_IEEE = sapply(
    M_prepared[
      M_prepared$DB == "IEEE Xplore",
      affiliation_fields
    ],
    function(x) {
      sum(is.na(x) | trimws(as.character(x)) == "")
    }
  )
)

rownames(affiliation_metadata) <- NULL

print(affiliation_metadata)

# Inspect Scopus affiliation metadata

# Inspect IEEE affiliation metadata

print(
  M_prepared[
    M_prepared$DB == "IEEE Xplore",
    c("C1", "AU_UN", "AU1_UN", "AU_UN_NR")
  ]
)

# 9.5.2 Extract and inspect unique affiliations

# Extract affiliations from all documents

all_affiliations <- unlist(
  strsplit(
    M_prepared$C1,
    ";",
    fixed = TRUE
  )
)

all_affiliations <- trimws(all_affiliations)

all_affiliations <- all_affiliations[
  !is.na(all_affiliations) &
  all_affiliations != ""
]

# Extract distinct affiliations

unique_affiliations <- sort(
  unique(all_affiliations)
)

# Inspect affiliation counts

length(all_affiliations)

length(unique_affiliations)

# Compute affiliation frequencies

affiliation_freq <- sort(
  table(all_affiliations),
  decreasing = TRUE
)

# Create affiliation inventory

affiliation_inventory <- data.frame(
  Affiliation = names(affiliation_freq),
  Frequency = as.integer(affiliation_freq),
  stringsAsFactors = FALSE
)

# Display all distinct affiliations

print(
  affiliation_inventory,
  row.names = FALSE
)

# Save affiliation inventory

write.csv(
  affiliation_inventory,
  "Results/09_Corpus_Preparation/Affiliation_Inventory.csv",
  row.names = FALSE,
  fileEncoding = "UTF-8"
)

# Verify export

file.exists(
  "Results/09_Corpus_Preparation/Affiliation_Inventory.csv"
)

# 9.5.3 Create institution thesaurus

# 9.5.3.1 Inspect incomplete and ambiguous affiliations

ambiguous_affiliations <- c(
  "GUANGDONG, DONGGUAN, 523000, CHINA",
  "LTD, JINAN, 250000, CHINA",
  "RANDD DEPARTMENT, BUCHAREST, ROMANIA",
  "VIT, MAHARASHTRA, PUNE, INDIA",
  "COMPUTER SCIENCE AND ENGINEERING RVITM, BENGALURU, INDIA"
)

for (affiliation in ambiguous_affiliations) {
  matching_rows <- vapply(
    M_prepared$C1,
    function(x) {
      if (is.na(x)) {
        return(FALSE)
      }
      affiliation %in% trimws(
        strsplit(x, ";", fixed = TRUE)[[1]]
      )
    },
    FUN.VALUE = logical(1)
  )
  cat("\n====================================\n")
  cat("Affiliation:", affiliation, "\n")
  cat("====================================\n")
  print(
    M_prepared[
      matching_rows,
      c("DB", "TI", "DI", "C1", "C1_original", "C1_raw")
    ]
  )
}

# 9.5.3.2 Create institution mapping

institution_thesaurus <- read.csv(
  "Results/09_Corpus_Preparation/Institution_Thesaurus.csv",
  stringsAsFactors = FALSE,
  fileEncoding = "UTF-8-BOM"
)

# Number of original affiliations

length(
  unique(institution_thesaurus$Original_Affiliation)
)

# Number of standardized institutions

length(
  unique(institution_thesaurus$Standardized_Institution)
)

# Mapping status

table(institution_thesaurus$Status)

# 9.5.3.3 Validate institution mapping

# Check duplicated original affiliations

anyDuplicated(
  institution_thesaurus$Original_Affiliation
)

# Check missing standardized institution names

sum(
  is.na(institution_thesaurus$Standardized_Institution) |
  trimws(institution_thesaurus$Standardized_Institution) == ""
)

# Check affiliations missing from the thesaurus

setdiff(
  unique_affiliations,
  institution_thesaurus$Original_Affiliation
)

# Check unexpected affiliations

setdiff(
  institution_thesaurus$Original_Affiliation,
  unique_affiliations
)

# Verify complete correspondence

setequal(
  unique_affiliations,
  institution_thesaurus$Original_Affiliation
)

# Inspect mappings requiring review

print(
  institution_thesaurus[
    institution_thesaurus$Status == "Review interpretation",
  ],
  row.names = FALSE
)

# 9.5.4 Apply institution thesaurus

# 9.5.4.1 Create institution lookup

institution_lookup <- setNames(
  institution_thesaurus$Standardized_Institution,
  institution_thesaurus$Original_Affiliation
)

length(institution_lookup)

# Validate lookup

stopifnot(
  length(institution_lookup) == 139,
  anyDuplicated(names(institution_lookup)) == 0,
  all(!is.na(institution_lookup))
)

# 9.5.4.2 Create institution normalization function

normalize_institutions <- function(x) {
  if (is.na(x) || trimws(x) == "") {
    return(NA_character_)
  }
  affiliations <- trimws(
    strsplit(x, ";", fixed = TRUE)[[1]]
  )
  affiliations <- affiliations[affiliations != ""]
  institutions <- unname(
    institution_lookup[affiliations]
  )
  if (any(is.na(institutions))) {
    stop("Unmapped affiliation detected.")
  }
  institutions <- unique(institutions)
  paste(institutions, collapse = ";")
}

# 9.5.4.3 Test institution normalization

test_affiliations <- head(
  M_prepared$C1[M_prepared$DB == "IEEE Xplore"],
  3
)

test_institutions <- vapply(
  test_affiliations,
  normalize_institutions,
  FUN.VALUE = character(1),
  USE.NAMES = FALSE
)

institution_test <- data.frame(
  Original_Affiliations = test_affiliations,
  Standardized_Institutions = test_institutions
)

print(institution_test)

# 9.5.4.4 Apply normalization to the entire dataset

# Preserve existing institution metadata

M_prepared$AU_UN_original <- M_prepared$AU_UN

# Apply institution thesaurus

M_prepared$AU_UN <- vapply(
  M_prepared$C1,
  normalize_institutions,
  FUN.VALUE = character(1),
  USE.NAMES = FALSE
)

# Inspect standardized institutions

M_prepared$AU_UN[
  M_prepared$DB == "IEEE Xplore"
]

# Check dataset dimensions

# Check missing institution metadata

sum(is.na(M_prepared$AU_UN))

sum(
  is.na(M_prepared$AU_UN) |
    trimws(M_prepared$AU_UN) == ""
)

# 9.5.5 Validate institution metadata

# 9.5.5.1 Verify institution coverage

institution_coverage <- data.frame(
  Database = c("SCOPUS", "IEEE Xplore"),
  Documents = c(
    sum(M_prepared$DB == "SCOPUS"),
    sum(M_prepared$DB == "IEEE Xplore")
  ),
  Missing_Before = c(
    sum(is.na(
      M_prepared$AU_UN_original[
        M_prepared$DB == "SCOPUS"
      ]
    )),
    sum(is.na(
      M_prepared$AU_UN_original[
        M_prepared$DB == "IEEE Xplore"
      ]
    ))
  ),
  Missing_After = c(
    sum(is.na(
      M_prepared$AU_UN[
        M_prepared$DB == "SCOPUS"
      ]
    )),
    sum(is.na(
      M_prepared$AU_UN[
        M_prepared$DB == "IEEE Xplore"
      ]
    ))
  )
)

print(institution_coverage)

stopifnot(
  nrow(M_prepared) == 73,
  all(!is.na(M_prepared$AU_UN)),
  all(trimws(M_prepared$AU_UN) != ""),
  identical(M_prepared$C1, M_combined$C1)
)

# 9.5.5.2 Analyze standardized institution frequencies

# Extract standardized institutions

all_institutions <- unlist(
  strsplit(
    M_prepared$AU_UN,
    ";",
    fixed = TRUE
  )
)

all_institutions <- trimws(all_institutions)

all_institutions <- all_institutions[
  !is.na(all_institutions) &
    all_institutions != ""
]

# Total institution-document occurrences

length(all_institutions)

# Number of distinct institutions

length(unique(all_institutions))

# Institution frequencies

institution_freq <- sort(
  table(all_institutions),
  decreasing = TRUE
)

# Create institution frequency dataframe

institution_frequencies <- data.frame(
  Institution = names(institution_freq),
  Publications = as.integer(institution_freq),
  stringsAsFactors = FALSE
)

# Display the 20 most productive institutions

print(
  head(institution_frequencies, 20),
  row.names = FALSE
)

# 9.5.5.3 Validate standardized institution frequencies

# Check institutions missing from the dataset

setdiff(
  unique(institution_thesaurus$Standardized_Institution),
  unique(all_institutions)
)

# Check unexpected institution names

setdiff(
  unique(all_institutions),
  institution_thesaurus$Standardized_Institution
)

# Verify complete correspondence

setequal(
  unique(all_institutions),
  institution_thesaurus$Standardized_Institution
)

# Validate institution frequencies

stopifnot(
  nrow(institution_frequencies) == 109,
  sum(institution_frequencies$Publications) ==
    length(all_institutions),
  all(institution_frequencies$Publications <=
        nrow(M_prepared))
)

# 9.5.6 Export institution standardization results

# 9.5.6.1 Create institution standardization summary

institution_summary <- data.frame(
  Indicator = c(
    "Number of documents",
    "Original affiliation occurrences",
    "Distinct original affiliations",
    "Standardized institution-document occurrences",
    "Distinct standardized institutions",
    "Documents with missing institutions before",
    "Documents with missing institutions after",
    "Institution metadata coverage before (%)",
    "Institution metadata coverage after (%)"
  ),
  Value = c(
    nrow(M_prepared),
    length(all_affiliations),
    length(unique_affiliations),
    length(all_institutions),
    length(unique(all_institutions)),
    sum(institution_coverage$Missing_Before),
    sum(institution_coverage$Missing_After),
    round(
      (1 - sum(institution_coverage$Missing_Before) /
         nrow(M_prepared)) * 100,
      2
    ),
    round(
      (1 - sum(institution_coverage$Missing_After) /
         nrow(M_prepared)) * 100,
      2
    )
  )
)

print(institution_summary)

# 9.5.6.2 Export institution reports

write.csv(
  institution_summary,
  "Results/09_Corpus_Preparation/Institution_Standardization_Summary.csv",
  row.names = FALSE,
  fileEncoding = "UTF-8"
)

write.csv(
  institution_frequencies,
  "Results/09_Corpus_Preparation/Institution_Frequencies.csv",
  row.names = FALSE,
  fileEncoding = "UTF-8"
)

write.csv(
  institution_coverage,
  "Results/09_Corpus_Preparation/Institution_Metadata_Coverage.csv",
  row.names = FALSE,
  fileEncoding = "UTF-8"
)

institution_metadata_comparison <- M_prepared[
  , c(
    "DB",
    "TI",
    "DI",
    "C1",
    "AU_UN_original",
    "AU_UN"
  )
]

write.csv(
  institution_metadata_comparison,
  "Results/09_Corpus_Preparation/Institution_Metadata_Comparison.csv",
  row.names = FALSE,
  fileEncoding = "UTF-8"
)

# 9.5.6.3 Save standardized dataset

saveRDS(
  M_prepared,
  "Results/09_Corpus_Preparation/bibliometrix_institutions_standardized.rds"
)

# 9.5.6.4 Verify saved results

M_institutions_check <- readRDS(
  "Results/09_Corpus_Preparation/bibliometrix_institutions_standardized.rds"
)

identical(
  M_prepared,
  M_institutions_check
)

stopifnot(
  identical(M_prepared, M_institutions_check),
  nrow(M_institutions_check) == 73,
  ncol(M_institutions_check) == 60,
  all(!is.na(M_institutions_check$AU_UN))
)

cat(
  "\nInstitution standardization completed successfully.\n"
)

# 9.6 Source title standardization

# 9.6.1 Inspect source metadata

source_fields <- c(
  "SO",
  "JI",
  "J9",
  "ISSN",
  "ISBN",
  "Conference.name",
  "PU"
)

source_fields %in% names(M_prepared)

# 9.6.1.1 Check source metadata completeness

source_completeness <- do.call(
  rbind,
  lapply(unique(M_prepared$DB), function(db) {
    subset_db <- M_prepared[
      M_prepared$DB == db,
    ]
    missing_values <- sapply(
      subset_db[source_fields],
      function(x) {
        sum(
          is.na(x) |
          trimws(as.character(x)) == ""
        )
      }
    )
    data.frame(
      Database = db,
      Field = source_fields,
      Documents = nrow(subset_db),
      Available = nrow(subset_db) -
        as.integer(missing_values),
      Missing = as.integer(missing_values),
      Coverage_Percent = round(
        (1 - missing_values / nrow(subset_db)) * 100,
        2
      ),
      row.names = NULL
    )
  })
)

print(source_completeness)

# 9.6.1.2 Inspect source titles

source_metadata <- M_prepared[
  , c(
    "DB",
    "SO",
    "JI",
    "J9",
    "ISSN",
    "ISBN",
    "Conference.name",
    "PY",
    "DT"
  )
]

print(
  source_metadata,
  row.names = FALSE
)

# 9.6.1.3 Inspect source title frequencies

length(unique(M_prepared$SO))

source_freq_before <- sort(
  table(M_prepared$SO),
  decreasing = TRUE
)

print(source_freq_before)

sum(source_freq_before)

# 9.6.2 Basic source title normalization

# 9.6.2.1 Preserve original source titles

M_prepared$SO_original <- M_combined$SO

length(M_prepared$SO_original)

identical(
  M_prepared$SO,
  M_prepared$SO_original
)

# 9.6.2.2 Create normalization function

normalize_source <- function(x) {
  if (is.na(x) || trimws(x) == "") {
    return(NA_character_)
  }
  x <- trimws(x)
  x <- gsub(
    "[[:space:]]+",
    " ",
    x
  )
  x <- toupper(x)
  return(x)
}

# 9.6.2.3 Test normalization

test_sources <- M_prepared$SO[
  M_prepared$DB == "IEEE Xplore"
]

source_test <- data.frame(
  Original = test_sources,
  Standardized = vapply(
    test_sources,
    normalize_source,
    FUN.VALUE = character(1),
    USE.NAMES = FALSE
  )
)

print(source_test, row.names = FALSE)

# 9.6.2.4 Check potential source merging

sources_normalized <- vapply(
  M_prepared$SO_original,
  normalize_source,
  FUN.VALUE = character(1),
  USE.NAMES = FALSE
)

length(unique(M_prepared$SO_original))

length(unique(sources_normalized))

source_freq_normalized <- sort(
  table(sources_normalized),
  decreasing = TRUE
)

print(source_freq_normalized)

sum(source_freq_normalized)

# 9.6.4 Apply source standardization

M_prepared$SO <- sources_normalized

length(unique(M_prepared$SO))

sum(is.na(M_prepared$SO))

# 9.6.4.1 Compare original and standardized sources

source_comparison <- data.frame(
  Database = M_prepared$DB,
  DOI = M_prepared$DI,
  Title = M_prepared$TI,
  Original_Source = M_prepared$SO_original,
  Standardized_Source = M_prepared$SO,
  stringsAsFactors = FALSE
)

source_comparison$Modified <-
  source_comparison$Original_Source !=
  source_comparison$Standardized_Source

table(source_comparison$Modified)

table(
  source_comparison$Database,
  source_comparison$Modified
)

# 9.6.5 Validate standardized sources

# 9.6.5.1 Validate source metadata

stopifnot(
  nrow(M_prepared) == 73,
  length(unique(M_prepared$SO)) == 65,
  all(!is.na(M_prepared$SO)),
  all(trimws(M_prepared$SO) != ""),
  identical(
    M_prepared$SO_original,
    M_combined$SO
  ),
  identical(
    M_prepared$SO,
    sources_normalized
  ),
  identical(
    M_prepared$TI,
    M_combined$TI
  )
)

cat(
  "\nSource metadata validation completed successfully.\n"
)

# 9.6.5.2 Generate standardization summary

source_summary <- data.frame(
  Indicator = c(
    "Number of documents",
    "Distinct sources",
    "Missing source titles",
    "Modified source titles"
  ),
  Before = c(
    nrow(M_combined),
    length(unique(M_prepared$SO_original)),
    sum(is.na(M_prepared$SO_original)),
    0
  ),
  After = c(
    nrow(M_prepared),
    length(unique(M_prepared$SO)),
    sum(is.na(M_prepared$SO)),
    sum(source_comparison$Modified)
  )
)

print(source_summary)

# 9.6.6 Export results and checkpoint

# 9.6.6.1 Generate source frequency table

source_frequency <- data.frame(
  Source = names(source_freq_normalized),
  Publications = as.integer(source_freq_normalized),
  stringsAsFactors = FALSE
)

nrow(source_frequency)

sum(source_frequency$Publications)

# 9.6.6.2 Export source standardization reports

write.csv(
  source_comparison,
  "Results/09_Corpus_Preparation/Source_Metadata_Comparison.csv",
  row.names = FALSE,
  fileEncoding = "UTF-8"
)

write.csv(
  source_summary,
  "Results/09_Corpus_Preparation/Source_Standardization_Summary.csv",
  row.names = FALSE
)

write.csv(
  source_frequency,
  "Results/09_Corpus_Preparation/Source_Frequency.csv",
  row.names = FALSE,
  fileEncoding = "UTF-8"
)

# 9.6.6.3 Save dataset checkpoint

saveRDS(
  M_prepared,
  "Results/09_Corpus_Preparation/bibliometrix_sources_standardized.rds"
)

# 9.6.6.4 Verify exported files

source_output_files <- c(
  "Source_Metadata_Comparison.csv",
  "Source_Standardization_Summary.csv",
  "Source_Frequency.csv",
  "bibliometrix_sources_standardized.rds"
)

source_export_check <- data.frame(
  File = source_output_files,
  Exists = file.exists(
    file.path(
      "Results/09_Corpus_Preparation",
      source_output_files
    )
  )
)

print(source_export_check)

stopifnot(all(source_export_check$Exists))

# 9.6.6.5 Validate saved checkpoint

M_sources_check <- readRDS(
  "Results/09_Corpus_Preparation/bibliometrix_sources_standardized.rds"
)

identical(M_sources_check, M_prepared)

stopifnot(
  identical(M_sources_check, M_prepared),
  nrow(M_sources_check) == 73,
  ncol(M_sources_check) == 61,
  nrow(source_frequency) == 65,
  sum(source_frequency$Publications) == 73
)

cat(
  "\nSource standardization completed successfully.\n"
)

# 9.7 Derived metadata preparation

# 9.7.1 Inspect derived metadata

derived_fields <- c(
  "SR",
  "SR_FULL",
  "AU_UN",
  "AU1_UN",
  "AU_UN_NR",
  "KW_Merged",
  "J9",
  "JI",
  "UT",
  "TI_raw",
  "AB_raw",
  "DE_raw",
  "C1raw"
)

derived_fields %in% names(M_prepared)

# 9.7.2 Assess derived metadata completeness

count_missing <- function(x) {
  sum(
    is.na(x) |
      trimws(as.character(x)) == ""
  )
}

derived_metadata_completeness <- data.frame(
  Field = derived_fields,
  Missing_Scopus = sapply(
    M_prepared[
      M_prepared$DB == "SCOPUS",
      derived_fields
    ],
    count_missing
  ),
  Missing_IEEE = sapply(
    M_prepared[
      M_prepared$DB == "IEEE Xplore",
      derived_fields
    ],
    count_missing
  )
)

rownames(derived_metadata_completeness) <- NULL

derived_metadata_completeness$Missing_Total <-
  derived_metadata_completeness$Missing_Scopus +
  derived_metadata_completeness$Missing_IEEE

derived_metadata_completeness$Completeness_Percent <-
  round(
    (1 - derived_metadata_completeness$Missing_Total /
       nrow(M_prepared)) * 100,
    2
  )

print(derived_metadata_completeness)

# 9.7.3 Inspect existing field formats

packageVersion("bibliometrix")

# 9.7.4 Derived metadata reconstruction

# 9.7.4.1 Inspect Bibliometrix internal functions

bibliometrix_functions <- ls(
  asNamespace("bibliometrix"),
  all.names = TRUE
)

grep(
  "meta|convert|affil|short|reference|duplic",
  bibliometrix_functions,
  value = TRUE,
  ignore.case = TRUE
)

# 9.7.4.2 Inspect metadata extraction function

getAnywhere("metaTagExtraction")

# 9.7.4.3 Inspect short reference generation

find_functions_using_field <- function(field) {
  ns <- asNamespace("bibliometrix")
  objects <- ls(ns, all.names = TRUE)
  matches <- vapply(
    objects,
    function(object_name) {
      obj <- get(object_name, envir = ns)
      if (!is.function(obj)) {
        return(FALSE)
      }
      code <- paste(
        deparse(body(obj)),
        collapse = "\n"
      )
      grepl(field, code, fixed = TRUE)
    },
    FUN.VALUE = logical(1)
  )
  objects[matches]
}

find_functions_using_field("SR_FULL")

find_functions_using_field("AU_UN_NR")

find_functions_using_field("KW_Merged")

# 9.7.4.4 Inspect specific internal functions

getAnywhere("SR")

getAnywhere("AU_UN")

getAnywhere("mergeKeywords")

# 9.7.4.5 Inspect function arguments

args(
  getFromNamespace("SR", "bibliometrix")
)

args(
  getFromNamespace("AU_UN", "bibliometrix")
)

args(
  getFromNamespace("mergeKeywords", "bibliometrix")
)

# 9.7.4.6 Reconstruct bibliographic identifiers

# 9.7.4.6.1 Retrieve Bibliometrix SR implementation

sr_function <- getFromNamespace(
  "SR",
  "bibliometrix"
)

print(sr_function)

# 9.7.4.6.2 Inspect required metadata

sr_fields <- c(
  "AU",
  "PY",
  "SO",
  "J9",
  "JI",
  "VL",
  "Page.start",
  "DI",
  "SR",
  "SR_FULL"
)

print(
  head(
    M_prepared[
      M_prepared$DB == "SCOPUS",
      sr_fields
    ],
    5
  ),
  row.names = FALSE
)

print(
  M_prepared[
    M_prepared$DB == "IEEE Xplore",
    sr_fields
  ],
  row.names = FALSE
)

# 9.7.4.6.3 Test bibliographic identifier reconstruction

M_sr_test <- M_prepared

M_sr_test <- sr_function(M_sr_test)

sum(is.na(M_sr_test$SR))

sum(is.na(M_sr_test$SR_FULL))

sum(is.na(M_sr_test$J9))

anyDuplicated(M_sr_test$SR)

# 9.7.4.6.4 Inspect reconstructed IEEE identifiers

print(
  M_sr_test[
    M_sr_test$DB == "IEEE Xplore",
    c("AU", "PY", "J9", "SR", "SR_FULL")
  ],
  row.names = FALSE
)

# 9.7.4.6.5 Verify existing Scopus identifiers

scopus_rows <- which(
  M_prepared$DB == "SCOPUS"
)

sr_scopus_comparison <- data.frame(
  DOI = M_prepared$DI[scopus_rows],
  Original_SR = M_prepared$SR[scopus_rows],
  Reconstructed_SR = M_sr_test$SR[scopus_rows],
  stringsAsFactors = FALSE
)

sr_scopus_comparison$Modified <-
  sr_scopus_comparison$Original_SR !=
  sr_scopus_comparison$Reconstructed_SR

table(sr_scopus_comparison$Modified)

print(
  sr_scopus_comparison[
    sr_scopus_comparison$Modified,
  ],
  row.names = FALSE
)

modified_sr_fields <- names(M_prepared)[
  !vapply(
    names(M_prepared),
    function(field) {
      identical(
        M_prepared[[field]],
        M_sr_test[[field]]
      )
    },
    FUN.VALUE = logical(1)
  )
]

# 9.7.4.6.6 Apply reconstructed bibliographic identifiers

stopifnot(
  identical(dim(M_prepared), dim(M_sr_test)),
  identical(M_prepared$TI, M_sr_test$TI),
  identical(M_prepared$DI, M_sr_test$DI),
  identical(M_prepared$AU, M_sr_test$AU),
  all(!is.na(M_sr_test$SR)),
  all(!is.na(M_sr_test$SR_FULL)),
  all(!is.na(M_sr_test$J9)),
  anyDuplicated(M_sr_test$SR) == 0,
  setequal(
    modified_sr_fields,
    c("J9", "SR_FULL", "SR")
  ),
  all(!sr_scopus_comparison$Modified)
)

M_prepared$J9 <- M_sr_test$J9

M_prepared$SR <- M_sr_test$SR

M_prepared$SR_FULL <- M_sr_test$SR_FULL

cat("\nBibliographic identifiers reconstructed successfully.\n")

# 9.7.4.6.7 Create reconstruction report

sr_reconstruction_report <- data.frame(
  Database = M_prepared$DB,
  DOI = M_prepared$DI,
  Title = M_prepared$TI,
  Original_J9 = M_combined$J9,
  Reconstructed_J9 = M_prepared$J9,
  Original_SR = M_combined$SR,
  Reconstructed_SR = M_prepared$SR,
  Original_SR_FULL = M_combined$SR_FULL,
  Reconstructed_SR_FULL = M_prepared$SR_FULL,
  stringsAsFactors = FALSE
)

sr_reconstruction_report$Status <- ifelse(
  is.na(sr_reconstruction_report$Original_SR),
  "Reconstructed",
  ifelse(
    sr_reconstruction_report$Original_SR ==
      sr_reconstruction_report$Reconstructed_SR,
    "Preserved",
    "Modified"
  )
)

table(sr_reconstruction_report$Status)

table(
  sr_reconstruction_report$Database,
  sr_reconstruction_report$Status
)

# 9.7.4.6.8 Save reconstruction report

write.csv(
  sr_reconstruction_report,
  "Results/09_Corpus_Preparation/Bibliographic_Identifier_Reconstruction.csv",
  row.names = FALSE,
  fileEncoding = "UTF-8"
)

file.exists(
  "Results/09_Corpus_Preparation/Bibliographic_Identifier_Reconstruction.csv"
)

# 9.7.4.7 Document identifier reconstruction

# 9.7.4.7.1 Inspect existing document identifiers

print(
  M_prepared[
    M_prepared$DB == "IEEE Xplore",
    c("DI", "UT", "URL")
  ],
  row.names = FALSE
)

# 9.7.4.7.2 Extract IEEE document identifiers

ieee_document_ids <- names(ieee_bib)[
  bib_matched_indices
]

length(ieee_document_ids)

sum(is.na(ieee_document_ids))

anyDuplicated(ieee_document_ids)

# 9.7.4.7.3 Verify document identifier correspondence

ieee_rows <- which(
  M_prepared$DB == "IEEE Xplore"
)

ieee_identifier_comparison <- data.frame(
  DOI = M_prepared$DI[ieee_rows],
  Title = M_prepared$TI[ieee_rows],
  Document_ID = ieee_document_ids,
  URL = M_prepared$URL[ieee_rows],
  stringsAsFactors = FALSE
)

print(
  ieee_identifier_comparison,
  row.names = FALSE
)

identical(
  M_prepared$DI[ieee_rows],
  ieee_bib_metadata$DOI_normalized[
    bib_matched_indices
  ]
)

# 9.7.4.7.4 Reconstruct IEEE document identifiers

ieee_url_ids <- sub(
  ".*arnumber=([0-9]+).*",
  "\\1",
  M_prepared$URL[ieee_rows]
)

identical(
  unname(ieee_document_ids),
  unname(ieee_url_ids)
)

stopifnot(
  identical(
    unname(ieee_document_ids),
    unname(ieee_url_ids)
  )
)

M_prepared$UT[ieee_rows] <- paste0(
  "IEEE:",
  ieee_document_ids
)

M_prepared[ieee_rows, c("DI", "UT")]

# 9.7.4.7.5 Validate document identifiers

sum(is.na(M_prepared$UT))

sum(trimws(M_prepared$UT) == "", na.rm = TRUE)

anyDuplicated(M_prepared$UT)

length(unique(M_prepared$UT))

identical(
  M_prepared$UT[M_prepared$DB == "SCOPUS"],
  M_combined$UT[M_combined$DB == "SCOPUS"]
)

table(M_prepared$DB)

stopifnot(
  nrow(M_prepared) == 73,
  !anyNA(M_prepared$UT),
  all(trimws(M_prepared$UT) != ""),
  anyDuplicated(M_prepared$UT) == 0,
  identical(
    M_prepared$UT[M_prepared$DB == "SCOPUS"],
    M_combined$UT[M_combined$DB == "SCOPUS"]
  )
)

# 9.7.4.7.6 Export document identifier reconstruction report

ieee_identifier_comparison$UT <-
  M_prepared$UT[ieee_rows]

write.csv(
  ieee_identifier_comparison,
  paste0(
    "Results/09_Corpus_Preparation/",
    "Document_Identifier_Reconstruction.csv"
  ),
  row.names = FALSE,
  fileEncoding = "UTF-8"
)

file.exists(
  paste0(
    "Results/09_Corpus_Preparation/",
    "Document_Identifier_Reconstruction.csv"
  )
)

cat("\nDocument identifier reconstruction completed successfully.\n")

# 9.7.5 Final derived metadata validation

# 9.7.5.1 Compare metadata completeness

derived_metadata_final <- data.frame(
  Field = derived_fields,
  Missing_Before = sapply(
    M_combined[derived_fields],
    count_missing
  ),
  Missing_After = sapply(
    M_prepared[derived_fields],
    count_missing
  )
)

rownames(derived_metadata_final) <- NULL

derived_metadata_final$Completeness_Before <- round(
  (1 - derived_metadata_final$Missing_Before /
     nrow(M_combined)) * 100,
  2
)

derived_metadata_final$Completeness_After <- round(
  (1 - derived_metadata_final$Missing_After /
     nrow(M_prepared)) * 100,
  2
)

derived_metadata_final$Improvement <- round(
  derived_metadata_final$Completeness_After -
    derived_metadata_final$Completeness_Before,
  2
)

print(derived_metadata_final)

# 9.7.5.2 Verify essential derived metadata

essential_derived_fields <- c(
  "SR",
  "SR_FULL",
  "AU_UN",
  "J9",
  "UT"
)

essential_metadata_missing <- sapply(
  M_prepared[essential_derived_fields],
  count_missing
)

print(essential_metadata_missing)

anyDuplicated(M_prepared$SR)

anyDuplicated(M_prepared$UT)

stopifnot(
  nrow(M_prepared) == 73,
  all(essential_metadata_missing == 0),
  anyDuplicated(M_prepared$SR) == 0,
  anyDuplicated(M_prepared$UT) == 0
)

# 9.7.5.3 Inspect remaining metadata limitations

remaining_metadata_limitations <-
  derived_metadata_final[
    derived_metadata_final$Missing_After > 0,
  ]

print(remaining_metadata_limitations)

# 9.7.6 Export derived metadata preparation results

# 9.7.6.1 Export completeness reports

write.csv(
  derived_metadata_final,
  "Results/09_Corpus_Preparation/Derived_Metadata_Completeness.csv",
  row.names = FALSE
)

write.csv(
  remaining_metadata_limitations,
  "Results/09_Corpus_Preparation/Remaining_Metadata_Limitations.csv",
  row.names = FALSE
)

# 9.7.6.2 Export reconstruction summary

derived_metadata_summary <- data.frame(
  Indicator = c(
    "Number of documents",
    "Missing essential metadata values",
    "Unique document identifiers",
    "Unique bibliographic identifiers"
  ),
  Before = c(
    nrow(M_combined),
    sum(sapply(
      M_combined[essential_derived_fields],
      count_missing
    )),
    length(unique(na.omit(M_combined$UT))),
    length(unique(na.omit(M_combined$SR)))
  ),
  After = c(
    nrow(M_prepared),
    sum(sapply(
      M_prepared[essential_derived_fields],
      count_missing
    )),
    length(unique(na.omit(M_prepared$UT))),
    length(unique(na.omit(M_prepared$SR)))
  )
)

print(derived_metadata_summary)

write.csv(
  derived_metadata_summary,
  "Results/09_Corpus_Preparation/Derived_Metadata_Summary.csv",
  row.names = FALSE
)

# 9.7.6.3 Save dataset checkpoint

saveRDS(
  M_prepared,
  "Results/09_Corpus_Preparation/bibliometrix_derived_metadata_prepared.rds"
)

# 9.7.6.4 Verify exported files

derived_output_files <- c(
  "Derived_Metadata_Completeness.csv",
  "Remaining_Metadata_Limitations.csv",
  "Derived_Metadata_Summary.csv",
  "bibliometrix_derived_metadata_prepared.rds"
)

derived_output_check <- data.frame(
  File = derived_output_files,
  Exists = file.exists(
    file.path(
      "Results/09_Corpus_Preparation",
      derived_output_files
    )
  )
)

print(derived_output_check)

stopifnot(all(derived_output_check$Exists))

# 9.7.6.5 Validate saved dataset

M_derived_check <- readRDS(
  "Results/09_Corpus_Preparation/bibliometrix_derived_metadata_prepared.rds"
)

identical(M_prepared, M_derived_check)

table(M_derived_check$DB)

stopifnot(
  identical(M_prepared, M_derived_check),
  nrow(M_derived_check) == 73
)

cat("\nDerived metadata preparation completed successfully.\n")

# 9.8 Keyword thesaurus update

# 9.8.1 Load previous keyword thesaurus

keyword_thesaurus_path <-
  "Results/02_Thesaurus/keyword_thesaurus.csv"

file.exists(keyword_thesaurus_path)

keyword_thesaurus_previous <- read.csv(
  keyword_thesaurus_path,
  stringsAsFactors = FALSE
)

print(keyword_thesaurus_previous)

length(unique(
  keyword_thesaurus_previous$Standardized_Keyword
))

anyDuplicated(
  keyword_thesaurus_previous$Original_Keyword
)

# 9.8.2 Extract author keywords

extract_keywords <- function(x) {
  x <- x[!is.na(x)]
  terms <- unlist(strsplit(x, ";"))
  terms <- tolower(trimws(terms))
  terms <- terms[terms != ""]
  return(terms)
}

keywords_combined <- extract_keywords(
  M_prepared$DE
)

keywords_scopus <- extract_keywords(
  M_prepared$DE[M_prepared$DB == "SCOPUS"]
)

keywords_ieee <- extract_keywords(
  M_prepared$DE[M_prepared$DB == "IEEE Xplore"]
)

keyword_freq_combined <- sort(
  table(keywords_combined),
  decreasing = TRUE
)

keyword_freq_scopus <- sort(
  table(keywords_scopus),
  decreasing = TRUE
)

keyword_freq_ieee <- sort(
  table(keywords_ieee),
  decreasing = TRUE
)

print(keyword_freq_combined)

print(keyword_freq_ieee)

# 9.8.3 Compare keyword inventories

keyword_inventory_summary <- data.frame(
  Dataset = c(
    "Scopus",
    "IEEE Xplore",
    "Combined"
  ),
  Documents = c(
    sum(M_prepared$DB == "SCOPUS"),
    sum(M_prepared$DB == "IEEE Xplore"),
    nrow(M_prepared)
  ),
  Distinct_Keywords = c(
    length(keyword_freq_scopus),
    length(keyword_freq_ieee),
    length(keyword_freq_combined)
  ),
  Total_Keyword_Occurrences = c(
    length(keywords_scopus),
    length(keywords_ieee),
    length(keywords_combined)
  )
)

print(keyword_inventory_summary)

new_ieee_keywords <- sort(
  setdiff(
    names(keyword_freq_ieee),
    names(keyword_freq_scopus)
  )
)

length(new_ieee_keywords)

print(new_ieee_keywords)

common_keywords <- sort(
  intersect(
    names(keyword_freq_ieee),
    names(keyword_freq_scopus)
  )
)

length(common_keywords)

print(common_keywords)

# 9.8.4 Update keyword thesaurus

# 9.8.4.1 Define additional normalization rules

keyword_thesaurus_additional <- data.frame(
  Original_Keyword = c(
    "decision trees",
    "multi linear regression",
    "pre-processing",
    "price predictions",
    "svm model",
    "svr",
    "xgb regression",
    "pearson product moment correlation",
    "pearson’s correlation coefficient",
    "used vehicle price prediction"
  ),
  Standardized_Keyword = c(
    "decision tree",
    "multiple linear regression",
    "preprocessing",
    "price prediction",
    "support vector machine",
    "support vector regression",
    "xgboost",
    "pearson correlation coefficient",
    "pearson correlation coefficient",
    "used car price prediction"
  ),
  stringsAsFactors = FALSE
)

print(keyword_thesaurus_additional)

nrow(keyword_thesaurus_additional)

# 9.8.4.3 Validate additional rules

# Check whether all original keywords exist

setdiff(
  keyword_thesaurus_additional$Original_Keyword,
  names(keyword_freq_combined)
)

# Check for duplicates within the additional rules

anyDuplicated(
  keyword_thesaurus_additional$Original_Keyword
)

# Check for overlap with previous rules

intersect(
  keyword_thesaurus_previous$Original_Keyword,
  keyword_thesaurus_additional$Original_Keyword
)

# 9.8.4.4 Merge thesaurus rules

keyword_thesaurus_updated <- rbind(
  keyword_thesaurus_previous,
  keyword_thesaurus_additional
)

length(unique(
  keyword_thesaurus_updated$Standardized_Keyword
))

anyDuplicated(
  keyword_thesaurus_updated$Original_Keyword
)

setdiff(
  keyword_thesaurus_updated$Original_Keyword,
  names(keyword_freq_combined)
)

print(keyword_thesaurus_updated)

# 9.8.5 Contextual validation of ambiguous keywords

# 9.8.5.1 Define ambiguous keywords

ambiguous_keywords <- c(
  "artificial neural network (ann)",
  "gbt regression",
  "knn regression and classification techniques",
  "predicting used car value",
  "car market",
  "multiple regression",
  "forecast(predict)",
  "mlr",
  "lgb"
)

# Check which terms exist in the combined corpus

ambiguous_keywords_present <- intersect(
  ambiguous_keywords,
  names(keyword_freq_combined)
)

print(ambiguous_keywords_present)

length(ambiguous_keywords_present)

# 9.8.5.2 Extract publication context

ambiguous_keyword_context <- do.call(
  rbind,
  lapply(ambiguous_keywords_present, function(keyword) {
    matching_rows <- which(
      vapply(
        M_prepared$DE,
        function(x) {
          if (is.na(x) || trimws(x) == "") {
            return(FALSE)
          }
          terms <- tolower(
            trimws(unlist(strsplit(x, ";")))
          )
          keyword %in% terms
        },
        FUN.VALUE = logical(1)
      )
    )
    data.frame(
      Keyword = rep(keyword, length(matching_rows)),
      Database = M_prepared$DB[matching_rows],
      DOI = M_prepared$DI[matching_rows],
      Title = M_prepared$TI[matching_rows],
      Abstract = M_prepared$AB[matching_rows],
      Author_Keywords = M_prepared$DE[matching_rows],
      stringsAsFactors = FALSE
    )
  })
)

rownames(ambiguous_keyword_context) <- NULL

table(ambiguous_keyword_context$Keyword)

# 9.8.5.3 Display publication context

for (i in seq_len(nrow(ambiguous_keyword_context))) {
  cat("\n========================================\n")
  cat(
    "Keyword:",
    ambiguous_keyword_context$Keyword[i],
    "\n"
  )
  cat(
    "Title:",
    ambiguous_keyword_context$Title[i],
    "\n"
  )
  cat(
    "Abstract:",
    ambiguous_keyword_context$Abstract[i],
    "\n"
  )
  cat(
    "Author keywords:",
    ambiguous_keyword_context$Author_Keywords[i],
    "\n"
  )
}

# 9.8.5.4 Export contextual evidence

write.csv(
  ambiguous_keyword_context,
  "Results/09_Corpus_Preparation/Ambiguous_Keyword_Context.csv",
  row.names = FALSE,
  fileEncoding = "UTF-8"
)

file.exists(
  "Results/09_Corpus_Preparation/Ambiguous_Keyword_Context.csv"
)

# 9.8.6 Finalize and save keyword thesaurus

# 9.8.6.1 Add contextually validated rules

keyword_thesaurus_contextual <- data.frame(
  Original_Keyword = c(
    "artificial neural network (ann)",
    "knn regression and classification techniques",
    "car market",
    "forecast(predict)",
    "mlr",
    "lgb"
  ),
  Standardized_Keyword = c(
    "neural networks",
    "k-nearest neighbor",
    "used car market",
    "prediction",
    "multiple linear regression",
    "lightgbm"
  ),
  stringsAsFactors = FALSE
)

keyword_thesaurus_final <- rbind(
  keyword_thesaurus_updated,
  keyword_thesaurus_contextual
)

print(keyword_thesaurus_final)

nrow(keyword_thesaurus_final)

# 9.8.6.2 Validate final thesaurus

anyDuplicated(
  keyword_thesaurus_final$Original_Keyword
)

setdiff(
  keyword_thesaurus_final$Original_Keyword,
  names(keyword_freq_combined)
)

intersect(
  keyword_thesaurus_final$Original_Keyword,
  keyword_thesaurus_final$Standardized_Keyword
)

length(
  unique(keyword_thesaurus_final$Standardized_Keyword)
)

stopifnot(
  nrow(keyword_thesaurus_final) == 60,
  anyDuplicated(
    keyword_thesaurus_final$Original_Keyword
  ) == 0,
  all(
    keyword_thesaurus_final$Original_Keyword %in%
      names(keyword_freq_combined)
  ),
  length(
    intersect(
      keyword_thesaurus_final$Original_Keyword,
      keyword_thesaurus_final$Standardized_Keyword
    )
  ) == 0
)

# 9.8.6.3 Document contextual decisions

keyword_contextual_decisions <- data.frame(
  Keyword = ambiguous_keywords,
  Decision = c(
    "Normalize",
    "Preserve",
    "Normalize",
    "Preserve",
    "Normalize",
    "Preserve",
    "Normalize",
    "Normalize",
    "Normalize"
  ),
  Reason = c(
    "Artificial neural network confirmed in abstract",
    "GBT abbreviation not explicitly expanded",
    "General KNN algorithm category",
    "Specific residual value prediction context",
    "Used car market confirmed in abstract",
    "Linear formulation not explicitly confirmed",
    "Forecasting and prediction used interchangeably",
    "Multiple linear regression confirmed",
    "Light Gradient Boosting Machine confirmed"
  ),
  stringsAsFactors = FALSE
)

print(keyword_contextual_decisions)

# 9.8.6.4 Export final thesaurus

write.csv(
  keyword_thesaurus_final,
  "Results/09_Corpus_Preparation/Keyword_Thesaurus_Final.csv",
  row.names = FALSE,
  fileEncoding = "UTF-8"
)

write.csv(
  keyword_contextual_decisions,
  "Results/09_Corpus_Preparation/Keyword_Contextual_Decisions.csv",
  row.names = FALSE,
  fileEncoding = "UTF-8"
)

file.exists(
  c(
    "Results/09_Corpus_Preparation/Keyword_Thesaurus_Final.csv",
    "Results/09_Corpus_Preparation/Keyword_Contextual_Decisions.csv"
  )
)

# 9.8.7 Apply keyword normalization

# 9.8.7.1 Preserve original author keywords

M_prepared$DE_original <- M_combined$DE

M_keywords_before <- M_prepared

# 9.8.7.2 Create keyword lookup dictionary

keyword_lookup <- setNames(
  keyword_thesaurus_final$Standardized_Keyword,
  keyword_thesaurus_final$Original_Keyword
)

length(keyword_lookup)

# 9.8.7.3 Define keyword normalization function

normalize_author_keywords <- function(x) {
  if (is.na(x) || trimws(x) == "") {
    return(NA_character_)
  }
  terms <- unlist(strsplit(x, ";"))
  terms <- tolower(trimws(terms))
  terms <- terms[terms != ""]
  matched <- terms %in% names(keyword_lookup)
  terms[matched] <- unname(
    keyword_lookup[terms[matched]]
  )
  terms <- unique(terms)
  if (length(terms) == 0) {
    return(NA_character_)
  }
  paste(toupper(terms), collapse = ";")
}

# 9.8.7.4 Test normalization function

normalize_author_keywords(
  "MACHINE LEARNING;RANDOM FOREST;RANDOM FOREST REGRESSION;XGB"
)

normalize_author_keywords(
  "MLR;LINEAR REGRESSION;LGB"
)

normalize_author_keywords(
  "GBT REGRESSION;MULTIPLE REGRESSION"
)

normalize_author_keywords(NA_character_)

normalize_author_keywords("")

# 9.8.7.5 Apply normalization to the combined corpus

M_prepared$DE <- vapply(
  M_prepared$DE_original,
  normalize_author_keywords,
  FUN.VALUE = character(1),
  USE.NAMES = FALSE
)

table(M_prepared$DB)

sum(is.na(M_prepared$DE_original))

sum(is.na(M_prepared$DE))

# 9.8.7.6 Compute normalized keyword frequencies

keywords_normalized <- unlist(
  strsplit(M_prepared$DE, ";")
)

keywords_normalized <- tolower(
  trimws(keywords_normalized)
)

keywords_normalized <- keywords_normalized[
  !is.na(keywords_normalized) &
    keywords_normalized != ""
]

keyword_freq_normalized <- sort(
  table(keywords_normalized),
  decreasing = TRUE
)

length(keyword_freq_combined)

length(keyword_freq_normalized)

sum(keyword_freq_combined)

sum(keyword_freq_normalized)

# 9.8.7.7 Validate normalization

unchanged_fields <- setdiff(
  names(M_prepared),
  "DE"
)

stopifnot(
  nrow(M_prepared) == 73,
  identical(
    M_prepared[unchanged_fields],
    M_keywords_before[unchanged_fields]
  ),
  identical(
    is.na(M_prepared$DE_original),
    is.na(M_prepared$DE)
  ),
  length(
    intersect(
      names(keyword_freq_normalized),
      keyword_thesaurus_final$Original_Keyword
    )
  ) == 0,
  length(keyword_freq_normalized) <=
    length(keyword_freq_combined),
  sum(keyword_freq_normalized) <=
    sum(keyword_freq_combined)
)

cat("\nKeyword normalization completed successfully.\n")

# 9.8.8 Reconstruct KW_Merged

# 9.8.8.1 Inspect current keyword metadata

keyword_metadata_fields <- c(
  "DE",
  "ID",
  "KW_Merged"
)

keyword_metadata_before <- data.frame(
  Field = keyword_metadata_fields,
  Missing_Scopus = sapply(
    M_prepared[
      M_prepared$DB == "SCOPUS",
      keyword_metadata_fields
    ],
    count_missing
  ),
  Missing_IEEE = sapply(
    M_prepared[
      M_prepared$DB == "IEEE Xplore",
      keyword_metadata_fields
    ],
    count_missing
  )
)

rownames(keyword_metadata_before) <- NULL

print(keyword_metadata_before)

# 9.8.8.2 Preserve existing merged keywords

M_prepared$KW_Merged_original <- M_combined$KW_Merged

M_merged_before <- M_prepared

# 9.8.8.3 Define keyword merging function

merge_keyword_fields <- function(de, id) {
  values <- c(de, id)
  values <- values[
    !is.na(values) &
      trimws(values) != ""
  ]
  if (length(values) == 0) {
    return(NA_character_)
  }
  terms <- unlist(
    strsplit(values, ";")
  )
  terms <- toupper(trimws(terms))
  terms <- terms[terms != ""]
  terms <- unique(terms)
  if (length(terms) == 0) {
    return(NA_character_)
  }
  paste(terms, collapse = ";")
}

# 9.8.8.4 Test keyword merging

merge_keyword_fields(
  "MACHINE LEARNING;RANDOM FOREST",
  "MACHINE LEARNING;AUTOMOBILES"
)

merge_keyword_fields(
  NA_character_,
  "REGRESSION;PRICE ESTIMATION"
)

merge_keyword_fields(
  "LINEAR REGRESSION",
  NA_character_
)

merge_keyword_fields(
  NA_character_,
  NA_character_
)

# 9.8.8.5 Reconstruct KW_Merged

M_prepared$KW_Merged <- mapply(
  merge_keyword_fields,
  M_prepared$DE,
  M_prepared$ID,
  USE.NAMES = FALSE
)

sum(is.na(M_prepared$KW_Merged_original))

sum(is.na(M_prepared$KW_Merged))

# 9.8.8.6 Validate reconstructed metadata

unchanged_merged_fields <- setdiff(
  names(M_prepared),
  "KW_Merged"
)

expected_missing_merged <-
  is.na(M_prepared$DE) &
  is.na(M_prepared$ID)

stopifnot(
  nrow(M_prepared) == 73,
  identical(
    M_prepared[unchanged_merged_fields],
    M_merged_before[unchanged_merged_fields]
  ),
  identical(
    is.na(M_prepared$KW_Merged),
    expected_missing_merged
  )
)

cat("\nMerged keywords reconstructed successfully.\n")

dir.create("Results/10_Final_Corpus", showWarnings = FALSE)
saveRDS(M_prepared, "Results/10_Final_Corpus/bibliometrix_final.rds")
