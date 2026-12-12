    # IEEE Xplore Data Preparation
    # Predicting Used Car Prices Using Machine Learning

    library(bibliometrix)

    # Check working directory

    # Import IEEE Xplore dataset

    date_ieee <- read.csv(
      "IEEE_Export.csv",
      check.names = FALSE,
      stringsAsFactors = FALSE
    )

    # Inspect dataset

    # Publication year distribution

    table(date_ieee$`Publication Year`)

    # Document type distribution

    table(date_ieee$`Document Identifier`)

    # Filter publications by year

    date_ieee_filtered <- date_ieee[
      date_ieee$`Publication Year` >= 2016 &
      date_ieee$`Publication Year` <= 2024,
    ]

    # Verify filtered dataset

    table(date_ieee_filtered$`Publication Year`)

    table(date_ieee$`Publication Year`)

    table(date_ieee_filtered$`Publication Year`)

    # Create directory for IEEE results

    dir.create(
      "Results/00_IEEE_Data_Preparation",
      recursive = TRUE,
      showWarnings = FALSE
    )

    # Export filtered IEEE dataset

    write.csv(
      date_ieee_filtered,
      "Results/00_IEEE_Data_Preparation/IEEE_Filtered.csv",
      row.names = FALSE
    )

    # Create filtering summary

    ieee_summary <- data.frame(
      Indicator = c(
        "Initial documents",
        "Excluded by publication year",
        "Documents after temporal filtering"
      ),
      Value = c(
        nrow(date_ieee),
        nrow(date_ieee) - nrow(date_ieee_filtered),
        nrow(date_ieee_filtered)
      )
    )

    write.csv(
      ieee_summary,
      "Results/00_IEEE_Data_Preparation/IEEE_Filtering_Summary.csv",
      row.names = FALSE
    )

    # Export annual scientific production

    ieee_annual_production <- as.data.frame(
      table(
        factor(
          date_ieee_filtered$`Publication Year`,
          levels = 2016:2024
        )
      )
    )

    names(ieee_annual_production) <- c(
      "Year", "Publications"
    )

    write.csv(
      ieee_annual_production,
      "Results/00_IEEE_Data_Preparation/IEEE_Annual_Production.csv",
      row.names = FALSE
    )

    # Convert IEEE metadata to Bibliometrix field structure

    M_ieee <- data.frame(
      AU = date_ieee_filtered$Authors,
      TI = date_ieee_filtered$`Document Title`,
      SO = date_ieee_filtered$`Publication Title`,
      PY = date_ieee_filtered$`Publication Year`,
      AB = date_ieee_filtered$Abstract,
      DE = date_ieee_filtered$`Author Keywords`,
      ID = date_ieee_filtered$`IEEE Terms`,
      DI = date_ieee_filtered$DOI,
      TC = date_ieee_filtered$`Article Citation Count`,
      C1 = date_ieee_filtered$`Author Affiliations`,
      DT = date_ieee_filtered$`Document Identifier`,
      PU = date_ieee_filtered$Publisher,
      VL = date_ieee_filtered$Volume,
      IS = date_ieee_filtered$Issue,
      BP = date_ieee_filtered$`Start Page`,
      EP = date_ieee_filtered$`End Page`,
      SN = date_ieee_filtered$ISSN,
      URL = date_ieee_filtered$`PDF Link`,
      CR = NA_character_,
      DB = "IEEE Xplore",
      stringsAsFactors = FALSE
    )

    # Inspect converted dataset

    # Inspect original document types

    table(M_ieee$DT)

    # Standardize document types

    M_ieee$DT <- ifelse(
      M_ieee$DT %in% c(
        "IEEE Conferences",
        "IET Conferences",
        "VDE Conferences"
      ),
      "CONFERENCE PAPER",
      ifelse(
        M_ieee$DT == "IEEE Journals",
        "ARTICLE",
        M_ieee$DT
      )
    )

    # Verify standardized document types

    table(M_ieee$DT)

    # Check metadata completeness

    ieee_metadata_completeness <- data.frame(
      Camp = names(M_ieee),
      Valori_lipsa = sapply(M_ieee, function(x) {
        sum(is.na(x) | trimws(as.character(x)) == "")
      })
    )

    ieee_metadata_completeness$Procent_lipsa <- round(
      ieee_metadata_completeness$Valori_lipsa /
        nrow(M_ieee) * 100,
      2
    )

    rownames(ieee_metadata_completeness) <- NULL

    print(ieee_metadata_completeness)

    # Export metadata completeness report

    write.csv(
      ieee_metadata_completeness,
      "Results/00_IEEE_Data_Preparation/IEEE_Metadata_Completeness.csv",
      row.names = FALSE
    )

    # Export converted IEEE dataset

    write.csv(
      M_ieee,
      "Results/00_IEEE_Data_Preparation/IEEE_Converted.csv",
      row.names = FALSE
    )

    # Save IEEE dataframe as R object

    saveRDS(
      M_ieee,
      "Results/00_IEEE_Data_Preparation/bibliometrix_ieee.rds"
    )

    # Verify exported files

    # Import final Scopus dataset

    scopus_final <- read.csv(
      "Scopus_Export_Complete.csv",
      check.names = FALSE,
      stringsAsFactors = FALSE
    )

    # Inspect Scopus datasets before screening

    scopus_initial <- read.csv(
      "Dataset_init.csv",
      check.names = FALSE,
      stringsAsFactors = FALSE
    )

    scopus_before_screening <- read.csv(
      "Dataset_beforeScreening_2026.csv",
      check.names = FALSE,
      stringsAsFactors = FALSE
    )

    # Verify Scopus dataset consistency

    all(scopus_final$EID %in% scopus_before_screening$EID)

    all(scopus_before_screening$EID %in% scopus_initial$EID)

    # Check publication year distribution

    table(scopus_initial$Year)

    table(scopus_before_screening$Year)

    table(scopus_final$Year)

    # Check duplicated identifiers

    sum(duplicated(scopus_initial$EID))

    sum(duplicated(scopus_before_screening$EID))

    sum(duplicated(scopus_final$EID))

    # DOI normalization function

    normalize_doi <- function(x) {
      x <- tolower(trimws(as.character(x)))
      x <- sub("^https?://(dx\\.)?doi\\.org/", "", x)
      x <- sub("^doi:\\s*", "", x)
      x[x == ""] <- NA_character_
      return(x)
    }

    # Title normalization function

    normalize_title <- function(x) {
      x <- tolower(as.character(x))
      x <- gsub("[[:punct:]]", " ", x)
      x <- gsub("[[:space:]]+", " ", x)
      x <- trimws(x)
      x[x == ""] <- NA_character_
      return(x)
    }

    # Normalize IEEE identifiers

    M_ieee$DOI_normalized <- normalize_doi(M_ieee$DI)

    M_ieee$Title_normalized <- normalize_title(M_ieee$TI)

    # Normalize final Scopus identifiers

    scopus_final$DOI_normalized <- normalize_doi(scopus_final$DOI)

    scopus_final$Title_normalized <- normalize_title(scopus_final$Title)

    # Normalize Scopus identifiers before screening

    scopus_before_screening$DOI_normalized <-
      normalize_doi(scopus_before_screening$DOI)

    scopus_before_screening$Title_normalized <-
      normalize_title(scopus_before_screening$Title)

    # Normalize initial Scopus identifiers

    scopus_initial$DOI_normalized <- normalize_doi(scopus_initial$DOI)

    scopus_initial$Title_normalized <- normalize_title(scopus_initial$Title)

    sum(is.na(M_ieee$DOI_normalized))

    sum(is.na(scopus_final$DOI_normalized))

    sum(is.na(scopus_before_screening$DOI_normalized))

    sum(is.na(scopus_initial$DOI_normalized))

    # Check internal IEEE duplicates by DOI

    ieee_duplicate_doi <- M_ieee[
      !is.na(M_ieee$DOI_normalized) &
      duplicated(M_ieee$DOI_normalized),
    ]

    nrow(ieee_duplicate_doi)

    ieee_duplicate_doi[, c("TI", "PY", "DI")]

    # Check internal IEEE duplicates by title

    ieee_duplicate_title <- M_ieee[
      !is.na(M_ieee$Title_normalized) &
      duplicated(M_ieee$Title_normalized),
    ]

    nrow(ieee_duplicate_title)

    ieee_duplicate_title[, c("TI", "PY", "DI")]

    # Identify DOI matches with final Scopus dataset

    M_ieee$Match_DOI_Final <-
      !is.na(M_ieee$DOI_normalized) &
      M_ieee$DOI_normalized %in%
      scopus_final$DOI_normalized

    # Identify DOI matches with Scopus before screening

    M_ieee$Match_DOI_BeforeScreening <-
      !is.na(M_ieee$DOI_normalized) &
      M_ieee$DOI_normalized %in%
      scopus_before_screening$DOI_normalized

    # Count DOI matches

    sum(M_ieee$Match_DOI_Final)

    sum(M_ieee$Match_DOI_BeforeScreening)

    # Identify title matches with final Scopus dataset

    M_ieee$Match_Title_Final <-
      !is.na(M_ieee$Title_normalized) &
      M_ieee$Title_normalized %in%
      scopus_final$Title_normalized

    # Identify title matches with Scopus before screening

    M_ieee$Match_Title_BeforeScreening <-
      !is.na(M_ieee$Title_normalized) &
      M_ieee$Title_normalized %in%
      scopus_before_screening$Title_normalized

    # Count title matches

    sum(M_ieee$Match_Title_Final)

    sum(M_ieee$Match_Title_BeforeScreening)

    # Create matching summary

    matching_summary <- data.frame(
      Criterion = c(
        "DOI match with final Scopus",
        "DOI match with Scopus before screening",
        "Title match with final Scopus",
        "Title match with Scopus before screening"
      ),
      Matches = c(
        sum(M_ieee$Match_DOI_Final),
        sum(M_ieee$Match_DOI_BeforeScreening),
        sum(M_ieee$Match_Title_Final),
        sum(M_ieee$Match_Title_BeforeScreening)
      )
    )

  # Combine DOI and title matching criteria

  M_ieee$Match_Final <-
    M_ieee$Match_DOI_Final |
    M_ieee$Match_Title_Final

  M_ieee$Match_BeforeScreening <-
    M_ieee$Match_DOI_BeforeScreening |
    M_ieee$Match_Title_BeforeScreening

  # Count combined matches

  sum(M_ieee$Match_Final)

  sum(M_ieee$Match_BeforeScreening)

  # Classify IEEE publications

  M_ieee$Status <- ifelse(
    M_ieee$Match_Final,
    "Already included in Scopus",
    ifelse(
      M_ieee$Match_BeforeScreening,
      "Previously excluded from Scopus",
      "New candidate"
    )
  )

  # Verify classification

  table(M_ieee$Status)

  # Identify title-only matches

  title_only_matches <- M_ieee[
    M_ieee$Match_Title_BeforeScreening &
    !M_ieee$Match_DOI_BeforeScreening,
  ]

  nrow(title_only_matches)

  title_only_matches[, c("TI", "PY", "DI", "Status")]

  # Extract new IEEE candidate publications

  ieee_new <- M_ieee[
    M_ieee$Status == "New candidate",
  ]

  nrow(ieee_new)

  ieee_new[, c("TI", "PY", "DI")]

  # Inspect IEEE title-only match

  title_only_matches[, c("AU", "TI", "PY", "SO", "DI")]

  # Find corresponding Scopus publication

  scopus_title_match <- scopus_final[
    scopus_final$Title_normalized %in%
      title_only_matches$Title_normalized,
  ]

  scopus_title_match[, c(
    "Authors",
    "Title",
    "Year",
    "Source title",
    "DOI",
    "EID"
  )]

  dir.create(
    "Results/00_IEEE_Data_Preparation/Deduplication",
    recursive = TRUE,
    showWarnings = FALSE
  )

  write.csv(
    matching_summary,
    "Results/00_IEEE_Data_Preparation/Deduplication/Matching_Summary.csv",
    row.names = FALSE
  )

  write.csv(
    M_ieee,
    "Results/00_IEEE_Data_Preparation/Deduplication/IEEE_Classified.csv",
    row.names = FALSE
  )

  deduplication_summary <- as.data.frame(
    table(M_ieee$Status)
  )

  names(deduplication_summary) <- c(
    "Status", "Documents"
  )

  deduplication_summary$Percentage <- round(
    deduplication_summary$Documents / nrow(M_ieee) * 100,
    2
  )

  write.csv(
    deduplication_summary,
    "Results/00_IEEE_Data_Preparation/Deduplication/Deduplication_Summary.csv",
    row.names = FALSE
  )

write.csv(
  ieee_new,
  "Results/00_IEEE_Data_Preparation/Deduplication/IEEE_New_Candidates.csv",
  row.names = FALSE
)

saveRDS(
  ieee_new,
  "Results/00_IEEE_Data_Preparation/Deduplication/ieee_new_candidates.rds"
)

