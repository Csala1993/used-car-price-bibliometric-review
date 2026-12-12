# ============================================================
# 14 - Synthesis and Relevant Source Selection
# ============================================================

library(bibliometrix)
library(ggplot2)

# ------------------------------------------------------------
# 14.1 - Synthesis Initialization
# ------------------------------------------------------------

# 14.1.1 Load final corrected corpus

M <- readRDS(
  "Results/10_Final_Corpus/bibliometrix_final_author_corrected.rds"
)

# Validate corpus

stopifnot(
  nrow(M) == 73,
  inherits(M, "bibliometrixDB"),
  sum(M$DB == "SCOPUS") == 61,
  sum(M$DB == "IEEE Xplore") == 12,
  sum(!is.na(M$DE)) == 70,
  sum(!is.na(M$AB)) == 73,
  anyDuplicated(M$UT) == 0
)

cat("Final corpus loaded successfully.\n")

print(dim(M))
print(table(M$DB))

# 14.1.2 Define previous analysis directories

quantitative_dir <- "Results/11_Quantitative_Analysis"

conceptual_dir <- "Results/12_Conceptual_Structure"

intellectual_dir <- "Results/13_Intellectual_Structure"

social_dir <- "Results/14_Social_Structure"

analysis_dirs <- c(
  Quantitative = quantitative_dir,
  Conceptual = conceptual_dir,
  Intellectual = intellectual_dir,
  Social = social_dir
)

stopifnot(all(dir.exists(analysis_dirs)))

# 14.1.3 Create synthesis directories

synthesis_dir <- "Results/15_Synthesis"

synthesis_tables_dir <- file.path(
  synthesis_dir, "Tables"
)

synthesis_figures_dir <- file.path(
  synthesis_dir, "Selected_Figures"
)

source_selection_dir <- file.path(
  synthesis_dir, "Source_Selection"
)

synthesis_documentation_dir <- file.path(
  synthesis_dir, "Documentation"
)

for (directory in c(
  synthesis_dir,
  synthesis_tables_dir,
  synthesis_figures_dir,
  source_selection_dir,
  synthesis_documentation_dir
)) {
  dir.create(
    directory,
    recursive = TRUE,
    showWarnings = FALSE
  )
}

# 14.1.4 Verify previous analysis outputs

analysis_inventory <- do.call(
  rbind,
  lapply(names(analysis_dirs), function(section) {
    section_files <- list.files(
      analysis_dirs[[section]],
      recursive = TRUE,
      full.names = TRUE
    )
    section_files <- section_files[
      tolower(basename(section_files)) != "desktop.ini"
    ]
    sizes <- file.info(section_files)$size
    data.frame(
      Analysis = section,
      Total_Files = length(section_files),
      Non_Empty_Files = sum(sizes > 0, na.rm = TRUE),
      Empty_Files = sum(sizes == 0, na.rm = TRUE)
    )
  })
)

rownames(analysis_inventory) <- NULL

print(analysis_inventory)

stopifnot(
  all(analysis_inventory$Total_Files > 0),
  all(analysis_inventory$Empty_Files == 0)
)

# 14.1.5 Define research questions

research_questions <- data.frame(
  ID = c("RQ1", "RQ2"),
  Type = c("Primary", "Secondary"),
  Research_Question = c(
    paste(
      "How can machine learning regression algorithms",
      "estimate used car prices based on vehicle",
      "characteristics?"
    ),
    paste(
      "Which vehicle characteristics have the greatest",
      "influence on used car price estimation?"
    )
  )
)

print(research_questions)

# 14.1.6 Define research algorithm families

research_algorithm_groups <- list(
  "Linear Regression" = c(
    "LINEAR REGRESSION",
    "MULTIPLE LINEAR REGRESSION"
  ),
  "Random Forest" = c(
    "RANDOM FOREST"
  ),
  "Gradient Boosting" = c(
    "GRADIENT BOOSTING",
    "GRADIENT BOOSTING REGRESSION TREE",
    "XGBOOST",
    "LIGHTGBM"
  )
)

research_algorithms <- do.call(
  rbind,
  lapply(names(research_algorithm_groups), function(group) {
    data.frame(
      Algorithm_Family = group,
      Keyword = research_algorithm_groups[[group]]
    )
  })
)

rownames(research_algorithms) <- NULL

print(research_algorithms)

# 14.1.7 Export initialization results

write.csv(
  analysis_inventory,
  file.path(
    synthesis_documentation_dir,
    "Analysis_Inventory.csv"
  ),
  row.names = FALSE
)

write.csv(
  research_questions,
  file.path(
    synthesis_documentation_dir,
    "Research_Questions.csv"
  ),
  row.names = FALSE
)

write.csv(
  research_algorithms,
  file.path(
    synthesis_documentation_dir,
    "Research_Algorithm_Families.csv"
  ),
  row.names = FALSE
)

# 14.1.8 Final validation

initialization_exports <- file.path(
  synthesis_documentation_dir,
  c(
    "Analysis_Inventory.csv",
    "Research_Questions.csv",
    "Research_Algorithm_Families.csv"
  )
)

stopifnot(
  all(file.exists(initialization_exports)),
  all(file.info(initialization_exports)$size > 0)
)

cat("\n===== SYNTHESIS INITIALIZATION =====\n")

cat("Documents:", nrow(M), "\n")
cat("Research questions:", nrow(research_questions), "\n")
cat("Algorithm families:", length(research_algorithm_groups), "\n")
cat("Previous analysis sections:", nrow(analysis_inventory), "\n")
cat("Initialization exports:", length(initialization_exports), "\n")
cat("Initialization completed successfully.\n")

# ------------------------------------------------------------
# 14.2 - Quantitative Findings Synthesis
# ------------------------------------------------------------

# 14.2.1 Define quantitative tables directory

quantitative_tables_dir <- file.path(
  quantitative_dir,
  "Tables"
)

stopifnot(dir.exists(quantitative_tables_dir))

# 14.2.2 Identify relevant quantitative exports

required_tables <- c(
  Main_Information = "Main_Information_Corrected.csv",
  Annual_Production = "Annual_Scientific_Production.csv",
  Citation_Statistics = "Citation_Statistics.csv",
  Citation_Coverage = "Citation_Coverage_By_Database.csv",
  Citation_Ranking = "Global_Citation_Ranking.csv",
  Citation_Concentration = "Citation_Concentration.csv",
  Source_Productivity = "Source_Productivity.csv",
  Source_Summary = "Source_Summary.csv",
  Author_Indicators = "Author_Indicators.csv",
  Institution_Productivity = "Institution_Productivity.csv",
  Institution_Summary = "Institution_Summary.csv",
  Author_Keywords = "Author_Keyword_Frequencies.csv",
  Keyword_Summary = "Author_Keyword_Summary.csv",
  Keyword_Database_Overlap = "Keyword_Database_Overlap.csv",
  Algorithm_Evolution = "Algorithm_Evolution.csv",
  Keyword_Temporal_Indicators = "Keyword_Temporal_Indicators.csv",
  Trend_Topics = "Trend_Topics_Selected.csv"
)

required_paths <- file.path(
  quantitative_tables_dir,
  required_tables
)

names(required_paths) <- names(required_tables)

# 14.2.3 Verify required exports

quantitative_validation <- data.frame(
  Table = names(required_tables),
  File = unname(required_tables),
  Exists = file.exists(required_paths),
  Size_Bytes = file.info(required_paths)$size
)

print(quantitative_validation)

missing_tables <- quantitative_validation[
  !quantitative_validation$Exists,
]

if (nrow(missing_tables) > 0) {
  print(missing_tables)
  stop("Some required quantitative tables are missing.")
}

stopifnot(
  all(quantitative_validation$Size_Bytes > 0)
)

# 14.2.4 Load quantitative tables

quantitative_results <- lapply(
  required_paths,
  function(path) {
    read.csv(
      path,
      stringsAsFactors = FALSE,
      check.names = FALSE
    )
  }
)

# 14.2.5 Inspect table dimensions and structure

quantitative_table_summary <- do.call(
  rbind,
  lapply(names(quantitative_results), function(name) {
    current_table <- quantitative_results[[name]]
    data.frame(
      Table = name,
      Rows = nrow(current_table),
      Columns = ncol(current_table),
      Column_Names = paste(
        names(current_table),
        collapse = "; "
      )
    )
  })
)

rownames(quantitative_table_summary) <- NULL

print(quantitative_table_summary)

# 14.2.6 Inspect previously generated synthesis exports

synthesis_candidates <- list.files(
  quantitative_dir,
  pattern = "synthesis|algorithm.*summary|limitation",
  recursive = TRUE,
  full.names = TRUE,
  ignore.case = TRUE
)

cat("\nPrevious synthesis exports:\n")

print(synthesis_candidates)

# 14.2.7 Export validation and table structure

write.csv(
  quantitative_validation,
  file.path(
    synthesis_documentation_dir,
    "Quantitative_Inputs_Validation.csv"
  ),
  row.names = FALSE
)

write.csv(
  quantitative_table_summary,
  file.path(
    synthesis_documentation_dir,
    "Quantitative_Inputs_Structure.csv"
  ),
  row.names = FALSE
)

# 14.2.8 Display main quantitative findings

cat("\n===== MAIN INFORMATION =====\n")
print(quantitative_results$Main_Information)

cat("\n===== ANNUAL PRODUCTION =====\n")
print(quantitative_results$Annual_Production)

cat("\n===== CITATION STATISTICS =====\n")
print(quantitative_results$Citation_Statistics)

cat("\n===== SOURCE SUMMARY =====\n")
print(quantitative_results$Source_Summary)

cat("\n===== AUTHOR INDICATORS =====\n")
print(quantitative_results$Author_Indicators)

cat("\n===== INSTITUTION SUMMARY =====\n")
print(quantitative_results$Institution_Summary)

cat("\n===== KEYWORD SUMMARY =====\n")
print(quantitative_results$Keyword_Summary)

cat("\n===== TOP 10 AUTHOR KEYWORDS =====\n")
print(head(quantitative_results$Author_Keywords, 10))

# 14.2.9 Final validation

stopifnot(
  length(quantitative_results) == length(required_tables),
  all(sapply(quantitative_results, nrow) > 0)
)

cat("\n===== QUANTITATIVE INPUTS VALIDATION =====\n")

cat("Required tables:", length(required_tables), "\n")
cat("Loaded tables:", length(quantitative_results), "\n")
cat("Missing tables:", nrow(missing_tables), "\n")
cat("Quantitative inputs loaded successfully.\n")

# ------------------------------------------------------------
# 14.2.10 - Correct and validate main information
# ------------------------------------------------------------

author_keywords <- unique(
  trimws(
    unlist(
      strsplit(
        M$DE[!is.na(M$DE)],
        ";",
        fixed = TRUE
      )
    )
  )
)

author_keywords <- author_keywords[
  !is.na(author_keywords) & author_keywords != ""
]

actual_keyword_count <- length(author_keywords)

reported_keyword_count <- quantitative_results$Keyword_Summary$Value[
  quantitative_results$Keyword_Summary$Indicator ==
    "Distinct author keywords"
]

stopifnot(
  actual_keyword_count == reported_keyword_count,
  actual_keyword_count == 135
)

main_information_final <- quantitative_results$Main_Information

keyword_row <- which(
  main_information_final$Indicator ==
    "Distinct author keywords"
)

stopifnot(length(keyword_row) == 1)

previous_keyword_count <- main_information_final$Value[
  keyword_row
]

main_information_final$Value[keyword_row] <-
  actual_keyword_count

quantitative_results$Main_Information <-
  main_information_final

correction_log <- data.frame(
  Indicator = "Distinct author keywords",
  Previous_Value = previous_keyword_count,
  Corrected_Value = actual_keyword_count,
  Reason = "Validated against corpus and keyword summary"
)

print(correction_log)

write.csv(
  main_information_final,
  file.path(
    synthesis_tables_dir,
    "Main_Information_Validated.csv"
  ),
  row.names = FALSE
)

write.csv(
  correction_log,
  file.path(
    synthesis_documentation_dir,
    "Quantitative_Correction_Log.csv"
  ),
  row.names = FALSE
)

# ------------------------------------------------------------
# 14.2.11 - Load previous quantitative synthesis
# ------------------------------------------------------------

previous_synthesis_dir <- file.path(
  quantitative_dir,
  "Synthesis"
)

previous_quantitative_synthesis <- read.csv(
  file.path(
    previous_synthesis_dir,
    "Quantitative_Synthesis.csv"
  ),
  stringsAsFactors = FALSE
)

research_algorithm_summary <- read.csv(
  file.path(
    previous_synthesis_dir,
    "Research_Algorithm_Summary.csv"
  ),
  stringsAsFactors = FALSE
)

metadata_limitations <- read.csv(
  file.path(
    previous_synthesis_dir,
    "Analysis_Metadata_Limitations.csv"
  ),
  stringsAsFactors = FALSE
)

cat("\n===== PREVIOUS QUANTITATIVE SYNTHESIS =====\n")
print(previous_quantitative_synthesis)

cat("\n===== RESEARCH ALGORITHM SUMMARY =====\n")
print(research_algorithm_summary)

cat("\n===== METADATA LIMITATIONS =====\n")
print(metadata_limitations)

# ------------------------------------------------------------
# 14.2.12 - Calculate synthesis indicators
# ------------------------------------------------------------

annual <- quantitative_results$Annual_Production

recent_publications <- sum(
  annual$Publications[annual$Year >= 2022]
)

recent_percentage <- round(
  recent_publications / nrow(M) * 100,
  2
)

peak_year <- annual$Year[
  which.max(annual$Publications)
]

peak_publications <- max(annual$Publications)

single_source_percentage <- round(
  sum(
    quantitative_results$Source_Productivity$Publications == 1
  ) /
    nrow(quantitative_results$Source_Productivity) * 100,
  2
)

single_institution_percentage <- round(
  sum(
    quantitative_results$Institution_Productivity$Publications == 1
  ) /
    nrow(quantitative_results$Institution_Productivity) * 100,
  2
)

citation_coverage_percentage <- round(
  sum(!is.na(M$TC)) / nrow(M) * 100,
  2
)

keyword_coverage_percentage <- round(
  sum(!is.na(M$DE) & trimws(M$DE) != "") /
    nrow(M) * 100,
  2
)

# ------------------------------------------------------------
# 14.2.13 - Build quantitative findings table
# ------------------------------------------------------------

quantitative_findings <- data.frame(
  ID = sprintf("QF%02d", 1:10),
  Dimension = c(
    "Corpus",
    "Scientific Production",
    "Scientific Production",
    "Citation Impact",
    "Citation Distribution",
    "Source Productivity",
    "Author Productivity",
    "Institution Productivity",
    "Keyword Coverage",
    "Research Direction"
  ),
  Finding = c(
    paste(
      nrow(M),
      "documents from Scopus and IEEE Xplore"
    ),
    paste0(
      recent_publications,
      " documents (",
      recent_percentage,
      "%) published between 2022 and 2024"
    ),
    paste(
      "Peak annual production:",
      peak_publications,
      "documents in",
      peak_year
    ),
    paste(
      sum(M$TC, na.rm = TRUE),
      "recorded citations;",
      citation_coverage_percentage,
      "% citation coverage"
    ),
    paste(
      "Mean citations:",
      round(mean(M$TC, na.rm = TRUE), 2),
      "; median:",
      median(M$TC, na.rm = TRUE)
    ),
    paste0(
      single_source_percentage,
      "% of source labels have one publication"
    ),
    paste(
      "291 distinct author labels;",
      "290 associated with one publication"
    ),
    paste0(
      single_institution_percentage,
      "% of institutions have one publication"
    ),
    paste0(
      actual_keyword_count,
      " distinct author keywords; ",
      keyword_coverage_percentage,
      "% document coverage"
    ),
    paste(
      "Random Forest, Linear Regression and",
      "Gradient Boosting variants are prominent",
      "in author keywords"
    )
  ),
  Interpretation = c(
    "Combined bibliometric evidence base",
    "Recent concentration of research activity",
    "Highest annual production within the corpus",
    "Citation impact can support source prioritization",
    "Citation distribution is concentrated and asymmetric",
    "Publication activity is dispersed across source labels",
    "Limited recurrence of identified authors",
    "Institutional contributions are dispersed",
    "Author keywords provide substantial conceptual coverage",
    "Keyword evidence supports the selected algorithm families"
  ),
  Research_Relevance = c(
    "RQ1; RQ2",
    "Background",
    "Background",
    "RQ1; RQ2",
    "Source selection",
    "Source selection",
    "Research landscape",
    "Research landscape",
    "RQ1; RQ2",
    "RQ1"
  ),
  Priority = c(
    "High",
    "High",
    "Medium",
    "High",
    "Medium",
    "Medium",
    "Low",
    "Low",
    "High",
    "High"
  ),
  Limitation = c(
    "Bibliometric corpus, not final full-text eligible studies",
    "Corpus-specific publication distribution",
    "Does not establish a general decline after the peak",
    "Citation coverage differs between databases",
    "Citation counts are not normalized by publication age",
    "Source labels mix series and conference editions",
    "Residual author identity ambiguity may remain",
    "Institution normalization may contain residual ambiguity",
    "Three documents lack author keywords",
    "Keyword presence does not establish actual algorithm use or performance"
  )
)

print(
  quantitative_findings[
    , c("ID", "Dimension", "Finding", "Priority")
  ],
  row.names = FALSE
)

# ------------------------------------------------------------
# 14.2.14 - Export quantitative findings
# ------------------------------------------------------------

write.csv(
  quantitative_findings,
  file.path(
    synthesis_tables_dir,
    "Quantitative_Findings_Synthesis.csv"
  ),
  row.names = FALSE
)

write.csv(
  research_algorithm_summary,
  file.path(
    synthesis_tables_dir,
    "Research_Algorithm_Families_Summary.csv"
  ),
  row.names = FALSE
)

write.csv(
  metadata_limitations,
  file.path(
    synthesis_documentation_dir,
    "Quantitative_Metadata_Limitations.csv"
  ),
  row.names = FALSE
)

# ------------------------------------------------------------
# 14.2.15 - Save synthesis objects
# ------------------------------------------------------------

saveRDS(
  list(
    Main_Information = main_information_final,
    Findings = quantitative_findings,
    Algorithm_Summary = research_algorithm_summary,
    Metadata_Limitations = metadata_limitations,
    Correction_Log = correction_log
  ),
  file.path(
    synthesis_dir,
    "Quantitative_Findings_Synthesis.rds"
  )
)

# ------------------------------------------------------------
# 14.2.16 - Final validation
# ------------------------------------------------------------

quantitative_synthesis_exports <- c(
  file.path(
    synthesis_tables_dir,
    "Main_Information_Validated.csv"
  ),
  file.path(
    synthesis_tables_dir,
    "Quantitative_Findings_Synthesis.csv"
  ),
  file.path(
    synthesis_tables_dir,
    "Research_Algorithm_Families_Summary.csv"
  ),
  file.path(
    synthesis_documentation_dir,
    "Quantitative_Correction_Log.csv"
  ),
  file.path(
    synthesis_documentation_dir,
    "Quantitative_Metadata_Limitations.csv"
  ),
  file.path(
    synthesis_dir,
    "Quantitative_Findings_Synthesis.rds"
  )
)

stopifnot(
  all(file.exists(quantitative_synthesis_exports)),
  all(file.info(quantitative_synthesis_exports)$size > 0),
  nrow(quantitative_findings) == 10,
  actual_keyword_count == 135
)

cat("\n===== QUANTITATIVE FINDINGS SYNTHESIS =====\n")

cat("Validated author keywords:", actual_keyword_count, "\n")
cat("Quantitative findings:", nrow(quantitative_findings), "\n")
cat("High-priority findings:",
    sum(quantitative_findings$Priority == "High"), "\n")
cat("Exported files:",
    length(quantitative_synthesis_exports), "\n")
cat("Quantitative synthesis completed successfully.\n")

# ------------------------------------------------------------
# 14.3 - Conceptual Findings Synthesis
# ------------------------------------------------------------

# 14.3.1 Identify conceptual analysis exports

conceptual_files <- list.files(
  conceptual_dir,
  recursive = TRUE,
  full.names = TRUE
)

conceptual_files <- conceptual_files[
  tolower(basename(conceptual_files)) != "desktop.ini"
]

conceptual_inventory <- data.frame(
  File = substring(
    conceptual_files,
    nchar(conceptual_dir) + 2
  ),
  Extension = tolower(tools::file_ext(conceptual_files)),
  Size_KB = round(
    file.info(conceptual_files)$size / 1024,
    2
  )
)

rownames(conceptual_inventory) <- NULL

cat("\n===== CONCEPTUAL ANALYSIS INVENTORY =====\n")

print(conceptual_inventory, row.names = FALSE)

# 14.3.2 Separate tables and figures

conceptual_table_files <- conceptual_files[
  tolower(tools::file_ext(conceptual_files)) %in%
    c("csv", "xlsx", "xls")
]

conceptual_figure_files <- conceptual_files[
  tolower(tools::file_ext(conceptual_files)) %in%
    c("png", "pdf", "jpg", "jpeg", "svg")
]

cat("\n===== CONCEPTUAL TABLES =====\n")

print(basename(conceptual_table_files))

cat("\n===== CONCEPTUAL FIGURES =====\n")

print(basename(conceptual_figure_files))

# 14.3.3 Load conceptual tables

if (
  any(
    tolower(tools::file_ext(conceptual_table_files)) %in%
      c("xlsx", "xls")
  ) &&
  !requireNamespace("readxl", quietly = TRUE)
) {
  stop("Install readxl before running the synthesis.", call. = FALSE)
}

read_conceptual_table <- function(path) {
  extension <- tolower(tools::file_ext(path))
  if (extension == "csv") {
    result <- read.csv(
      path,
      stringsAsFactors = FALSE,
      check.names = FALSE
    )
  } else {
    result <- as.data.frame(
      readxl::read_excel(path)
    )
  }
  return(result)
}

conceptual_tables <- lapply(
  conceptual_table_files,
  read_conceptual_table
)

names(conceptual_tables) <- make.unique(
  tools::file_path_sans_ext(
    basename(conceptual_table_files)
  )
)

# 14.3.4 Inspect conceptual table structure

conceptual_table_summary <- do.call(
  rbind,
  lapply(seq_along(conceptual_tables), function(i) {
    current_table <- conceptual_tables[[i]]
    data.frame(
      Table = names(conceptual_tables)[i],
      File = basename(conceptual_table_files[i]),
      Rows = nrow(current_table),
      Columns = ncol(current_table),
      Column_Names = paste(
        names(current_table),
        collapse = "; "
      )
    )
  })
)

rownames(conceptual_table_summary) <- NULL

cat("\n===== CONCEPTUAL TABLE STRUCTURE =====\n")

print(conceptual_table_summary, row.names = FALSE)

# 14.3.5 Inspect table contents

for (table_name in names(conceptual_tables)) {
  cat("\n========================================\n")
  cat("TABLE:", table_name, "\n")
  cat("========================================\n")
  print(
    head(conceptual_tables[[table_name]], 10),
    row.names = FALSE
  )
}

# 14.3.6 Export conceptual inventory

write.csv(
  conceptual_inventory,
  file.path(
    synthesis_documentation_dir,
    "Conceptual_Inputs_Inventory.csv"
  ),
  row.names = FALSE
)

write.csv(
  conceptual_table_summary,
  file.path(
    synthesis_documentation_dir,
    "Conceptual_Inputs_Structure.csv"
  ),
  row.names = FALSE
)

# 14.3.7 Final validation

stopifnot(
  length(conceptual_files) > 0,
  length(conceptual_table_files) > 0,
  length(conceptual_figure_files) > 0,
  all(file.info(conceptual_files)$size > 0),
  length(conceptual_tables) ==
    length(conceptual_table_files)
)

cat("\n===== CONCEPTUAL INPUTS VALIDATION =====\n")

cat("Total conceptual files:",
    length(conceptual_files), "\n")

cat("Conceptual tables:",
    length(conceptual_table_files), "\n")

cat("Conceptual figures:",
    length(conceptual_figure_files), "\n")

cat("Loaded tables:",
    length(conceptual_tables), "\n")

cat("Empty files:",
    sum(file.info(conceptual_files)$size == 0), "\n")

cat("Conceptual inputs loaded successfully.\n")

# ------------------------------------------------------------
# 14.3.8 - Conceptual Findings Synthesis
# ------------------------------------------------------------

# Select representative analysis configurations

cooccurrence <- conceptual_tables[[
  "Cooccurrence_D_30Nodes_Walktrap_Indicators"
]]

factorial <- conceptual_tables[[
  "Factorial_E_MDS_30Terms_3Clusters_Table"
]]

thematic_clusters <- conceptual_tables[[
  "ThematicMap_D_100Words_Walktrap_Clusters"
]]

thematic_keywords <- conceptual_tables[[
  "ThematicMap_D_100Words_Walktrap_Table"
]]

thematic_documents <- conceptual_tables[[
  "ThematicMap_D_100Words_Walktrap_Documents"
]]

thematic_evolution <- conceptual_tables[[
  "ThematicEvolution_C_100Words_3Slices_Louvain_Table"
]]

stopifnot(
  nrow(cooccurrence) == 29,
  nrow(factorial) == 47,
  nrow(thematic_clusters) == 10,
  nrow(thematic_keywords) == 47,
  nrow(thematic_documents) == 73,
  nrow(thematic_evolution) == 15
)

# ------------------------------------------------------------
# 14.3.9 - Co-occurrence network synthesis
# ------------------------------------------------------------

cooccurrence_ranked <- cooccurrence[
  order(-cooccurrence$PageRank),
]

cooccurrence_ranked$Rank <- seq_len(
  nrow(cooccurrence_ranked)
)

cooccurrence_cluster_summary <- do.call(
  rbind,
  lapply(
    sort(unique(cooccurrence$Cluster)),
    function(cluster_id) {
      current <- cooccurrence[
        cooccurrence$Cluster == cluster_id,
      ]
      current <- current[
        order(-current$PageRank),
      ]
      data.frame(
        Cluster = cluster_id,
        Number_Of_Keywords = nrow(current),
        Leading_Keyword = current$Node[1],
        Leading_PageRank = current$PageRank[1],
        Top_Keywords = paste(
          head(current$Node, 5),
          collapse = "; "
        ),
        All_Keywords = paste(
          current$Node,
          collapse = "; "
        )
      )
    }
  )
)

cat("\n===== CO-OCCURRENCE CLUSTERS =====\n")

print(
  cooccurrence_cluster_summary,
  row.names = FALSE
)

cat("\n===== TOP 10 NETWORK KEYWORDS =====\n")

print(
  head(cooccurrence_ranked, 10),
  row.names = FALSE
)

# ------------------------------------------------------------
# 14.3.10 - Thematic map synthesis
# ------------------------------------------------------------

thematic_cluster_summary <- thematic_clusters

thematic_cluster_summary$Keywords <- sapply(
  thematic_cluster_summary$Cluster,
  function(label) {
    paste(
      thematic_keywords$Words[
        thematic_keywords$Cluster_Label == label
      ],
      collapse = "; "
    )
  }
)

thematic_cluster_summary$Number_Of_Keywords <- sapply(
  thematic_cluster_summary$Cluster,
  function(label) {
    sum(
      thematic_keywords$Cluster_Label == label,
      na.rm = TRUE
    )
  }
)

thematic_cluster_summary <- thematic_cluster_summary[
  order(-thematic_cluster_summary$CallonCentrality),
]

cat("\n===== THEMATIC CLUSTERS =====\n")

print(
  thematic_cluster_summary,
  row.names = FALSE
)

# ------------------------------------------------------------
# 14.3.11 - Research algorithm thematic associations
# ------------------------------------------------------------

algorithm_thematic_associations <- merge(
  research_algorithms,
  thematic_keywords,
  by.x = "Keyword",
  by.y = "Words",
  all = FALSE
)

# Biblioshiny exports lowercase keywords.
# Standardize case for matching.

thematic_keywords_matching <- thematic_keywords

thematic_keywords_matching$Words <- toupper(
  trimws(thematic_keywords_matching$Words)
)

algorithm_thematic_associations <- merge(
  research_algorithms,
  thematic_keywords_matching,
  by.x = "Keyword",
  by.y = "Words",
  all.x = TRUE
)

algorithm_thematic_associations$Present_In_Map <-
  !is.na(
    algorithm_thematic_associations$Cluster_Label
  )

algorithm_thematic_associations <-
  algorithm_thematic_associations[
    , c(
      "Algorithm_Family",
      "Keyword",
      "Present_In_Map",
      "Occurrences",
      "Cluster",
      "Cluster_Label",
      "pagerank_centrality"
    )
  ]

cat("\n===== RESEARCH ALGORITHM THEMATIC ASSOCIATIONS =====\n")

print(
  algorithm_thematic_associations,
  row.names = FALSE
)

# ------------------------------------------------------------
# 14.3.12 - Thematic evolution synthesis
# ------------------------------------------------------------

# Retain only columns with documented names

evolution_columns <- c(
  "From",
  "To",
  "Words",
  "Weighted Inclusion Index",
  "Inclusion Index",
  "Occurrences",
  "Stability Index"
)

stopifnot(
  all(
    evolution_columns %in%
      names(thematic_evolution)
  )
)

thematic_evolution_summary <- thematic_evolution[
  , evolution_columns
]

thematic_evolution_summary <- thematic_evolution_summary[
  order(
    -thematic_evolution_summary[["Weighted Inclusion Index"]]
  ),
]

# Identify links containing research algorithms

target_algorithm_keywords <- unique(
  toupper(research_algorithms$Keyword)
)

thematic_evolution_summary$Research_Algorithm_Link <-
  sapply(
    thematic_evolution_summary$Words,
    function(words) {
      if (is.na(words)) {
        return(FALSE)
      }
      terms <- toupper(
        trimws(
          strsplit(words, ";", fixed = TRUE)[[1]]
        )
      )
      any(terms %in% target_algorithm_keywords)
    }
  )

cat("\n===== THEMATIC EVOLUTION LINKS =====\n")

print(
  thematic_evolution_summary,
  row.names = FALSE
)

# ------------------------------------------------------------
# 14.3.13 - Factorial analysis synthesis
# ------------------------------------------------------------

factorial_cluster_summary <- do.call(
  rbind,
  lapply(
    sort(unique(factorial$cluster)),
    function(cluster_id) {
      current <- factorial[
        factorial$cluster == cluster_id,
      ]
      data.frame(
        Cluster = cluster_id,
        Number_Of_Keywords = nrow(current),
        Percentage = round(
          nrow(current) / nrow(factorial) * 100,
          2
        ),
        Keywords = paste(
          current$word,
          collapse = "; "
        )
      )
    }
  )
)

cat("\n===== FACTORIAL CLUSTERS =====\n")

print(
  factorial_cluster_summary,
  row.names = FALSE
)

# ------------------------------------------------------------
# 14.3.14 - Thematic document distribution
# ------------------------------------------------------------

assigned_clusters <- trimws(
  as.character(thematic_documents$Assigned_cluster)
)

assigned_clusters[
  is.na(assigned_clusters) |
    assigned_clusters == ""
] <- "Unassigned"

thematic_document_distribution <- as.data.frame(
  table(assigned_clusters),
  stringsAsFactors = FALSE
)

names(thematic_document_distribution) <- c(
  "Cluster",
  "Documents"
)

thematic_document_distribution$Percentage <- round(
  thematic_document_distribution$Documents /
    nrow(thematic_documents) * 100,
  2
)

thematic_document_distribution <-
  thematic_document_distribution[
    order(-thematic_document_distribution$Documents),
  ]

cat("\n===== THEMATIC DOCUMENT DISTRIBUTION =====\n")

print(
  thematic_document_distribution,
  row.names = FALSE
)

# ------------------------------------------------------------
# 14.3.15 - Conceptual findings
# ------------------------------------------------------------

leading_node <- cooccurrence_ranked$Node[1]

leading_node_pagerank <- round(
  cooccurrence_ranked$PageRank[1],
  4
)

leading_theme <- thematic_cluster_summary$Cluster[1]

leading_theme_centrality <- round(
  thematic_cluster_summary$CallonCentrality[1],
  4
)

largest_factorial_cluster <- max(
  factorial_cluster_summary$Number_Of_Keywords
)

conceptual_findings <- data.frame(
  ID = sprintf("CF%02d", 1:8),
  Analysis = c(
    "Co-occurrence Network",
    "Co-occurrence Network",
    "Thematic Map",
    "Thematic Map",
    "Thematic Map",
    "Thematic Evolution",
    "Factorial Analysis",
    "Thematic Documents"
  ),
  Finding = c(
    paste(
      nrow(cooccurrence),
      "keyword nodes organized into",
      length(unique(cooccurrence$Cluster)),
      "clusters"
    ),
    paste(
      leading_node,
      "has the highest network PageRank:",
      leading_node_pagerank
    ),
    paste(
      nrow(thematic_clusters),
      "thematic clusters identified"
    ),
    paste(
      leading_theme,
      "has the highest Callon centrality:",
      leading_theme_centrality
    ),
    paste(
      "Feature analysis occurs in the",
      "price prediction thematic cluster"
    ),
    paste(
      nrow(thematic_evolution_summary),
      "thematic links;",
      sum(
        thematic_evolution_summary$
          Research_Algorithm_Link
      ),
      "contain selected algorithm keywords"
    ),
    paste(
      nrow(factorial),
      "keywords organized into",
      length(unique(factorial$cluster)),
      "clusters; largest cluster:",
      largest_factorial_cluster,
      "keywords"
    ),
    paste(
      nrow(thematic_documents),
      "document records available for",
      "thematic source identification"
    )
  ),
  Interpretation = c(
    "Related research concepts form identifiable groups",
    "Central concepts connect multiple research directions",
    "The corpus contains several thematic directions",
    "Random Forest represents a central research theme",
    "Feature-oriented studies may support RQ2",
    "Algorithm-related themes show temporal continuity",
    "A dominant conceptual group can be identified",
    "Thematic associations can support source prioritization"
  ),
  Research_Relevance = c(
    "RQ1",
    "RQ1",
    "RQ1; RQ2",
    "RQ1",
    "RQ2",
    "RQ1",
    "RQ1",
    "Source selection"
  ),
  Priority = c(
    "High",
    "High",
    "High",
    "High",
    "High",
    "High",
    "Medium",
    "High"
  ),
  Limitation = c(
    "Network depends on node filtering and clustering",
    "PageRank measures network position, not model quality",
    "Themes depend on analysis parameters",
    "Centrality does not establish predictive superiority",
    "Keyword evidence does not establish feature importance",
    "Unequal time slices and publication volumes",
    "47 exported terms despite 30-term configuration",
    "Thematic assignment does not establish full-text eligibility"
  )
)

cat("\n===== CONCEPTUAL FINDINGS =====\n")

print(
  conceptual_findings[
    , c("ID", "Analysis", "Finding", "Priority")
  ],
  row.names = FALSE
)

# ------------------------------------------------------------
# 14.3.16 - Conceptual analysis limitations
# ------------------------------------------------------------

conceptual_limitations <- data.frame(
  Analysis = c(
    "Co-occurrence Network",
    "Thematic Evolution",
    "Thematic Map",
    "Thematic Documents",
    "Factorial Analysis",
    "Author Keywords",
    "Diachronic Network"
  ),
  Limitation = c(
    "29 effective nodes from a 30-node configuration",
    "Four exported columns have undocumented NA names",
    "ClusterFrequency is not a document count",
    "SR contains missing or NaN values",
    "47 exported terms from a 30-term configuration",
    "Three corpus documents lack author keywords",
    "Only the 2018 figure is available"
  ),
  Treatment = c(
    "Report effective node count",
    "Retain seven explicitly named columns",
    "Interpret as aggregated keyword frequency",
    "Use DOI and title for document matching",
    "Report actual exported term count",
    "Acknowledge incomplete keyword coverage",
    "Exclude from main figure selection"
  )
)

# ------------------------------------------------------------
# 14.3.17 - Export conceptual synthesis
# ------------------------------------------------------------

conceptual_exports <- list(
  Cooccurrence_Keyword_Ranking =
    cooccurrence_ranked,
  Cooccurrence_Cluster_Summary =
    cooccurrence_cluster_summary,
  Thematic_Cluster_Summary =
    thematic_cluster_summary,
  Research_Algorithm_Thematic_Associations =
    algorithm_thematic_associations,
  Thematic_Evolution_Summary =
    thematic_evolution_summary,
  Factorial_Cluster_Summary =
    factorial_cluster_summary,
  Thematic_Document_Distribution =
    thematic_document_distribution,
  Conceptual_Findings_Synthesis =
    conceptual_findings
)

conceptual_export_paths <- file.path(
  synthesis_tables_dir,
  paste0(names(conceptual_exports), ".csv")
)

for (i in seq_along(conceptual_exports)) {
  write.csv(
    conceptual_exports[[i]],
    conceptual_export_paths[i],
    row.names = FALSE,
    fileEncoding = "UTF-8"
  )
}

limitations_path <- file.path(
  synthesis_documentation_dir,
  "Conceptual_Analysis_Limitations.csv"
)

write.csv(
  conceptual_limitations,
  limitations_path,
  row.names = FALSE
)

conceptual_rds_path <- file.path(
  synthesis_dir,
  "Conceptual_Findings_Synthesis.rds"
)

saveRDS(
  list(
    Results = conceptual_exports,
    Limitations = conceptual_limitations,
    Thematic_Documents = thematic_documents
  ),
  conceptual_rds_path
)

# ------------------------------------------------------------
# 14.3.18 - Final validation
# ------------------------------------------------------------

all_conceptual_exports <- c(
  conceptual_export_paths,
  limitations_path,
  conceptual_rds_path
)

stopifnot(
  all(file.exists(all_conceptual_exports)),
  all(file.info(all_conceptual_exports)$size > 0),
  sum(
    cooccurrence_cluster_summary$Number_Of_Keywords
  ) == nrow(cooccurrence),
  sum(
    factorial_cluster_summary$Number_Of_Keywords
  ) == nrow(factorial),
  sum(
    thematic_document_distribution$Documents
  ) == nrow(M),
  nrow(conceptual_findings) == 8
)

cat("\n===== CONCEPTUAL FINDINGS SYNTHESIS =====\n")

cat("Co-occurrence nodes:",
    nrow(cooccurrence), "\n")

cat("Co-occurrence clusters:",
    nrow(cooccurrence_cluster_summary), "\n")

cat("Thematic clusters:",
    nrow(thematic_cluster_summary), "\n")

cat("Thematic evolution links:",
    nrow(thematic_evolution_summary), "\n")

cat("Factorial keywords:",
    nrow(factorial), "\n")

cat("Factorial clusters:",
    nrow(factorial_cluster_summary), "\n")

cat("Thematic documents:",
    nrow(thematic_documents), "\n")

cat("Conceptual findings:",
    nrow(conceptual_findings), "\n")

cat("High-priority findings:",
    sum(conceptual_findings$Priority == "High"),
    "\n")

cat("Exported files:",
    length(all_conceptual_exports), "\n")

cat("Conceptual synthesis completed successfully.\n")

# ============================================================
# 14.4 - Intellectual Findings Synthesis
# ============================================================

# ------------------------------------------------------------
# 14.4.1 - Identify intellectual analysis exports
# ------------------------------------------------------------

stopifnot(dir.exists(intellectual_dir))

intellectual_files <- list.files(
  intellectual_dir,
  recursive = TRUE,
  full.names = TRUE
)

intellectual_files <- intellectual_files[
  tolower(basename(intellectual_files)) != "desktop.ini"
]

intellectual_inventory <- data.frame(
  File = substring(
    intellectual_files,
    nchar(intellectual_dir) + 2
  ),
  Extension = tolower(
    tools::file_ext(intellectual_files)
  ),
  Size_Bytes = file.info(intellectual_files)$size,
  Size_KB = round(
    file.info(intellectual_files)$size / 1024,
    2
  )
)

rownames(intellectual_inventory) <- NULL

cat("\n===== INTELLECTUAL ANALYSIS INVENTORY =====\n")

print(
  intellectual_inventory,
  row.names = FALSE
)

# ------------------------------------------------------------
# 14.4.2 - Separate tables and figures
# ------------------------------------------------------------

intellectual_table_files <- intellectual_files[
  tolower(tools::file_ext(intellectual_files)) %in%
    c("csv", "xlsx", "xls")
]

intellectual_figure_files <- intellectual_files[
  tolower(tools::file_ext(intellectual_files)) %in%
    c("png", "pdf", "jpg", "jpeg", "svg")
]

cat("\n===== INTELLECTUAL TABLES =====\n")

print(basename(intellectual_table_files))

cat("\n===== INTELLECTUAL FIGURES =====\n")

print(basename(intellectual_figure_files))

# ------------------------------------------------------------
# 14.4.3 - Load intellectual tables
# ------------------------------------------------------------

if (
  any(
    tolower(tools::file_ext(intellectual_table_files)) %in%
      c("xlsx", "xls")
  ) &&
  !requireNamespace("readxl", quietly = TRUE)
) {
  stop("Install readxl before running the synthesis.", call. = FALSE)
}

read_intellectual_table <- function(path) {
  extension <- tolower(tools::file_ext(path))
  if (extension == "csv") {
    result <- read.csv(
      path,
      stringsAsFactors = FALSE,
      check.names = FALSE
    )
  } else {
    result <- as.data.frame(
      readxl::read_excel(path)
    )
  }
  return(result)
}

intellectual_tables <- lapply(
  intellectual_table_files,
  read_intellectual_table
)

names(intellectual_tables) <- make.unique(
  tools::file_path_sans_ext(
    basename(intellectual_table_files)
  )
)

# ------------------------------------------------------------
# 14.4.4 - Inspect table structure
# ------------------------------------------------------------

intellectual_table_summary <- do.call(
  rbind,
  lapply(seq_along(intellectual_tables), function(i) {
    current_table <- intellectual_tables[[i]]
    data.frame(
      Table = names(intellectual_tables)[i],
      File = basename(intellectual_table_files[i]),
      Rows = nrow(current_table),
      Columns = ncol(current_table),
      Column_Names = paste(
        names(current_table),
        collapse = "; "
      )
    )
  })
)

rownames(intellectual_table_summary) <- NULL

cat("\n===== INTELLECTUAL TABLE STRUCTURE =====\n")

print(
  intellectual_table_summary,
  row.names = FALSE
)

# ------------------------------------------------------------
# 14.4.5 - Inspect intellectual table contents
# ------------------------------------------------------------

for (table_name in names(intellectual_tables)) {
  cat("\n========================================\n")
  cat("TABLE:", table_name, "\n")
  cat("========================================\n")
  print(
    intellectual_tables[[table_name]],
    row.names = FALSE
  )
}

# ------------------------------------------------------------
# 14.4.6 - Cited references availability
# ------------------------------------------------------------

has_references <- !is.na(M$CR) &
  trimws(M$CR) != ""

reference_coverage <- data.frame(
  Database = "Combined Corpus",
  Documents = nrow(M),
  Documents_With_CR = sum(has_references),
  Documents_Without_CR = sum(!has_references),
  Coverage_Percentage = round(
    sum(has_references) / nrow(M) * 100,
    2
  )
)

cat("\n===== CITED REFERENCES COVERAGE =====\n")

print(
  reference_coverage,
  row.names = FALSE
)

# ------------------------------------------------------------
# 14.4.7 - Reference coverage by database
# ------------------------------------------------------------

reference_coverage_by_database <- do.call(
  rbind,
  lapply(sort(unique(M$DB)), function(database) {
    database_index <- M$DB == database
    total_documents <- sum(database_index)
    documents_with_references <- sum(
      has_references[database_index]
    )
    data.frame(
      Database = database,
      Documents = total_documents,
      Documents_With_CR = documents_with_references,
      Documents_Without_CR =
        total_documents - documents_with_references,
      Coverage_Percentage = round(
        documents_with_references /
          total_documents * 100,
        2
      )
    )
  })
)

rownames(reference_coverage_by_database) <- NULL

cat("\n===== REFERENCE COVERAGE BY DATABASE =====\n")

print(
  reference_coverage_by_database,
  row.names = FALSE
)

# ------------------------------------------------------------
# 14.4.8 - Identify documents without references
# ------------------------------------------------------------

documents_without_references <- data.frame(
  Document_ID = M$UT[!has_references],
  Authors = M$AU[!has_references],
  Title = M$TI[!has_references],
  Year = M$PY[!has_references],
  DOI = M$DI[!has_references],
  Database = M$DB[!has_references]
)

cat("\n===== DOCUMENTS WITHOUT CITED REFERENCES =====\n")

print(
  documents_without_references,
  row.names = FALSE
)

# ------------------------------------------------------------
# 14.4.9 - Count recorded reference entries
# ------------------------------------------------------------

reference_counts <- vapply(
  M$CR,
  function(references) {
    if (
      is.na(references) ||
      trimws(references) == ""
    ) {
      return(NA_integer_)
    }
    entries <- trimws(
      strsplit(
        references,
        ";",
        fixed = TRUE
      )[[1]]
    )
    as.integer(sum(entries != ""))
  },
  integer(1)
)

reference_statistics <- data.frame(
  Indicator = c(
    "Documents with cited references",
    "Documents without cited references",
    "Recorded reference entries",
    "Mean references per covered document",
    "Median references per covered document",
    "Minimum references per covered document",
    "Maximum references per covered document"
  ),
  Value = c(
    sum(has_references),
    sum(!has_references),
    sum(reference_counts, na.rm = TRUE),
    round(mean(reference_counts, na.rm = TRUE), 2),
    median(reference_counts, na.rm = TRUE),
    min(reference_counts, na.rm = TRUE),
    max(reference_counts, na.rm = TRUE)
  )
)

cat("\n===== REFERENCE STATISTICS =====\n")

print(
  reference_statistics,
  row.names = FALSE
)

# ------------------------------------------------------------
# 14.4.10 - Export intellectual analysis inputs
# ------------------------------------------------------------

intellectual_input_exports <- list(
  Intellectual_Inputs_Inventory =
    intellectual_inventory,
  Intellectual_Inputs_Structure =
    intellectual_table_summary,
  Cited_References_Coverage =
    reference_coverage,
  Cited_References_Coverage_By_Database =
    reference_coverage_by_database,
  Documents_Without_Cited_References =
    documents_without_references,
  Cited_References_Statistics =
    reference_statistics
)

intellectual_input_paths <- file.path(
  synthesis_documentation_dir,
  paste0(
    names(intellectual_input_exports),
    ".csv"
  )
)

for (i in seq_along(intellectual_input_exports)) {
  write.csv(
    intellectual_input_exports[[i]],
    intellectual_input_paths[i],
    row.names = FALSE,
    fileEncoding = "UTF-8"
  )
}

# ------------------------------------------------------------
# 14.4.11 - Final validation
# ------------------------------------------------------------

stopifnot(
  length(intellectual_files) > 0,
  length(intellectual_table_files) > 0,
  length(intellectual_figure_files) > 0,
  all(file.info(intellectual_files)$size > 0),
  length(intellectual_tables) ==
    length(intellectual_table_files),
  sum(reference_coverage_by_database$Documents) ==
    nrow(M),
  sum(has_references) == 61,
  sum(!has_references) == 12,
  nrow(documents_without_references) == 12,
  all(file.exists(intellectual_input_paths)),
  all(file.info(intellectual_input_paths)$size > 0)
)

cat("\n===== INTELLECTUAL INPUTS VALIDATION =====\n")

cat("Total intellectual files:",
    length(intellectual_files), "\n")

cat("Intellectual tables:",
    length(intellectual_table_files), "\n")

cat("Intellectual figures:",
    length(intellectual_figure_files), "\n")

cat("Loaded tables:",
    length(intellectual_tables), "\n")

cat("Documents with cited references:",
    sum(has_references), "\n")

cat("Documents without cited references:",
    sum(!has_references), "\n")

cat("Exported files:",
    length(intellectual_input_paths), "\n")

cat("Intellectual inputs loaded successfully.\n")

# ------------------------------------------------------------
# 14.4.12 - Select intellectual analysis configurations
# ------------------------------------------------------------

cocitation <- intellectual_tables[[
  "Cocitation_D_30Nodes_Louvain_Table"
]]

historiograph <- intellectual_tables[[
  "Historiograph_C_10Nodes_Table"
]]

stopifnot(
  nrow(cocitation) == 29,
  nrow(historiograph) == 10,
  all(
    c("Node", "Cluster", "Betweenness",
      "Closeness", "PageRank") %in% names(cocitation)
  ),
  all(
    c("Paper", "Title", "DOI", "Year",
      "LCS", "GCS", "cluster",
      "Author_Keywords") %in% names(historiograph)
  )
)

# ------------------------------------------------------------
# 14.4.13 - Co-citation network rankings
# ------------------------------------------------------------

cocitation_ranked <- cocitation[
  order(-cocitation$PageRank),
]

cocitation_ranked$PageRank_Rank <- rank(
  -cocitation_ranked$PageRank,
  ties.method = "min"
)

cocitation_ranked$Betweenness_Rank <- rank(
  -cocitation_ranked$Betweenness,
  ties.method = "min"
)

cocitation_ranked$Closeness_Rank <- rank(
  -cocitation_ranked$Closeness,
  ties.method = "min"
)

cocitation_betweenness <- cocitation_ranked[
  order(-cocitation_ranked$Betweenness),
]

cat("\n===== TOP 10 NODES BY PAGERANK =====\n")

print(
  head(cocitation_ranked, 10),
  row.names = FALSE
)

cat("\n===== TOP 10 NODES BY BETWEENNESS =====\n")

print(
  head(cocitation_betweenness, 10),
  row.names = FALSE
)

# ------------------------------------------------------------
# 14.4.14 - Co-citation cluster synthesis
# ------------------------------------------------------------

cocitation_cluster_summary <- do.call(
  rbind,
  lapply(
    sort(unique(cocitation$Cluster)),
    function(cluster_id) {
      current <- cocitation[
        cocitation$Cluster == cluster_id,
      ]
      current <- current[
        order(-current$PageRank),
      ]
      data.frame(
        Cluster = cluster_id,
        Number_Of_Nodes = nrow(current),
        Percentage = round(
          nrow(current) / nrow(cocitation) * 100,
          2
        ),
        Leading_PageRank_Node = current$Node[1],
        Leading_PageRank = current$PageRank[1],
        Leading_Betweenness_Node = current$Node[
          which.max(current$Betweenness)
        ],
        Maximum_Betweenness = max(
          current$Betweenness
        ),
        All_Nodes = paste(
          current$Node,
          collapse = "; "
        )
      )
    }
  )
)

rownames(cocitation_cluster_summary) <- NULL

cat("\n===== CO-CITATION CLUSTER SUMMARY =====\n")

print(
  cocitation_cluster_summary,
  row.names = FALSE
)

# ------------------------------------------------------------
# 14.4.15 - Potential reference label ambiguity
# ------------------------------------------------------------

cocitation_reference_labels <- cocitation

# Remove numerical suffixes for diagnostic purposes only.
# Do not merge nodes automatically.

cocitation_reference_labels$Base_Label <- sub(
  "-[0-9]+$",
  "",
  trimws(tolower(cocitation_reference_labels$Node))
)

reference_label_counts <- table(
  cocitation_reference_labels$Base_Label
)

ambiguous_reference_labels <- names(
  reference_label_counts[
    reference_label_counts > 1
  ]
)

reference_label_ambiguity <- do.call(
  rbind,
  lapply(
    ambiguous_reference_labels,
    function(label) {
      current <- cocitation_reference_labels[
        cocitation_reference_labels$Base_Label == label,
      ]
      data.frame(
        Base_Label = label,
        Number_Of_Variants = nrow(current),
        Original_Labels = paste(
          current$Node,
          collapse = "; "
        ),
        Clusters = paste(
          sort(unique(current$Cluster)),
          collapse = "; "
        ),
        Status = "Requires reference identity verification"
      )
    }
  )
)

cat("\n===== POTENTIAL REFERENCE LABEL AMBIGUITY =====\n")

print(
  reference_label_ambiguity,
  row.names = FALSE
)

# ------------------------------------------------------------
# 14.4.16 - Historiograph metadata validation
# ------------------------------------------------------------

normalize_intellectual_doi <- function(x) {
  x <- tolower(trimws(as.character(x)))
  x <- sub(
    "^https?://(dx\\.)?doi\\.org/",
    "",
    x
  )
  x <- sub("^doi:\\s*", "", x)
  x[x == ""] <- NA_character_
  return(x)
}

historiograph_validated <- historiograph

historiograph_validated$Normalized_DOI <-
  normalize_intellectual_doi(
    historiograph_validated$DOI
  )

corpus_doi <- normalize_intellectual_doi(M$DI)

historiograph_match <- match(
  historiograph_validated$Normalized_DOI,
  corpus_doi
)

# Missing DOI values must not produce a match.

historiograph_match[
  is.na(historiograph_validated$Normalized_DOI)
] <- NA_integer_

historiograph_validated$Matched_In_Corpus <-
  !is.na(historiograph_match)

historiograph_validated$Document_ID <-
  M$UT[historiograph_match]

historiograph_validated$Database <-
  M$DB[historiograph_match]

historiograph_validated$Corpus_Title <-
  M$TI[historiograph_match]

historiograph_validated$Corpus_Citations <-
  M$TC[historiograph_match]

historiograph_validated$Corpus_CR_Available <-
  has_references[historiograph_match]

historiograph_validated$GCS_Matches_Corpus <-
  historiograph_validated$GCS ==
  historiograph_validated$Corpus_Citations

historiograph_validated$LCS_Exceeds_GCS <-
  historiograph_validated$LCS >
  historiograph_validated$GCS

historiograph_validated$Citation_Difference <-
  historiograph_validated$LCS -
  historiograph_validated$GCS

historiograph_validated$LCS_Status <- ifelse(
  is.na(historiograph_validated$LCS_Exceeds_GCS),
  "Missing citation information",
  ifelse(
    historiograph_validated$LCS_Exceeds_GCS,
    "LCS exceeds GCS - requires verification",
    "No LCS-GCS inconsistency detected"
  )
)

historiograph_inconsistencies <- historiograph_validated[
  which(historiograph_validated$LCS_Exceeds_GCS),
]

cat("\n===== HISTORIOGRAPH VALIDATION =====\n")

print(
  historiograph_validated[
    , c(
      "Paper",
      "Year",
      "Database",
      "LCS",
      "GCS",
      "Corpus_Citations",
      "Matched_In_Corpus",
      "GCS_Matches_Corpus",
      "LCS_Exceeds_GCS"
    )
  ],
  row.names = FALSE
)

cat("\n===== HISTORIOGRAPH INCONSISTENCIES =====\n")

print(
  historiograph_inconsistencies[
    , c(
      "Title",
      "Year",
      "Database",
      "LCS",
      "GCS",
      "Citation_Difference",
      "LCS_Status"
    )
  ],
  row.names = FALSE
)

# ------------------------------------------------------------
# 14.4.17 - Research algorithm associations
# ------------------------------------------------------------

extract_intellectual_keywords <- function(x) {
  if (
    is.na(x) ||
    trimws(x) == "" ||
    toupper(trimws(x)) == "NAN"
  ) {
    return(character(0))
  }
  keywords <- toupper(
    trimws(
      strsplit(
        x,
        ";",
        fixed = TRUE
      )[[1]]
    )
  )
  unique(keywords[keywords != ""])
}

historiograph_algorithm_associations <-
  historiograph_validated[
    , c(
      "Document_ID",
      "Title",
      "Year",
      "DOI",
      "Database",
      "GCS",
      "LCS",
      "Author_Keywords"
    )
  ]

# Prefer the standardized keywords from the final corpus.

historiograph_algorithm_associations$Corpus_Keywords <-
  M$DE[historiograph_match]

historiograph_algorithm_associations$Keywords_Available <-
  vapply(
    historiograph_algorithm_associations$Corpus_Keywords,
    function(x) {
      length(extract_intellectual_keywords(x)) > 0
    },
    logical(1)
  )

algorithm_column_names <- c(
  "Linear_Regression",
  "Random_Forest",
  "Gradient_Boosting"
)

for (i in seq_along(research_algorithm_groups)) {
  target_keywords <- research_algorithm_groups[[i]]
  historiograph_algorithm_associations[[
  algorithm_column_names[i]
]] <- vapply(
    historiograph_algorithm_associations$Corpus_Keywords,
    function(keywords) {
      terms <- extract_intellectual_keywords(keywords)
      if (length(terms) == 0) {
        return(NA)
      }
      any(terms %in% target_keywords)
    },
    logical(1)
  )
}

historiograph_algorithm_associations$Matched_Algorithm_Families <-
  rowSums(
    historiograph_algorithm_associations[
      , algorithm_column_names
    ],
    na.rm = TRUE
  )

historiograph_algorithm_associations$Matched_Algorithm_Families[
  !historiograph_algorithm_associations$Keywords_Available
] <- NA_integer_

historiograph_algorithm_associations$RQ1_Keyword_Evidence <-
  ifelse(
    !historiograph_algorithm_associations$Keywords_Available,
    "Unknown - missing author keywords",
    ifelse(
      historiograph_algorithm_associations$
        Matched_Algorithm_Families > 0,
      "Target algorithm keyword evidence",
      "No target algorithm keyword detected"
    )
  )

historiograph_algorithm_associations <-
  historiograph_algorithm_associations[
    order(
      -historiograph_algorithm_associations$
        Matched_Algorithm_Families,
      -historiograph_algorithm_associations$GCS,
      na.last = TRUE
    ),
  ]

historiograph_research_candidates <-
  historiograph_algorithm_associations[
    which(
      historiograph_algorithm_associations$
        Matched_Algorithm_Families > 0
    ),
  ]

cat("\n===== HISTORIOGRAPH ALGORITHM ASSOCIATIONS =====\n")

print(
  historiograph_algorithm_associations[
    , c(
      "Title",
      "Year",
      algorithm_column_names,
      "Matched_Algorithm_Families",
      "RQ1_Keyword_Evidence"
    )
  ],
  row.names = FALSE
)

cat("\n===== HISTORIOGRAPH RESEARCH CANDIDATES =====\n")

print(
  historiograph_research_candidates[
    , c(
      "Title",
      "Year",
      "DOI",
      "Matched_Algorithm_Families"
    )
  ],
  row.names = FALSE
)

# ------------------------------------------------------------
# 14.4.18 - Intellectual findings synthesis
# ------------------------------------------------------------

intellectual_findings <- data.frame(
  ID = sprintf("IF%02d", 1:8),
  Analysis = c(
    "Reference Coverage",
    "Reference Statistics",
    "Co-citation Network",
    "Co-citation Network",
    "Co-citation Network",
    "Historiograph",
    "Historiograph Validation",
    "Research Algorithm Associations"
  ),
  Finding = c(
    paste0(
      sum(has_references),
      " of ",
      nrow(M),
      " documents have cited references (",
      round(sum(has_references) / nrow(M) * 100, 2),
      "%)"
    ),
    paste(
      sum(reference_counts, na.rm = TRUE),
      "recorded reference entries"
    ),
    paste(
      nrow(cocitation),
      "reference nodes organized into",
      length(unique(cocitation$Cluster)),
      "clusters"
    ),
    paste(
      cocitation_ranked$Node[1],
      "has the highest PageRank:",
      round(cocitation_ranked$PageRank[1], 5)
    ),
    paste(
      cocitation_betweenness$Node[1],
      "has the highest betweenness:",
      round(cocitation_betweenness$Betweenness[1], 2)
    ),
    paste(
      nrow(historiograph),
      "documents assigned to",
      length(unique(historiograph$cluster)),
      "historical cluster(s)"
    ),
    paste(
      nrow(historiograph_inconsistencies),
      "documents have LCS greater than GCS"
    ),
    paste(
      nrow(historiograph_research_candidates),
      "historiograph documents contain",
      "selected algorithm keywords"
    )
  ),
  Interpretation = c(
    "Reference-based analyses have incomplete corpus coverage",
    "Recorded references provide evidence for intellectual mapping",
    "The network identifies groups of co-cited reference labels",
    "The node occupies a prominent network position",
    "The node connects different parts of the network",
    "The historiograph identifies a historical document group",
    "Local citation indicators require further verification",
    "These documents are candidates for targeted full-text review"
  ),
  Research_Relevance = c(
    "Methodology",
    "Methodology",
    "Source selection",
    "Source selection",
    "Source selection",
    "Source selection",
    "Methodology",
    "RQ1"
  ),
  Priority = c(
    "High",
    "Medium",
    "High",
    "Medium",
    "Medium",
    "High",
    "High",
    "High"
  ),
  Limitation = c(
    "Cited references are unavailable for IEEE Xplore records",
    "Reference entries are not unique cited publications",
    "Reference label variants may represent the same publication",
    "PageRank does not establish methodological quality",
    "Betweenness depends on network filtering and construction",
    "Historical links depend on available reference metadata",
    "Citation coverage and reference matching may differ",
    "Keyword presence does not establish actual algorithm use"
  )
)

cat("\n===== INTELLECTUAL FINDINGS =====\n")

print(
  intellectual_findings[
    , c("ID", "Analysis", "Finding", "Priority")
  ],
  row.names = FALSE
)

# ------------------------------------------------------------
# 14.4.19 - Intellectual analysis limitations
# ------------------------------------------------------------

intellectual_limitations <- data.frame(
  Analysis = c(
    "Reference Coverage",
    "Reference Counts",
    "Co-citation Network",
    "Co-citation Network",
    "Co-citation Network",
    "Historiograph",
    "Historiograph",
    "Citation Impact",
    "Source Selection"
  ),
  Limitation = c(
    "12 IEEE Xplore documents lack CR metadata",
    "Reference counts include repeated entries across documents",
    "29 effective nodes from a 30-node configuration",
    "Potential reference identity ambiguity",
    "Cited references may predate the corpus search period",
    "Two documents have LCS greater than GCS",
    "Historical citation links have incomplete coverage",
    "Global citation counts originate from different databases",
    "Bibliometric prominence does not establish full-text eligibility"
  ),
  Treatment = c(
    "Report reference coverage by database",
    "Report recorded entries rather than unique references",
    "Report the actual exported node count",
    "Preserve original labels and flag potential variants",
    "Distinguish cited references from corpus publications",
    "Do not use LCS as a decisive selection criterion",
    "Interpret historical relationships cautiously",
    "Acknowledge differences in citation coverage",
    "Verify research relevance through full-text assessment"
  )
)

# ------------------------------------------------------------
# 14.4.20 - Export and validate intellectual synthesis
# ------------------------------------------------------------

intellectual_exports <- list(
  Cocitation_Node_Ranking =
    cocitation_ranked,
  Cocitation_Betweenness_Ranking =
    cocitation_betweenness,
  Cocitation_Cluster_Summary =
    cocitation_cluster_summary,
  Cocitation_Reference_Label_Ambiguity =
    reference_label_ambiguity,
  Historiograph_Validated =
    historiograph_validated,
  Historiograph_Citation_Inconsistencies =
    historiograph_inconsistencies,
  Historiograph_Algorithm_Associations =
    historiograph_algorithm_associations,
  Historiograph_Research_Candidates =
    historiograph_research_candidates,
  Intellectual_Findings_Synthesis =
    intellectual_findings
)

intellectual_export_paths <- file.path(
  synthesis_tables_dir,
  paste0(names(intellectual_exports), ".csv")
)

for (i in seq_along(intellectual_exports)) {
  write.csv(
    intellectual_exports[[i]],
    intellectual_export_paths[i],
    row.names = FALSE,
    fileEncoding = "UTF-8"
  )
}

intellectual_limitations_path <- file.path(
  synthesis_documentation_dir,
  "Intellectual_Analysis_Limitations.csv"
)

write.csv(
  intellectual_limitations,
  intellectual_limitations_path,
  row.names = FALSE
)

intellectual_rds_path <- file.path(
  synthesis_dir,
  "Intellectual_Findings_Synthesis.rds"
)

saveRDS(
  list(
    Results = intellectual_exports,
    Limitations = intellectual_limitations,
    Reference_Coverage = reference_coverage,
    Reference_Coverage_By_Database =
      reference_coverage_by_database
  ),
  intellectual_rds_path
)

all_intellectual_exports <- c(
  intellectual_export_paths,
  intellectual_limitations_path,
  intellectual_rds_path
)

stopifnot(
  nrow(cocitation_ranked) == 29,
  nrow(cocitation_cluster_summary) == 4,
  sum(cocitation_cluster_summary$Number_Of_Nodes) ==
    nrow(cocitation),
  nrow(historiograph_validated) == 10,
  all(historiograph_validated$Matched_In_Corpus),
  nrow(historiograph_inconsistencies) == 2,
  nrow(intellectual_findings) == 8,
  all(file.exists(all_intellectual_exports)),
  all(file.info(all_intellectual_exports)$size > 0)
)

cat("\n===== INTELLECTUAL FINDINGS SYNTHESIS =====\n")

cat("Co-citation nodes:",
    nrow(cocitation_ranked), "\n")

cat("Co-citation clusters:",
    nrow(cocitation_cluster_summary), "\n")

cat("Potential ambiguous reference groups:",
    nrow(reference_label_ambiguity), "\n")

cat("Historiograph documents:",
    nrow(historiograph_validated), "\n")

cat("Documents matched to corpus:",
    sum(historiograph_validated$Matched_In_Corpus), "\n")

cat("GCS matches corpus:",
    sum(historiograph_validated$GCS_Matches_Corpus,
        na.rm = TRUE), "\n")

cat("LCS-GCS inconsistencies:",
    nrow(historiograph_inconsistencies), "\n")

cat("Research algorithm candidates:",
    nrow(historiograph_research_candidates), "\n")

cat("Intellectual findings:",
    nrow(intellectual_findings), "\n")

cat("High-priority findings:",
    sum(intellectual_findings$Priority == "High"),
    "\n")

cat("Exported files:",
    length(all_intellectual_exports), "\n")

cat("Intellectual synthesis completed successfully.\n")

# ============================================================
# 14.5 - SOCIAL FINDINGS SYNTHESIS
# ============================================================

# ------------------------------------------------------------
# 14.5.1 - Locate social structure exports
# ------------------------------------------------------------

social_files <- list.files(
  social_dir,
  recursive = TRUE,
  full.names = TRUE
)

social_files <- social_files[
  tolower(basename(social_files)) != "desktop.ini"
]

stopifnot(
  length(social_files) > 0,
  all(file.exists(social_files)),
  all(file.info(social_files)$size > 0)
)

social_inventory <- data.frame(
  File = basename(social_files),
  Path = social_files,
  Extension = tolower(tools::file_ext(social_files)),
  Size_Bytes = file.info(social_files)$size
)

cat("\n===== SOCIAL STRUCTURE FILES =====\n")

print(social_inventory, row.names = FALSE)

# ------------------------------------------------------------
# 14.5.2 - Identify tables and figures
# ------------------------------------------------------------

social_table_paths <- social_files[
  tolower(tools::file_ext(social_files)) %in%
    c("csv", "xlsx", "xls")
]

social_figure_paths <- social_files[
  tolower(tools::file_ext(social_files)) %in%
    c("png", "pdf", "svg", "jpg", "jpeg")
]

cat("\n===== SOCIAL TABLES =====\n")

print(basename(social_table_paths))

cat("\n===== SOCIAL FIGURES =====\n")

print(basename(social_figure_paths))

stopifnot(
  length(social_table_paths) > 0,
  length(social_figure_paths) > 0
)

# ------------------------------------------------------------
# 14.5.3 - Import social structure tables
# ------------------------------------------------------------

if (!requireNamespace("readxl", quietly = TRUE)) {
  stop("Install readxl before running the synthesis.", call. = FALSE)
}

social_tables <- lapply(
  social_table_paths,
  function(path) {
    extension <- tolower(tools::file_ext(path))
    if (extension == "csv") {
      read.csv(
        path,
        stringsAsFactors = FALSE,
        check.names = FALSE
      )
    } else {
      as.data.frame(
        readxl::read_excel(path)
      )
    }
  }
)

names(social_tables) <- tools::file_path_sans_ext(
  basename(social_table_paths)
)

stopifnot(
  length(social_tables) == length(social_table_paths),
  all(sapply(social_tables, nrow) > 0)
)

# ------------------------------------------------------------
# 14.5.4 - Inspect imported table structures
# ------------------------------------------------------------

social_table_summary <- do.call(
  rbind,
  lapply(
    names(social_tables),
    function(name) {
      current <- social_tables[[name]]
      data.frame(
        Table = name,
        Rows = nrow(current),
        Columns = ncol(current),
        Column_Names = paste(
          names(current),
          collapse = "; "
        )
      )
    }
  )
)

rownames(social_table_summary) <- NULL

cat("\n===== SOCIAL TABLE STRUCTURES =====\n")

print(
  social_table_summary,
  row.names = FALSE
)

for (name in names(social_tables)) {
  cat("\n===== TABLE:", name, "=====\n")
  print(
    social_tables[[name]],
    row.names = FALSE
  )
}

# ------------------------------------------------------------
# 14.5.5 - Social metadata coverage
# ------------------------------------------------------------

social_fields <- c(
  "AU",
  "AF",
  "C1",
  "AU_UN",
  "AU1_UN",
  "RP",
  "AU_CO",
  "AU1_CO"
)

social_metadata_coverage <- do.call(
  rbind,
  lapply(
    social_fields,
    function(field) {
      field_exists <- field %in% names(M)
      if (field_exists) {
        values <- trimws(
          as.character(M[[field]])
        )
        available <- sum(
          !is.na(values) &
            !toupper(values) %in% c(
              "",
              "NA",
              "NAN",
              "NOTREPORTED",
              "NOT REPORTED"
            )
        )
      } else {
        available <- NA_integer_
      }
      data.frame(
        Field = field,
        Field_Exists = field_exists,
        Total_Documents = nrow(M),
        Available = available,
        Missing = nrow(M) - available,
        Coverage_Percentage = round(
          available / nrow(M) * 100,
          2
        )
      )
    }
  )
)

cat("\n===== SOCIAL METADATA COVERAGE =====\n")

print(
  social_metadata_coverage,
  row.names = FALSE
)

# ------------------------------------------------------------
# 14.5.6 - Author and institution collaboration indicators
# ------------------------------------------------------------

extract_social_entities <- function(x) {
  if (
    is.na(x) ||
    toupper(trimws(x)) %in% c(
      "",
      "NA",
      "NAN",
      "NOTREPORTED",
      "NOT REPORTED"
    )
  ) {
    return(character(0))
  }
  entities <- trimws(
    strsplit(
      x,
      ";",
      fixed = TRUE
    )[[1]]
  )
  unique(
    entities[
      !toupper(entities) %in% c(
        "",
        "NA",
        "NAN",
        "NOTREPORTED",
        "NOT REPORTED"
      )
    ]
  )
}

author_counts_social <- vapply(
  M$AU,
  function(x) {
    length(extract_social_entities(x))
  },
  integer(1)
)

institution_counts_social <- vapply(
  M$AU_UN,
  function(x) {
    length(extract_social_entities(x))
  },
  integer(1)
)

social_collaboration_indicators <- data.frame(
  Indicator = c(
    "Total documents",
    "Single-authored documents",
    "Multi-authored documents",
    "Multi-authored documents (%)",
    "Mean authors per document",
    "Maximum authors per document",
    "Single-institution documents",
    "Multi-institution documents",
    "Multi-institution documents (%)",
    "Mean institutions per document",
    "Maximum institutions per document"
  ),
  Value = c(
    nrow(M),
    sum(author_counts_social == 1),
    sum(author_counts_social > 1),
    round(
      sum(author_counts_social > 1) /
        nrow(M) * 100,
      2
    ),
    round(mean(author_counts_social), 2),
    max(author_counts_social),
    sum(institution_counts_social == 1),
    sum(institution_counts_social > 1),
    round(
      sum(institution_counts_social > 1) /
        nrow(M) * 100,
      2
    ),
    round(mean(institution_counts_social), 2),
    max(institution_counts_social)
  )
)

cat("\n===== SOCIAL COLLABORATION INDICATORS =====\n")

print(
  social_collaboration_indicators,
  row.names = FALSE
)

social_document_collaboration <- data.frame(
  Document_ID = M$UT,
  Title = M$TI,
  Year = M$PY,
  Database = M$DB,
  Authors = M$AU,
  Institutions = M$AU_UN,
  Number_Of_Authors = author_counts_social,
  Number_Of_Institutions = institution_counts_social,
  Multi_Authored = author_counts_social > 1,
  Multi_Institutional = institution_counts_social > 1
)

# ------------------------------------------------------------
# 14.5.7 - Export and validate social analysis inputs
# ------------------------------------------------------------

social_input_exports <- list(
  Social_Inputs_Inventory =
    social_inventory,
  Social_Inputs_Structure =
    social_table_summary,
  Social_Metadata_Coverage =
    social_metadata_coverage,
  Social_Collaboration_Indicators =
    social_collaboration_indicators,
  Social_Document_Collaboration =
    social_document_collaboration
)

social_input_export_paths <- file.path(
  synthesis_tables_dir,
  paste0(
    names(social_input_exports),
    ".csv"
  )
)

for (i in seq_along(social_input_exports)) {
  write.csv(
    social_input_exports[[i]],
    social_input_export_paths[i],
    row.names = FALSE,
    fileEncoding = "UTF-8"
  )
}

social_inputs_rds_path <- file.path(
  synthesis_dir,
  "Social_Analysis_Inputs.rds"
)

saveRDS(
  list(
    Inventory = social_inventory,
    Tables = social_tables,
    Table_Summary = social_table_summary,
    Metadata_Coverage = social_metadata_coverage,
    Collaboration_Indicators =
      social_collaboration_indicators,
    Document_Collaboration =
      social_document_collaboration
  ),
  social_inputs_rds_path
)

all_social_input_exports <- c(
  social_input_export_paths,
  social_inputs_rds_path
)

stopifnot(
  nrow(social_document_collaboration) == nrow(M),
  sum(author_counts_social == 1) == 2,
  sum(author_counts_social > 1) == 71,
  sum(author_counts_social) == 292,
  sum(institution_counts_social) == 119,
  sum(institution_counts_social > 1) == 27,
  all(file.exists(all_social_input_exports)),
  all(file.info(all_social_input_exports)$size > 0)
)

cat("\n===== SOCIAL INPUTS VALIDATION =====\n")

cat("Social files:",
    nrow(social_inventory), "\n")

cat("Social tables:",
    length(social_table_paths), "\n")

cat("Social figures:",
    length(social_figure_paths), "\n")

cat("Loaded tables:",
    length(social_tables), "\n")

cat("Single-authored documents:",
    sum(author_counts_social == 1), "\n")

cat("Multi-authored documents:",
    sum(author_counts_social > 1), "\n")

cat("Multi-institution documents:",
    sum(institution_counts_social > 1), "\n")

cat("Exported files:",
    length(all_social_input_exports), "\n")

cat("Social inputs loaded successfully.\n")

# ------------------------------------------------------------
# 14.5.8 - Select representative social tables
# ------------------------------------------------------------

country_edges <- social_tables[[
  "Countries_Collaboration_Table"
]]

country_network <- social_tables[[
  "Country_Collaboration_B_Table"
]]

institution_network <- social_tables[[
  "Institution_Collaboration_B_109Nodes_Table"
]]

stopifnot(
  nrow(country_edges) == 6,
  nrow(country_network) == 8,
  nrow(institution_network) == 70,
  length(unique(country_network$Cluster)) == 3,
  length(unique(institution_network$Cluster)) == 24,
  all(country_edges$Frequency == 1)
)

# ------------------------------------------------------------
# 14.5.9 - Rank social network nodes
# ------------------------------------------------------------

rank_social_nodes <- function(network) {
  ranked <- network[
    order(
      -network$PageRank,
      -network$Betweenness,
      network$Node
    ),
  ]
  ranked$Rank <- rank(
    -ranked$PageRank,
    ties.method = "min"
  )
  rownames(ranked) <- NULL
  return(ranked)
}

country_network_ranked <- rank_social_nodes(
  country_network
)

institution_network_ranked <- rank_social_nodes(
  institution_network
)

cat("\n===== COUNTRY NETWORK RANKING =====\n")

print(
  country_network_ranked,
  row.names = FALSE
)

cat("\n===== TOP 10 INSTITUTION NETWORK NODES =====\n")

print(
  head(institution_network_ranked, 10),
  row.names = FALSE
)

# ------------------------------------------------------------
# 14.5.10 - Summarize collaboration clusters
# ------------------------------------------------------------

summarize_social_clusters <- function(network) {
  result <- do.call(
    rbind,
    lapply(
      sort(unique(network$Cluster)),
      function(cluster_id) {
        current <- network[
          network$Cluster == cluster_id,
        ]
        current <- rank_social_nodes(current)
        leading_nodes <- current$Node[
          current$PageRank == max(current$PageRank)
        ]
        data.frame(
          Cluster = cluster_id,
          Number_Of_Nodes = nrow(current),
          Leading_Nodes = paste(
            leading_nodes,
            collapse = "; "
          ),
          Maximum_PageRank = max(
            current$PageRank
          ),
          All_Nodes = paste(
            current$Node,
            collapse = "; "
          )
        )
      }
    )
  )
  rownames(result) <- NULL
  return(result)
}

country_cluster_summary <- summarize_social_clusters(
  country_network
)

institution_cluster_summary <- summarize_social_clusters(
  institution_network
)

cat("\n===== COUNTRY CLUSTERS =====\n")

print(
  country_cluster_summary,
  row.names = FALSE
)

cat("\n===== INSTITUTION CLUSTERS =====\n")

print(
  institution_cluster_summary,
  row.names = FALSE
)

# ------------------------------------------------------------
# 14.5.11 - Social network indicators
# ------------------------------------------------------------

social_network_summary <- data.frame(
  Indicator = c(
    "Distinct author labels",
    "Authors associated with one publication",
    "Distinct institutions in corpus",
    "Institutions represented in network",
    "Institution network clusters",
    "Largest institution cluster",
    "Countries represented in network",
    "Country network clusters",
    "International collaboration pairs",
    "Pairs with repeated collaboration",
    "Maximum country collaboration frequency"
  ),
  Value = c(
    length(
      unique(
        unlist(
          lapply(M$AU, extract_social_entities)
        )
      )
    ),
    quantitative_results$Author_Indicators$Value[
      quantitative_results$Author_Indicators$Indicator ==
        "Authors with one publication"
    ],
    length(
      unique(
        unlist(
          lapply(M$AU_UN, extract_social_entities)
        )
      )
    ),
    nrow(institution_network),
    nrow(institution_cluster_summary),
    max(
      institution_cluster_summary$Number_Of_Nodes
    ),
    nrow(country_network),
    nrow(country_cluster_summary),
    nrow(country_edges),
    sum(country_edges$Frequency > 1),
    max(country_edges$Frequency)
  )
)

cat("\n===== SOCIAL NETWORK SUMMARY =====\n")

print(
  social_network_summary,
  row.names = FALSE
)

# ------------------------------------------------------------
# 14.5.12 - Build social findings synthesis
# ------------------------------------------------------------

social_findings <- data.frame(
  ID = sprintf("SF%02d", 1:8),
  Dimension = c(
    "Author Collaboration",
    "Author Productivity",
    "Institution Collaboration",
    "Institution Network",
    "Institution Centrality",
    "Country Network",
    "Country Centrality",
    "International Collaboration"
  ),
  Finding = c(
    paste0(
      sum(author_counts_social > 1),
      " documents (",
      round(mean(author_counts_social > 1) * 100, 2),
      "%) have multiple authors"
    ),
    paste(
      "290 of 291 distinct author labels",
      "are associated with one publication"
    ),
    paste0(
      sum(institution_counts_social > 1),
      " documents (",
      round(
        mean(institution_counts_social > 1) * 100,
        2
      ),
      "%) involve multiple institutions"
    ),
    paste(
      nrow(institution_network),
      "institutions distributed across",
      nrow(institution_cluster_summary),
      "clusters"
    ),
    paste(
      "SRM Institute of Science and Technology",
      "and Yangzhou University share the highest",
      "institution network PageRank"
    ),
    paste(
      nrow(country_network),
      "countries distributed across",
      nrow(country_cluster_summary),
      "clusters"
    ),
    paste(
      "India and USA share the highest",
      "country network PageRank and betweenness"
    ),
    paste(
      nrow(country_edges),
      "international collaboration pairs;",
      "all have frequency one"
    )
  ),
  Interpretation = c(
    "Research is predominantly conducted in teams",
    "Limited recurrence of identified authors within the corpus",
    "Interinstitutional collaboration is less frequent than co-authorship",
    "Institutional collaboration is distributed across small groups",
    "These institutions occupy prominent positions in the selected network",
    "International collaboration forms small groups in the selected network",
    "India and USA occupy central positions in the observed country network",
    "No repeated country-pair collaboration is observed in the exported table"
  ),
  Research_Relevance = rep(
    "Research landscape",
    8
  ),
  Priority = c(
    "Medium",
    "Low",
    "Medium",
    "Low",
    "Low",
    "Low",
    "Low",
    "Medium"
  ),
  Limitation = c(
    "Co-authorship does not establish collaboration quality",
    "Residual author identity ambiguity may remain",
    "Institution normalization may contain residual ambiguity",
    "Network results depend on clustering and filtering parameters",
    "Centrality does not establish research quality or productivity",
    "Country extraction and network filtering may affect coverage",
    "Centrality applies only to the selected network",
    "Country metadata fields are absent from the stored corpus"
  )
)

cat("\n===== SOCIAL FINDINGS SYNTHESIS =====\n")

print(
  social_findings[
    , c("ID", "Dimension", "Finding", "Priority")
  ],
  row.names = FALSE
)

# ------------------------------------------------------------
# 14.5.13 - Export and validate social synthesis
# ------------------------------------------------------------

social_synthesis_exports <- list(
  Country_Network_Ranking =
    country_network_ranked,
  Institution_Network_Ranking =
    institution_network_ranked,
  Country_Cluster_Summary =
    country_cluster_summary,
  Institution_Cluster_Summary =
    institution_cluster_summary,
  Social_Network_Summary =
    social_network_summary,
  Social_Findings_Synthesis =
    social_findings
)

social_synthesis_paths <- file.path(
  synthesis_tables_dir,
  paste0(
    names(social_synthesis_exports),
    ".csv"
  )
)

for (i in seq_along(social_synthesis_exports)) {
  write.csv(
    social_synthesis_exports[[i]],
    social_synthesis_paths[i],
    row.names = FALSE,
    fileEncoding = "UTF-8"
  )
}

social_synthesis_rds <- file.path(
  synthesis_dir,
  "Social_Findings_Synthesis.rds"
)

saveRDS(
  list(
    Findings = social_findings,
    Network_Summary = social_network_summary,
    Collaboration_Indicators =
      social_collaboration_indicators,
    Metadata_Coverage =
      social_metadata_coverage,
    Country_Edges =
      country_edges,
    Country_Ranking =
      country_network_ranked,
    Institution_Ranking =
      institution_network_ranked,
    Country_Clusters =
      country_cluster_summary,
    Institution_Clusters =
      institution_cluster_summary
  ),
  social_synthesis_rds
)

all_social_synthesis_exports <- c(
  social_synthesis_paths,
  social_synthesis_rds
)

stopifnot(
  nrow(social_findings) == 8,
  anyDuplicated(social_findings$ID) == 0,
  nrow(country_network_ranked) == 8,
  nrow(institution_network_ranked) == 70,
  sum(
    country_cluster_summary$Number_Of_Nodes
  ) == 8,
  sum(
    institution_cluster_summary$Number_Of_Nodes
  ) == 70,
  all(file.exists(all_social_synthesis_exports)),
  all(
    file.info(all_social_synthesis_exports)$size > 0
  )
)

cat("\n===== SOCIAL SYNTHESIS VALIDATION =====\n")

cat("Country network nodes:",
    nrow(country_network_ranked), "\n")

cat("Country clusters:",
    nrow(country_cluster_summary), "\n")

cat("Institution network nodes:",
    nrow(institution_network_ranked), "\n")

cat("Institution clusters:",
    nrow(institution_cluster_summary), "\n")

cat("International collaboration pairs:",
    nrow(country_edges), "\n")

cat("Repeated collaboration pairs:",
    sum(country_edges$Frequency > 1), "\n")

cat("Social findings:",
    nrow(social_findings), "\n")

cat("Medium-priority findings:",
    sum(social_findings$Priority == "Medium"), "\n")

cat("Low-priority findings:",
    sum(social_findings$Priority == "Low"), "\n")

cat("Exported files:",
    length(all_social_synthesis_exports), "\n")

cat("Social synthesis completed successfully.\n")

# ============================================================
# 14.6 - Integrated Findings Synthesis
# ============================================================

# ------------------------------------------------------------
# 14.6.1 - Harmonize findings structure
# ------------------------------------------------------------

findings_list <- list(
  Quantitative = quantitative_findings,
  Conceptual = conceptual_findings,
  Intellectual = intellectual_findings,
  Social = social_findings
)

required_findings_columns <- c(
  "ID",
  "Dimension",
  "Finding",
  "Interpretation",
  "Research_Relevance",
  "Priority",
  "Limitation"
)

harmonize_findings <- function(data, analysis_name) {
  if ("Analysis" %in% names(data) &&
      !("Dimension" %in% names(data))) {
    names(data)[names(data) == "Analysis"] <-
      "Dimension"
  }
  stopifnot(
    all(required_findings_columns %in% names(data))
  )
  data <- data[, required_findings_columns]
  data$Analysis_Type <- analysis_name
  data <- data[, c(
    "ID",
    "Analysis_Type",
    "Dimension",
    "Finding",
    "Interpretation",
    "Research_Relevance",
    "Priority",
    "Limitation"
  )]
  return(data)
}

harmonized_findings <- lapply(
  names(findings_list),
  function(name) {
    harmonize_findings(
      findings_list[[name]],
      name
    )
  }
)

names(harmonized_findings) <- names(findings_list)

# ------------------------------------------------------------
# 14.6.2 - Combine bibliometric findings
# ------------------------------------------------------------

integrated_findings <- do.call(
  rbind,
  harmonized_findings
)

rownames(integrated_findings) <- NULL

priority_levels <- c(
  "High",
  "Medium",
  "Low"
)

stopifnot(
  nrow(integrated_findings) == 34,
  anyDuplicated(integrated_findings$ID) == 0,
  all(
    integrated_findings$Priority %in%
      priority_levels
  ),
  !anyNA(integrated_findings)
)

integrated_findings$Priority_Order <- match(
  integrated_findings$Priority,
  priority_levels
)

integrated_findings <- integrated_findings[
  order(
    integrated_findings$Priority_Order,
    integrated_findings$ID
  ),
]

integrated_findings$Priority_Order <- NULL

rownames(integrated_findings) <- NULL

cat("\n===== INTEGRATED FINDINGS =====\n")

print(
  integrated_findings[, c(
    "ID",
    "Analysis_Type",
    "Dimension",
    "Finding",
    "Priority"
  )],
  row.names = FALSE
)

# ------------------------------------------------------------
# 14.6.3 - Summarize findings by analysis and priority
# ------------------------------------------------------------

integrated_priority_summary <- as.data.frame.matrix(
  table(
    factor(
      integrated_findings$Analysis_Type,
      levels = names(findings_list)
    ),
    factor(
      integrated_findings$Priority,
      levels = priority_levels
    )
  )
)

integrated_priority_summary$Analysis <-
  rownames(integrated_priority_summary)

integrated_priority_summary$Total <- rowSums(
  integrated_priority_summary[, priority_levels]
)

integrated_priority_summary <-
  integrated_priority_summary[, c(
    "Analysis",
    "High",
    "Medium",
    "Low",
    "Total"
  )]

rownames(integrated_priority_summary) <- NULL

cat("\n===== FINDINGS BY ANALYSIS AND PRIORITY =====\n")

print(
  integrated_priority_summary,
  row.names = FALSE
)

priority_distribution <- data.frame(
  Priority = priority_levels,
  Findings = as.integer(
    table(
      factor(
        integrated_findings$Priority,
        levels = priority_levels
      )
    )
  )
)

priority_distribution$Percentage <- round(
  priority_distribution$Findings /
    nrow(integrated_findings) * 100,
  2
)

cat("\n===== PRIORITY DISTRIBUTION =====\n")

print(
  priority_distribution,
  row.names = FALSE
)

# ------------------------------------------------------------
# 14.6.4 - Research question relevance
# ------------------------------------------------------------

integrated_findings$Relevant_To_RQ1 <- grepl(
  "\\bRQ1\\b",
  integrated_findings$Research_Relevance
)

integrated_findings$Relevant_To_RQ2 <- grepl(
  "\\bRQ2\\b",
  integrated_findings$Research_Relevance
)

rq1_findings <- integrated_findings[
  integrated_findings$Relevant_To_RQ1,
]

rq2_findings <- integrated_findings[
  integrated_findings$Relevant_To_RQ2,
]

high_priority_findings <- integrated_findings[
  integrated_findings$Priority == "High",
]

research_question_coverage <- data.frame(
  Research_Question = c("RQ1", "RQ2"),
  Relevant_Findings = c(
    nrow(rq1_findings),
    nrow(rq2_findings)
  ),
  High_Priority_Findings = c(
    sum(rq1_findings$Priority == "High"),
    sum(rq2_findings$Priority == "High")
  )
)

cat("\n===== RESEARCH QUESTION COVERAGE =====\n")

print(
  research_question_coverage,
  row.names = FALSE
)

cat("\n===== RQ1 FINDINGS =====\n")

print(
  rq1_findings[, c(
    "ID",
    "Analysis_Type",
    "Finding",
    "Priority"
  )],
  row.names = FALSE
)

cat("\n===== RQ2 FINDINGS =====\n")

print(
  rq2_findings[, c(
    "ID",
    "Analysis_Type",
    "Finding",
    "Priority"
  )],
  row.names = FALSE
)

cat("\n===== HIGH-PRIORITY FINDINGS =====\n")

print(
  high_priority_findings[, c(
    "ID",
    "Analysis_Type",
    "Finding"
  )],
  row.names = FALSE
)

# ------------------------------------------------------------
# 14.6.5 - Integrate methodological limitations
# ------------------------------------------------------------

integrated_limitations <- integrated_findings[, c(
  "ID",
  "Analysis_Type",
  "Dimension",
  "Limitation"
)]

integrated_limitations <- integrated_limitations[
  order(
    integrated_limitations$Analysis_Type,
    integrated_limitations$ID
  ),
]

rownames(integrated_limitations) <- NULL

research_evidence_summary <- data.frame(
  Research_Question = c(
    "RQ1",
    "RQ2"
  ),
  Available_Bibliometric_Evidence = c(
    paste(
      "Algorithm keyword frequencies,",
      "keyword co-occurrence, thematic structure,",
      "thematic evolution and candidate publications"
    ),
    paste(
      "Feature-related themes and potentially",
      "relevant publications identified through",
      "bibliometric analysis"
    )
  ),
  Additional_Evidence_Required = c(
    paste(
      "Full-text extraction of regression methods,",
      "datasets, preprocessing, evaluation protocols",
      "and MAE, RMSE and R-squared results"
    ),
    paste(
      "Full-text extraction of vehicle characteristics,",
      "feature importance, regression coefficients",
      "and other feature relevance assessments"
    )
  ),
  Evidence_Status = c(
    "Preliminary bibliometric evidence",
    "Preliminary bibliometric evidence"
  )
)

cat("\n===== RESEARCH EVIDENCE SUMMARY =====\n")

print(
  research_evidence_summary,
  row.names = FALSE
)

cat("\n===== INTEGRATED LIMITATIONS =====\n")

print(
  integrated_limitations,
  row.names = FALSE
)

# ------------------------------------------------------------
# 14.6.6 - Export and validate integrated synthesis
# ------------------------------------------------------------

integrated_exports <- list(
  Integrated_Findings =
    integrated_findings,
  Integrated_Priority_Summary =
    integrated_priority_summary,
  Integrated_Priority_Distribution =
    priority_distribution,
  High_Priority_Findings =
    high_priority_findings,
  RQ1_Relevant_Findings =
    rq1_findings,
  RQ2_Relevant_Findings =
    rq2_findings,
  Research_Question_Coverage =
    research_question_coverage,
  Research_Evidence_Summary =
    research_evidence_summary
)

integrated_export_paths <- file.path(
  synthesis_tables_dir,
  paste0(
    names(integrated_exports),
    ".csv"
  )
)

for (i in seq_along(integrated_exports)) {
  write.csv(
    integrated_exports[[i]],
    integrated_export_paths[i],
    row.names = FALSE,
    fileEncoding = "UTF-8"
  )
}

limitations_path <- file.path(
  synthesis_documentation_dir,
  "Integrated_Methodological_Limitations.csv"
)

write.csv(
  integrated_limitations,
  limitations_path,
  row.names = FALSE,
  fileEncoding = "UTF-8"
)

integrated_synthesis_rds <- file.path(
  synthesis_dir,
  "Integrated_Findings_Synthesis.rds"
)

saveRDS(
  list(
    Findings = integrated_findings,
    Priority_Summary =
      integrated_priority_summary,
    Priority_Distribution =
      priority_distribution,
    High_Priority_Findings =
      high_priority_findings,
    RQ1_Findings =
      rq1_findings,
    RQ2_Findings =
      rq2_findings,
    Research_Question_Coverage =
      research_question_coverage,
    Research_Evidence =
      research_evidence_summary,
    Limitations =
      integrated_limitations
  ),
  integrated_synthesis_rds
)

all_integrated_exports <- c(
  integrated_export_paths,
  limitations_path,
  integrated_synthesis_rds
)

stopifnot(
  nrow(integrated_findings) == 34,
  nrow(high_priority_findings) == 17,
  sum(integrated_priority_summary$Total) == 34,
  sum(priority_distribution$Findings) == 34,
  nrow(integrated_limitations) == 34,
  all(file.exists(all_integrated_exports)),
  all(
    file.info(all_integrated_exports)$size > 0
  )
)

cat("\n===== INTEGRATED SYNTHESIS VALIDATION =====\n")

cat("Analysis dimensions:",
    length(findings_list), "\n")

cat("Quantitative findings:",
    nrow(quantitative_findings), "\n")

cat("Conceptual findings:",
    nrow(conceptual_findings), "\n")

cat("Intellectual findings:",
    nrow(intellectual_findings), "\n")

cat("Social findings:",
    nrow(social_findings), "\n")

cat("Total integrated findings:",
    nrow(integrated_findings), "\n")

cat("High-priority findings:",
    nrow(high_priority_findings), "\n")

cat("Medium-priority findings:",
    sum(integrated_findings$Priority == "Medium"),
    "\n")

cat("Low-priority findings:",
    sum(integrated_findings$Priority == "Low"),
    "\n")

cat("RQ1 relevant findings:",
    nrow(rq1_findings), "\n")

cat("RQ2 relevant findings:",
    nrow(rq2_findings), "\n")

cat("Documented limitations:",
    nrow(integrated_limitations), "\n")

cat("Exported files:",
    length(all_integrated_exports), "\n")

cat("Integrated synthesis completed successfully.\n")

# ============================================================
# 14.7 - Relevant Figure Selection
# ============================================================

# ------------------------------------------------------------
# 14.7.1 - Build available figure inventory
# ------------------------------------------------------------

available_figures <- do.call(
  rbind,
  lapply(names(analysis_dirs), function(section) {
    paths <- list.files(
      analysis_dirs[[section]],
      recursive = TRUE,
      full.names = TRUE
    )
    paths <- paths[
      tolower(tools::file_ext(paths)) %in%
        c("pdf", "png", "jpg", "jpeg", "svg")
    ]
    paths <- paths[
      file.info(paths)$size > 0
    ]
    data.frame(
      Analysis = section,
      File = basename(paths),
      Figure_Name = tools::file_path_sans_ext(
        basename(paths)
      ),
      Path = paths,
      Format = tolower(tools::file_ext(paths)),
      Size_Bytes = file.info(paths)$size,
      stringsAsFactors = FALSE
    )
  })
)

rownames(available_figures) <- NULL

cat("\n===== AVAILABLE FIGURES =====\n")

print(
  available_figures[, c(
    "Analysis",
    "File",
    "Size_Bytes"
  )],
  row.names = FALSE
)

# ------------------------------------------------------------
# 14.7.2 - Define figure selection criteria
# ------------------------------------------------------------

figure_selection_criteria <- data.frame(
  Criterion = c(
    "Research relevance",
    "Information value",
    "Interpretability",
    "Redundancy",
    "Methodological reliability",
    "Publication suitability"
  ),
  Description = c(
    "Relationship with research questions and objectives",
    "Ability to communicate meaningful bibliometric findings",
    "Clarity of the represented relationships and patterns",
    "Limited duplication of information presented elsewhere",
    "Consistency with available metadata and analysis limitations",
    "Potential suitability for an IEEE conference paper"
  )
)

print(
  figure_selection_criteria,
  row.names = FALSE
)

# ------------------------------------------------------------
# 14.7.3 - Define relevant figures
# ------------------------------------------------------------

figure_selection <- data.frame(
  ID = sprintf("FIG%02d", 1:13),
  Analysis = c(
    rep("Quantitative", 3),
    rep("Conceptual", 3),
    "Quantitative",
    "Intellectual",
    rep("Quantitative", 2),
    rep("Conceptual", 2),
    "Social"
  ),
  Figure_Name = c(
    "Annual_Scientific_Production",
    "Most_Frequent_Author_Keywords",
    "Algorithm_Evolution_Heatmap",
    "Cooccurrence_D_30Nodes_Walktrap",
    "ThematicMap_D_100Words_Walktrap",
    "ThematicEvolution_C_3Slices_2022_2023_Louvain",
    "Most_Globally_Cited_Documents",
    "Cocitation_D_30Nodes_Louvain_Network",
    "Relative_Algorithm_Frequency",
    "Trend_Topics",
    "Cooccurrence_D_30Nodes_Walktrap_Density",
    "Factorial_E_MDS_30Terms_3Clusters_Map",
    "Countries_Collaboration_World_Map"
  ),
  Proposed_Title = c(
    "Annual scientific production",
    "Most frequent author keywords",
    "Temporal distribution of regression-related keywords",
    "Author keyword co-occurrence network",
    "Thematic structure of used car price prediction research",
    "Thematic evolution across three periods",
    "Most globally cited documents",
    "Document co-citation network",
    "Relative frequency of regression-related keywords",
    "Temporal distribution of selected research topics",
    "Author keyword co-occurrence density",
    "Conceptual structure based on multidimensional scaling",
    "International research collaboration"
  ),
  Priority = c(
    rep("Primary", 8),
    rep("Complementary", 5)
  ),
  Research_Relevance = c(
    "Background",
    "RQ1",
    "RQ1",
    "RQ1",
    "RQ1; RQ2",
    "RQ1",
    "Source selection",
    "Source selection",
    "RQ1",
    "RQ1",
    "RQ1",
    "RQ1; RQ2",
    "Research landscape"
  ),
  Selection_Reason = c(
    paste(
      "Shows publication growth and the concentration",
      "of documents in recent years"
    ),
    paste(
      "Identifies prominent algorithms and supports",
      "the selected research direction"
    ),
    paste(
      "Provides a compact comparison of algorithm-related",
      "keyword frequencies across publication years"
    ),
    paste(
      "Reveals conceptual relationships and the position",
      "of regression algorithms within the research field"
    ),
    paste(
      "Identifies thematic groups according to",
      "centrality and density"
    ),
    paste(
      "Illustrates thematic continuity and changes",
      "between the selected publication periods"
    ),
    paste(
      "Identifies highly cited publications that",
      "may be relevant for subsequent documentation"
    ),
    paste(
      "Provides evidence about the intellectual",
      "structure and shared cited references"
    ),
    paste(
      "Complements absolute frequencies by accounting",
      "for annual author keyword coverage"
    ),
    paste(
      "Summarizes the temporal distribution",
      "of selected research topics"
    ),
    paste(
      "Provides complementary visualization",
      "of dominant conceptual areas"
    ),
    paste(
      "Provides an alternative exploratory",
      "representation of keyword relationships"
    ),
    paste(
      "Summarizes the geographical dimension",
      "of international research collaboration"
    )
  ),
  Limitation = c(
    "Publication trends are specific to the selected corpus",
    "Keyword frequency does not establish algorithm performance",
    "Keyword presence does not establish actual algorithm use",
    "Network structure depends on filtering and clustering settings",
    "Theme positions depend on the selected analytical configuration",
    "Unequal time slices and small publication counts affect interpretation",
    "Citation coverage differs between Scopus and IEEE Xplore",
    "Missing cited references and reference variants affect the network",
    "Small annual denominators may produce unstable percentages",
    "Topic appearance refers to the corpus rather than the entire field",
    "Partially redundant with the co-occurrence network",
    "Exploratory projection with imbalanced clusters",
    "Sparse international collaboration and affiliation metadata limitations"
  ),
  stringsAsFactors = FALSE
)

stopifnot(
  nrow(figure_selection) == 13,
  anyDuplicated(figure_selection$ID) == 0,
  sum(figure_selection$Priority == "Primary") == 8,
  sum(figure_selection$Priority == "Complementary") == 5
)

# ------------------------------------------------------------
# 14.7.4 - Match selected figures to available files
# ------------------------------------------------------------

preferred_formats <- c(
  "pdf",
  "png",
  "svg",
  "jpg",
  "jpeg"
)

figure_selection$Original_Path <- NA_character_
figure_selection$Selected_Format <- NA_character_
figure_selection$Available <- FALSE

for (i in seq_len(nrow(figure_selection))) {
  candidates <- available_figures[
    available_figures$Analysis ==
      figure_selection$Analysis[i] &
    available_figures$Figure_Name ==
      figure_selection$Figure_Name[i],
  ]
  if (nrow(candidates) > 0) {
    candidates$Format_Priority <- match(
      candidates$Format,
      preferred_formats
    )
    candidates <- candidates[
      order(candidates$Format_Priority),
    ]
    figure_selection$Original_Path[i] <-
      candidates$Path[1]
    figure_selection$Selected_Format[i] <-
      candidates$Format[1]
    figure_selection$Available[i] <- TRUE
  }
}

missing_figures <- figure_selection[
  !figure_selection$Available,
]

cat("\n===== FIGURE MATCHING =====\n")

print(
  figure_selection[, c(
    "ID",
    "Figure_Name",
    "Priority",
    "Selected_Format",
    "Available"
  )],
  row.names = FALSE
)

if (nrow(missing_figures) > 0) {
  cat("\n===== MISSING FIGURES =====\n")
  print(
    missing_figures[, c(
      "ID",
      "Analysis",
      "Figure_Name"
    )],
    row.names = FALSE
  )
  stop(
    "Some selected figures could not be matched."
  )
}

# ------------------------------------------------------------
# 14.7.5 - Create selected figure directories
# ------------------------------------------------------------

primary_figures_dir <- file.path(
  synthesis_figures_dir,
  "Primary"
)

complementary_figures_dir <- file.path(
  synthesis_figures_dir,
  "Complementary"
)

dir.create(
  primary_figures_dir,
  recursive = TRUE,
  showWarnings = FALSE
)

dir.create(
  complementary_figures_dir,
  recursive = TRUE,
  showWarnings = FALSE
)

# ------------------------------------------------------------
# 14.7.6 - Copy selected figures
# ------------------------------------------------------------

figure_selection$Selected_Path <- NA_character_
figure_selection$Copy_Success <- FALSE

for (i in seq_len(nrow(figure_selection))) {
  destination_dir <- if (
    figure_selection$Priority[i] == "Primary"
  ) {
    primary_figures_dir
  } else {
    complementary_figures_dir
  }
  destination_name <- paste0(
    figure_selection$ID[i],
    "_",
    figure_selection$Figure_Name[i],
    ".",
    figure_selection$Selected_Format[i]
  )
  destination_path <- file.path(
    destination_dir,
    destination_name
  )
  figure_selection$Copy_Success[i] <- file.copy(
    from = figure_selection$Original_Path[i],
    to = destination_path,
    overwrite = TRUE
  )
  figure_selection$Selected_Path[i] <-
    destination_path
}

stopifnot(
  all(figure_selection$Copy_Success),
  all(file.exists(
    figure_selection$Selected_Path
  )),
  all(file.info(
    figure_selection$Selected_Path
  )$size > 0)
)

# ------------------------------------------------------------
# 14.7.7 - Verify copied figure integrity
# ------------------------------------------------------------

original_hashes <- unname(
  tools::md5sum(
    figure_selection$Original_Path
  )
)

selected_hashes <- unname(
  tools::md5sum(
    figure_selection$Selected_Path
  )
)

figure_selection$Integrity_Verified <-
  original_hashes == selected_hashes

figure_selection$Size_KB <- round(
  file.info(
    figure_selection$Selected_Path
  )$size / 1024,
  2
)

figure_selection$Visual_Review <-
  "Pending final IEEE layout review"

stopifnot(
  all(figure_selection$Integrity_Verified)
)

cat("\n===== SELECTED FIGURE INTEGRITY =====\n")

print(
  figure_selection[, c(
    "ID",
    "Figure_Name",
    "Priority",
    "Size_KB",
    "Integrity_Verified"
  )],
  row.names = FALSE
)

# ------------------------------------------------------------
# 14.7.8 - Summarize selected figures
# ------------------------------------------------------------

figure_selection_summary <- as.data.frame.matrix(
  table(
    factor(
      figure_selection$Analysis,
      levels = names(analysis_dirs)
    ),
    factor(
      figure_selection$Priority,
      levels = c("Primary", "Complementary")
    )
  )
)

figure_selection_summary$Analysis <-
  rownames(figure_selection_summary)

figure_selection_summary$Total <- rowSums(
  figure_selection_summary[, c(
    "Primary",
    "Complementary"
  )]
)

figure_selection_summary <-
  figure_selection_summary[, c(
    "Analysis",
    "Primary",
    "Complementary",
    "Total"
  )]

rownames(figure_selection_summary) <- NULL

primary_figures <- figure_selection[
  figure_selection$Priority == "Primary",
]

complementary_figures <- figure_selection[
  figure_selection$Priority == "Complementary",
]

cat("\n===== FIGURE SELECTION SUMMARY =====\n")

print(
  figure_selection_summary,
  row.names = FALSE
)

cat("\n===== PRIMARY FIGURES =====\n")

print(
  primary_figures[, c(
    "ID",
    "Proposed_Title",
    "Research_Relevance"
  )],
  row.names = FALSE
)

cat("\n===== COMPLEMENTARY FIGURES =====\n")

print(
  complementary_figures[, c(
    "ID",
    "Proposed_Title",
    "Research_Relevance"
  )],
  row.names = FALSE
)

# ------------------------------------------------------------
# 14.7.9 - Export figure selection documentation
# ------------------------------------------------------------

figure_exports <- list(
  Selected_Figure_Registry =
    figure_selection,
  Figure_Selection_Summary =
    figure_selection_summary,
  Primary_Figures =
    primary_figures,
  Complementary_Figures =
    complementary_figures
)

figure_export_paths <- file.path(
  synthesis_tables_dir,
  paste0(
    names(figure_exports),
    ".csv"
  )
)

for (i in seq_along(figure_exports)) {
  write.csv(
    figure_exports[[i]],
    figure_export_paths[i],
    row.names = FALSE,
    fileEncoding = "UTF-8"
  )
}

criteria_path <- file.path(
  synthesis_documentation_dir,
  "Figure_Selection_Criteria.csv"
)

write.csv(
  figure_selection_criteria,
  criteria_path,
  row.names = FALSE
)

inventory_path <- file.path(
  synthesis_documentation_dir,
  "Available_Figure_Inventory.csv"
)

write.csv(
  available_figures,
  inventory_path,
  row.names = FALSE
)

figure_selection_rds <- file.path(
  synthesis_dir,
  "Relevant_Figure_Selection.rds"
)

saveRDS(
  list(
    Available_Figures = available_figures,
    Criteria = figure_selection_criteria,
    Selected_Figures = figure_selection,
    Summary = figure_selection_summary,
    Primary_Figures = primary_figures,
    Complementary_Figures = complementary_figures
  ),
  figure_selection_rds
)

all_figure_selection_exports <- c(
  figure_export_paths,
  criteria_path,
  inventory_path,
  figure_selection_rds,
  figure_selection$Selected_Path
)

# ------------------------------------------------------------
# 14.7.10 - Final validation
# ------------------------------------------------------------

stopifnot(
  nrow(figure_selection) == 13,
  nrow(primary_figures) == 8,
  nrow(complementary_figures) == 5,
  sum(figure_selection_summary$Total) == 13,
  nrow(missing_figures) == 0,
  all(figure_selection$Copy_Success),
  all(figure_selection$Integrity_Verified),
  all(file.exists(
    all_figure_selection_exports
  )),
  all(file.info(
    all_figure_selection_exports
  )$size > 0)
)

cat("\n===== FIGURE SELECTION VALIDATION =====\n")

cat("Available figure files:",
    nrow(available_figures), "\n")

cat("Selection criteria:",
    nrow(figure_selection_criteria), "\n")

cat("Selected figures:",
    nrow(figure_selection), "\n")

cat("Primary figures:",
    nrow(primary_figures), "\n")

cat("Complementary figures:",
    nrow(complementary_figures), "\n")

cat("Missing figures:",
    nrow(missing_figures), "\n")

cat("PDF figures:",
    sum(figure_selection$Selected_Format == "pdf"),
    "\n")

cat("PNG figures:",
    sum(figure_selection$Selected_Format == "png"),
    "\n")

cat("Verified figure copies:",
    sum(figure_selection$Integrity_Verified),
    "\n")

cat("Total exported files:",
    length(all_figure_selection_exports),
    "\n")

cat("Relevant figure selection completed successfully.\n")

# ============================================================
# 14.8 - Relevant Source Selection
# ============================================================

# ------------------------------------------------------------
# 14.8.1 - Initialize source selection
# ------------------------------------------------------------

stopifnot(
  nrow(M) == 73,
  anyDuplicated(M$UT) == 0,
  all(!is.na(M$TI)),
  all(!is.na(M$AB))
)

dir.create(
  source_selection_dir,
  recursive = TRUE,
  showWarnings = FALSE
)

source_candidates <- data.frame(
  Document_ID = M$UT,
  Reference = M$SR,
  Title = M$TI,
  Authors = M$AU,
  Year = as.integer(M$PY),
  Source = M$SO,
  Database = M$DB,
  DOI = M$DI,
  Document_Type = M$DT,
  Abstract = M$AB,
  Author_Keywords = M$DE,
  Total_Citations = as.numeric(M$TC),
  stringsAsFactors = FALSE
)

source_candidates$Citation_Available <-
  !is.na(source_candidates$Total_Citations)

analysis_year <- 2026

source_candidates$Publication_Age <-
  analysis_year - source_candidates$Year + 1

source_candidates$Citations_Per_Year <- round(
  source_candidates$Total_Citations /
    source_candidates$Publication_Age,
  2
)

cat("\n===== SOURCE SELECTION CORPUS =====\n")

cat("Candidate documents:",
    nrow(source_candidates), "\n")

print(table(source_candidates$Database))

# ------------------------------------------------------------
# 14.8.2 - Define relevance patterns
# ------------------------------------------------------------

relevance_patterns <- list(
  Linear_Regression = paste0(
    "\\b(linear regression|",
    "multiple linear regression|",
    "multi[- ]?linear regression|",
    "ordinary least squares|mlr)\\b"
  ),
  Random_Forest = paste0(
    "\\b(random[- ]?forests?|",
    "random forest regression|",
    "random forest regressor)\\b"
  ),
  Gradient_Boosting = paste0(
    "\\b(gradient[- ]?boosting|",
    "gradient[- ]?boosted|",
    "extreme gradient boosting|",
    "xgboost|xg boost|xgb|",
    "lightgbm|light gbm|",
    "gbrt|catboost)\\b"
  ),
  Vehicle_Age_Year = paste0(
    "\\b(vehicle age|car age|",
    "manufacturing year|",
    "manufacture year|",
    "model year|registration year|",
    "year of manufacture|",
    "year of production|",
    "production year)\\b"
  ),
  Mileage = paste0(
    "\\b(mileage|odometer|",
    "kilometers driven|kilometres driven|",
    "distance traveled|distance travelled|",
    "distance driven|miles driven|",
    "km driven)\\b"
  ),
  Manufacturer_Model = paste0(
    "\\b(manufacturer|brand|",
    "car make|vehicle make|",
    "car model|vehicle model)\\b"
  ),
  Fuel_Type = paste0(
    "\\b(fuel type|fuel economy|",
    "fuel consumption|diesel|petrol|",
    "gasoline|hybrid)\\b"
  ),
  Transmission = paste0(
    "\\b(transmission|gearbox|",
    "automatic transmission|",
    "manual transmission)\\b"
  ),
  Engine_Characteristics = paste0(
    "\\b(engine size|engine capacity|",
    "engine displacement|engine power|",
    "horsepower|maximum power|",
    "max power|torque)\\b"
  ),
  Vehicle_Condition = paste0(
    "\\b(vehicle condition|car condition|",
    "accident history|maintenance history|",
    "service history|ownership history|",
    "number of owners|previous owners)\\b"
  ),
  Feature_Importance = paste0(
    "\\b(feature importance|",
    "variable importance|",
    "feature contribution|",
    "feature impact|",
    "feature influence|",
    "shap|shapley|",
    "permutation importance|",
    "feature significance|",
    "predictor importance)\\b"
  ),
  Feature_Selection = paste0(
    "\\b(feature selection|",
    "variable selection|",
    "feature engineering|",
    "feature extraction|",
    "feature analysis)\\b"
  ),
  MAE = paste0(
    "\\b(mae|mean absolute error)\\b"
  ),
  RMSE = paste0(
    "\\b(rmse|root mean squared error|",
    "root mean square error)\\b"
  ),
  R2 = paste0(
    "\\b(r2|r\\s*\\^\\s*2|",
    "r²|r-squared|r squared|",
    "coefficient of determination)\\b"
  ),
  Model_Comparison = paste0(
    "\\b(comparative analysis|",
    "comparative study|",
    "comparative evaluation|",
    "performance comparison|",
    "model comparison|",
    "algorithm comparison|",
    "compared|comparison|",
    "benchmarking|outperformed)\\b"
  )
)

relevance_pattern_dictionary <- data.frame(
  Criterion = names(relevance_patterns),
  Pattern = unlist(
    relevance_patterns,
    use.names = FALSE
  ),
  stringsAsFactors = FALSE
)

# ------------------------------------------------------------
# 14.8.3 - Prepare searchable document metadata
# ------------------------------------------------------------

replace_missing_text <- function(x) {
  x <- as.character(x)
  x[is.na(x)] <- ""
  return(x)
}

searchable_text <- paste(
  replace_missing_text(source_candidates$Title),
  replace_missing_text(source_candidates$Abstract),
  replace_missing_text(source_candidates$Author_Keywords),
  sep = " "
)

searchable_text <- tolower(searchable_text)

searchable_text <- gsub(
  "[\u2010\u2011\u2012\u2013\u2014]",
  "-",
  searchable_text
)

searchable_text <- gsub(
  "[[:space:]]+",
  " ",
  searchable_text
)

# ------------------------------------------------------------
# 14.8.4 - Detect relevance indicators
# ------------------------------------------------------------

relevance_matrix <- sapply(
  relevance_patterns,
  function(pattern) {
    grepl(
      pattern,
      searchable_text,
      perl = TRUE,
      ignore.case = TRUE
    )
  }
)

relevance_matrix <- as.data.frame(
  relevance_matrix
)

source_relevance <- cbind(
  source_candidates,
  relevance_matrix
)

stopifnot(
  nrow(source_relevance) == 73,
  !anyNA(relevance_matrix)
)

# ------------------------------------------------------------
# 14.8.5 - Aggregate algorithm relevance
# ------------------------------------------------------------

algorithm_columns <- c(
  "Linear_Regression",
  "Random_Forest",
  "Gradient_Boosting"
)

source_relevance$Algorithm_Family_Count <- rowSums(
  source_relevance[, algorithm_columns]
)

source_relevance$Target_Algorithm_Mentioned <-
  source_relevance$Algorithm_Family_Count >= 1

source_relevance$Multiple_Target_Families <-
  source_relevance$Algorithm_Family_Count >= 2

source_relevance$All_Target_Families <-
  source_relevance$Algorithm_Family_Count == 3

source_relevance$Potential_Comparative_Study <-
  source_relevance$Multiple_Target_Families &
  source_relevance$Model_Comparison

# ------------------------------------------------------------
# 14.8.6 - Aggregate feature relevance
# ------------------------------------------------------------

vehicle_feature_columns <- c(
  "Vehicle_Age_Year",
  "Mileage",
  "Manufacturer_Model",
  "Fuel_Type",
  "Transmission",
  "Engine_Characteristics",
  "Vehicle_Condition"
)

source_relevance$Vehicle_Feature_Group_Count <-
  rowSums(
    source_relevance[, vehicle_feature_columns]
  )

source_relevance$Vehicle_Features_Mentioned <-
  source_relevance$Vehicle_Feature_Group_Count >= 1

source_relevance$Potential_Feature_Analysis <-
  source_relevance$Feature_Importance |
  source_relevance$Feature_Selection

# ------------------------------------------------------------
# 14.8.7 - Aggregate evaluation relevance
# ------------------------------------------------------------

evaluation_columns <- c(
  "MAE",
  "RMSE",
  "R2"
)

source_relevance$Evaluation_Metric_Count <- rowSums(
  source_relevance[, evaluation_columns]
)

source_relevance$Target_Metric_Mentioned <-
  source_relevance$Evaluation_Metric_Count >= 1

source_relevance$All_Target_Metrics <-
  source_relevance$Evaluation_Metric_Count == 3

# ------------------------------------------------------------
# 14.8.8 - Summarize relevance indicators
# ------------------------------------------------------------

relevance_summary <- data.frame(
  Criterion = names(relevance_matrix),
  Documents = as.integer(
    colSums(relevance_matrix)
  ),
  stringsAsFactors = FALSE
)

relevance_summary$Percentage <- round(
  relevance_summary$Documents /
    nrow(source_relevance) * 100,
  2
)

cat("\n===== DOCUMENT RELEVANCE SUMMARY =====\n")

print(
  relevance_summary,
  row.names = FALSE
)

algorithm_coverage <- data.frame(
  Indicator = c(
    "No target algorithm family mentioned",
    "Exactly one target algorithm family",
    "Exactly two target algorithm families",
    "All three target algorithm families",
    "At least one target algorithm family",
    "Potential comparative studies"
  ),
  Documents = c(
    sum(source_relevance$Algorithm_Family_Count == 0),
    sum(source_relevance$Algorithm_Family_Count == 1),
    sum(source_relevance$Algorithm_Family_Count == 2),
    sum(source_relevance$Algorithm_Family_Count == 3),
    sum(source_relevance$Target_Algorithm_Mentioned),
    sum(source_relevance$Potential_Comparative_Study)
  )
)

algorithm_coverage$Percentage <- round(
  algorithm_coverage$Documents /
    nrow(source_relevance) * 100,
  2
)

cat("\n===== ALGORITHM COVERAGE =====\n")

print(
  algorithm_coverage,
  row.names = FALSE
)

feature_coverage <- data.frame(
  Indicator = c(
    "Vehicle characteristics mentioned",
    "Feature importance mentioned",
    "Feature selection or engineering mentioned",
    "Potential feature analysis"
  ),
  Documents = c(
    sum(source_relevance$Vehicle_Features_Mentioned),
    sum(source_relevance$Feature_Importance),
    sum(source_relevance$Feature_Selection),
    sum(source_relevance$Potential_Feature_Analysis)
  )
)

feature_coverage$Percentage <- round(
  feature_coverage$Documents /
    nrow(source_relevance) * 100,
  2
)

cat("\n===== VEHICLE FEATURE COVERAGE =====\n")

print(
  feature_coverage,
  row.names = FALSE
)

evaluation_coverage <- data.frame(
  Indicator = c(
    "MAE mentioned",
    "RMSE mentioned",
    "R2 mentioned",
    "At least one target metric",
    "All three target metrics"
  ),
  Documents = c(
    sum(source_relevance$MAE),
    sum(source_relevance$RMSE),
    sum(source_relevance$R2),
    sum(source_relevance$Target_Metric_Mentioned),
    sum(source_relevance$All_Target_Metrics)
  )
)

evaluation_coverage$Percentage <- round(
  evaluation_coverage$Documents /
    nrow(source_relevance) * 100,
  2
)

cat("\n===== EVALUATION METRIC COVERAGE =====\n")

print(
  evaluation_coverage,
  row.names = FALSE
)

# ------------------------------------------------------------
# 14.8.9 - Identify preliminary candidate groups
# ------------------------------------------------------------

comparative_candidates <- source_relevance[
  source_relevance$Potential_Comparative_Study,
]

feature_candidates <- source_relevance[
  source_relevance$Potential_Feature_Analysis,
]

all_algorithm_candidates <- source_relevance[
  source_relevance$All_Target_Families,
]

comparative_candidates <- comparative_candidates[
  order(
    -comparative_candidates$Algorithm_Family_Count,
    -comparative_candidates$Evaluation_Metric_Count,
    -comparative_candidates$Total_Citations,
    na.last = TRUE
  ),
]

feature_candidates <- feature_candidates[
  order(
    -as.integer(feature_candidates$Feature_Importance),
    -feature_candidates$Vehicle_Feature_Group_Count,
    -feature_candidates$Total_Citations,
    na.last = TRUE
  ),
]

cat("\n===== POTENTIAL COMPARATIVE STUDIES =====\n")

print(
  comparative_candidates[, c(
    "Title",
    "Year",
    "Algorithm_Family_Count",
    "Evaluation_Metric_Count",
    "Total_Citations"
  )],
  row.names = FALSE
)

cat("\n===== POTENTIAL FEATURE ANALYSIS STUDIES =====\n")

print(
  feature_candidates[, c(
    "Title",
    "Year",
    "Feature_Importance",
    "Feature_Selection",
    "Vehicle_Feature_Group_Count",
    "Total_Citations"
  )],
  row.names = FALSE
)

cat("\n===== ALL THREE ALGORITHM FAMILIES =====\n")

print(
  all_algorithm_candidates[, c(
    "Title",
    "Year",
    "Total_Citations"
  )],
  row.names = FALSE
)

# ------------------------------------------------------------
# 14.8.10 - Document methodological limitations
# ------------------------------------------------------------

relevance_limitations <- data.frame(
  ID = sprintf("SL%02d", 1:6),
  Limitation = c(
    paste(
      "Relevance indicators are based on titles,",
      "abstracts and author keywords."
    ),
    paste(
      "Algorithm mentions do not establish",
      "actual algorithm implementation."
    ),
    paste(
      "Multiple algorithm mentions do not",
      "establish a direct experimental comparison."
    ),
    paste(
      "Feature mentions do not establish",
      "their predictive importance."
    ),
    paste(
      "Metric mentions do not establish",
      "the availability of comparable results."
    ),
    paste(
      "Missing keyword matches do not establish",
      "the absence of relevant full-text content."
    )
  ),
  stringsAsFactors = FALSE
)

# ------------------------------------------------------------
# 14.8.11 - Export preliminary relevance analysis
# ------------------------------------------------------------

source_relevance_exports <- list(
  Document_Relevance_Indicators =
    source_relevance,
  Relevance_Pattern_Dictionary =
    relevance_pattern_dictionary,
  Document_Relevance_Summary =
    relevance_summary,
  Algorithm_Coverage =
    algorithm_coverage,
  Vehicle_Feature_Coverage =
    feature_coverage,
  Evaluation_Metric_Coverage =
    evaluation_coverage,
  Potential_Comparative_Studies =
    comparative_candidates,
  Potential_Feature_Analysis_Studies =
    feature_candidates,
  All_Target_Algorithm_Candidates =
    all_algorithm_candidates,
  Source_Relevance_Limitations =
    relevance_limitations
)

source_relevance_paths <- file.path(
  source_selection_dir,
  paste0(
    names(source_relevance_exports),
    ".csv"
  )
)

for (i in seq_along(source_relevance_exports)) {
  write.csv(
    source_relevance_exports[[i]],
    source_relevance_paths[i],
    row.names = FALSE,
    fileEncoding = "UTF-8"
  )
}

source_relevance_rds <- file.path(
  source_selection_dir,
  "Document_Relevance_Analysis.rds"
)

saveRDS(
  source_relevance_exports,
  source_relevance_rds
)

source_relevance_paths <- c(
  source_relevance_paths,
  source_relevance_rds
)

# ------------------------------------------------------------
# 14.8.12 - Validate preliminary relevance analysis
# ------------------------------------------------------------

stopifnot(
  nrow(source_relevance) == 73,
  anyDuplicated(
    source_relevance$Document_ID
  ) == 0,
  all(
    source_relevance$Algorithm_Family_Count %in% 0:3
  ),
  all(
    source_relevance$Vehicle_Feature_Group_Count %in% 0:7
  ),
  all(
    source_relevance$Evaluation_Metric_Count %in% 0:3
  ),
  sum(algorithm_coverage$Documents[1:4]) == 73,
  sum(source_relevance$Citation_Available) == 71,
  all(file.exists(source_relevance_paths)),
  all(file.info(source_relevance_paths)$size > 0)
)

cat("\n===== SOURCE RELEVANCE VALIDATION =====\n")

cat("Analyzed documents:",
    nrow(source_relevance), "\n")

cat("Relevance criteria:",
    ncol(relevance_matrix), "\n")

cat("Documents mentioning target algorithms:",
    sum(source_relevance$Target_Algorithm_Mentioned),
    "\n")

cat("Potential comparative studies:",
    nrow(comparative_candidates), "\n")

cat("Potential feature analysis studies:",
    nrow(feature_candidates), "\n")

cat("Documents mentioning all target families:",
    nrow(all_algorithm_candidates), "\n")

cat("Documents mentioning evaluation metrics:",
    sum(source_relevance$Target_Metric_Mentioned),
    "\n")

cat("Excluded documents: 0\n")

cat("Exported files:",
    length(source_relevance_paths), "\n")

cat("Document relevance analysis completed successfully.\n")

# ------------------------------------------------------------
# 14.8.13 - Integrate thematic relevance
# ------------------------------------------------------------

thematic_path <- file.path(
  conceptual_dir,
  "Biblioshiny",
  "ThematicMap_D_100Words_Walktrap_Documents.csv"
)

stopifnot(file.exists(thematic_path))

thematic_selection <- read.csv(
  thematic_path,
  stringsAsFactors = FALSE,
  check.names = FALSE
)

stopifnot(
  all(c(
    "DOI", "Title", "Assigned_cluster", "pagerank"
  ) %in% names(thematic_selection))
)

normalize_selection_doi <- function(x) {
  x <- tolower(trimws(as.character(x)))
  x <- sub("^https?://(dx\\.)?doi\\.org/", "", x)
  x <- sub("^doi:\\s*", "", x)
  x[x == ""] <- NA_character_
  x
}

normalize_selection_title <- function(x) {
  x <- tolower(as.character(x))
  x <- gsub("[[:punct:]]", " ", x)
  x <- trimws(gsub("[[:space:]]+", " ", x))
  x[x == ""] <- NA_character_
  x
}

candidate_doi <- normalize_selection_doi(
  source_relevance$DOI
)

thematic_doi <- normalize_selection_doi(
  thematic_selection$DOI
)

candidate_title <- normalize_selection_title(
  source_relevance$Title
)

thematic_title <- normalize_selection_title(
  thematic_selection$Title
)

thematic_match <- match(
  candidate_doi,
  thematic_doi
)

thematic_match[is.na(candidate_doi)] <- NA_integer_

match_method <- ifelse(
  is.na(thematic_match),
  "Unmatched",
  "DOI"
)

unmatched <- which(is.na(thematic_match))

for (i in unmatched) {
  if (!is.na(candidate_title[i])) {
    possible_matches <- which(
      thematic_title == candidate_title[i]
    )
    if (length(possible_matches) == 1) {
      thematic_match[i] <- possible_matches
      match_method[i] <- "Title"
    }
  }
}

stopifnot(
  anyDuplicated(
    thematic_match[!is.na(thematic_match)]
  ) == 0
)

prioritized_sources <- source_relevance

prioritized_sources$Thematic_Match_Method <-
  match_method

prioritized_sources$Thematic_Cluster <-
  as.character(
    thematic_selection$Assigned_cluster[
      thematic_match
    ]
  )

prioritized_sources$Thematic_PageRank <-
  as.numeric(
    thematic_selection$pagerank[
      thematic_match
    ]
  )

cat("\n===== THEMATIC MATCHING =====\n")

print(table(match_method))

cat("\n===== THEMATIC CLUSTERS =====\n")

print(
  table(
    prioritized_sources$Thematic_Cluster,
    useNA = "ifany"
  )
)

# ------------------------------------------------------------
# 14.8.14 - Calculate content relevance scores
# ------------------------------------------------------------

prioritized_sources$Algorithm_Score <-
  2 * prioritized_sources$Algorithm_Family_Count

prioritized_sources$Comparison_Score <-
  2 * as.integer(
    prioritized_sources$Potential_Comparative_Study
  )

prioritized_sources$Vehicle_Feature_Score <-
  pmin(
    prioritized_sources$Vehicle_Feature_Group_Count,
    2
  )

prioritized_sources$Feature_Importance_Score <-
  3 * as.integer(
    prioritized_sources$Feature_Importance
  )

prioritized_sources$Feature_Selection_Score <-
  as.integer(
    prioritized_sources$Feature_Selection
  )

prioritized_sources$Evaluation_Score <-
  prioritized_sources$Evaluation_Metric_Count

content_score_columns <- c(
  "Algorithm_Score",
  "Comparison_Score",
  "Vehicle_Feature_Score",
  "Feature_Importance_Score",
  "Feature_Selection_Score",
  "Evaluation_Score"
)

prioritized_sources$Content_Relevance_Score <-
  rowSums(
    prioritized_sources[, content_score_columns]
  )

# ------------------------------------------------------------
# 14.8.15 - Calculate thematic relevance scores
# ------------------------------------------------------------

cluster_text <- tolower(
  prioritized_sources$Thematic_Cluster
)

cluster_text[is.na(cluster_text)] <- ""

prioritized_sources$Thematic_Score <- ifelse(
  grepl(
    "random forest|linear regression|gradient boosting|xgboost|lightgbm",
    cluster_text
  ),
  2,
  ifelse(
    grepl(
      "machine learning|price prediction|used car price|regression|feature",
      cluster_text
    ),
    1,
    0
  )
)

# ------------------------------------------------------------
# 14.8.16 - Calculate bibliometric impact scores
# ------------------------------------------------------------

citation_threshold <- median(
  prioritized_sources$Total_Citations,
  na.rm = TRUE
)

yearly_citation_threshold <- median(
  prioritized_sources$Citations_Per_Year,
  na.rm = TRUE
)

prioritized_sources$Citation_Score <- ifelse(
  is.na(prioritized_sources$Total_Citations),
  0,
  as.integer(
    prioritized_sources$Total_Citations >=
      citation_threshold
  )
)

prioritized_sources$Yearly_Citation_Score <- ifelse(
  is.na(prioritized_sources$Citations_Per_Year),
  0,
  as.integer(
    prioritized_sources$Citations_Per_Year >=
      yearly_citation_threshold
  )
)

prioritized_sources$Bibliometric_Score <-
  prioritized_sources$Citation_Score +
  prioritized_sources$Yearly_Citation_Score

cat("\n===== BIBLIOMETRIC THRESHOLDS =====\n")

cat(
  "Median total citations:",
  citation_threshold, "\n"
)

cat(
  "Median citations per year:",
  yearly_citation_threshold, "\n"
)

# ------------------------------------------------------------
# 14.8.17 - Calculate overall priority scores
# ------------------------------------------------------------

prioritized_sources$Total_Priority_Score <-
  prioritized_sources$Content_Relevance_Score +
  prioritized_sources$Thematic_Score +
  prioritized_sources$Bibliometric_Score

prioritized_sources$RQ1_Score <-
  prioritized_sources$Algorithm_Score +
  prioritized_sources$Comparison_Score +
  prioritized_sources$Evaluation_Score

prioritized_sources$RQ2_Score <-
  prioritized_sources$Vehicle_Feature_Score +
  prioritized_sources$Feature_Importance_Score +
  prioritized_sources$Feature_Selection_Score

prioritized_sources <- prioritized_sources[
  order(
    -prioritized_sources$Total_Priority_Score,
    -prioritized_sources$Content_Relevance_Score,
    -prioritized_sources$Citations_Per_Year,
    -prioritized_sources$Total_Citations,
    prioritized_sources$Title,
    na.last = TRUE
  ),
]

rownames(prioritized_sources) <- NULL

prioritized_sources$Rank <- seq_len(
  nrow(prioritized_sources)
)

ranking_columns <- c(
  "Rank",
  "Title",
  "Year",
  "Database",
  "Algorithm_Family_Count",
  "RQ1_Score",
  "RQ2_Score",
  "Content_Relevance_Score",
  "Thematic_Score",
  "Bibliometric_Score",
  "Total_Priority_Score"
)

cat("\n===== TOP 20 PRIORITIZED SOURCES =====\n")

print(
  head(
    prioritized_sources[, ranking_columns],
    20
  ),
  row.names = FALSE
)

# ------------------------------------------------------------
# 14.8.18 - Create research-question rankings
# ------------------------------------------------------------

rq1_sources <- prioritized_sources[
  order(
    -prioritized_sources$RQ1_Score,
    -prioritized_sources$Total_Priority_Score,
    -prioritized_sources$Citations_Per_Year,
    na.last = TRUE
  ),
]

rq1_sources$RQ1_Rank <- seq_len(
  nrow(rq1_sources)
)

rq2_sources <- prioritized_sources[
  order(
    -prioritized_sources$RQ2_Score,
    -as.integer(
      prioritized_sources$Feature_Importance
    ),
    -prioritized_sources$Total_Priority_Score,
    na.last = TRUE
  ),
]

rq2_sources$RQ2_Rank <- seq_len(
  nrow(rq2_sources)
)

cat("\n===== TOP 10 SOURCES FOR RQ1 =====\n")

print(
  head(
    rq1_sources[, c(
      "RQ1_Rank",
      "Title",
      "Year",
      "RQ1_Score",
      "Total_Priority_Score"
    )],
    10
  ),
  row.names = FALSE
)

cat("\n===== TOP 10 SOURCES FOR RQ2 =====\n")

print(
  head(
    rq2_sources[, c(
      "RQ2_Rank",
      "Title",
      "Year",
      "RQ2_Score",
      "Feature_Importance",
      "Total_Priority_Score"
    )],
    10
  ),
  row.names = FALSE
)

# ------------------------------------------------------------
# 14.8.19 - Document scoring methodology
# ------------------------------------------------------------

scoring_methodology <- data.frame(
  Criterion = c(
    "Algorithm relevance",
    "Comparative relevance",
    "Vehicle characteristics",
    "Feature importance",
    "Feature selection",
    "Evaluation metrics",
    "Thematic relevance",
    "Total citations",
    "Citations per year"
  ),
  Maximum_Score = c(
    6, 2, 2, 3, 1, 3, 2, 1, 1
  ),
  Rule = c(
    "Two points per target algorithm family",
    "Two points for potential comparative studies",
    "One point per feature group, capped at two",
    "Three points for feature importance mentions",
    "One point for feature selection mentions",
    "One point per target evaluation metric",
    "Two points for target algorithm clusters; one for broader relevant clusters",
    "One point at or above median available citations",
    "One point at or above median available citations per year"
  ),
  stringsAsFactors = FALSE
)

scoring_limitations <- data.frame(
  Limitation = c(
    "The scoring system is a research-specific heuristic.",
    "Metadata mentions do not establish full-text relevance.",
    "Thematic scores depend on assigned cluster labels.",
    "Citation coverage differs between databases.",
    "Missing citation counts receive no bibliometric bonus.",
    "Citation count and citations per year are correlated indicators.",
    "No publication is excluded based on its score.",
    "Full-text examination is required to confirm relevance."
  )
)

score_distribution <- as.data.frame(
  table(prioritized_sources$Total_Priority_Score)
)

names(score_distribution) <- c(
  "Priority_Score",
  "Documents"
)

cat("\n===== PRIORITY SCORE DISTRIBUTION =====\n")

print(score_distribution)

cat("\n===== SCORE SUMMARY =====\n")

print(
  summary(
    prioritized_sources$Total_Priority_Score
  )
)

# ------------------------------------------------------------
# 14.8.20 - Export prioritized sources
# ------------------------------------------------------------

priority_exports <- list(
  Prioritized_Source_Ranking =
    prioritized_sources,
  RQ1_Source_Ranking =
    rq1_sources,
  RQ2_Source_Ranking =
    rq2_sources,
  Source_Scoring_Methodology =
    scoring_methodology,
  Source_Scoring_Limitations =
    scoring_limitations,
  Priority_Score_Distribution =
    score_distribution,
  Thematic_Document_Matching =
    prioritized_sources[, c(
      "Document_ID",
      "DOI",
      "Title",
      "Thematic_Match_Method",
      "Thematic_Cluster",
      "Thematic_PageRank"
    )]
)

priority_paths <- file.path(
  source_selection_dir,
  paste0(names(priority_exports), ".csv")
)

for (i in seq_along(priority_exports)) {
  write.csv(
    priority_exports[[i]],
    priority_paths[i],
    row.names = FALSE,
    fileEncoding = "UTF-8"
  )
}

priority_rds <- file.path(
  source_selection_dir,
  "Prioritized_Source_Selection.rds"
)

saveRDS(
  priority_exports,
  priority_rds
)

priority_paths <- c(
  priority_paths,
  priority_rds
)

# ------------------------------------------------------------
# 14.8.21 - Validate source prioritization
# ------------------------------------------------------------

stopifnot(
  nrow(prioritized_sources) == 73,
  nrow(rq1_sources) == 73,
  nrow(rq2_sources) == 73,
  anyDuplicated(
    prioritized_sources$Document_ID
  ) == 0,
  all(
    prioritized_sources$Total_Priority_Score %in%
      0:21
  ),
  all(
    prioritized_sources$Content_Relevance_Score %in%
      0:17
  ),
  sum(score_distribution$Documents) == 73,
  sum(scoring_methodology$Maximum_Score) == 21,
  all(file.exists(priority_paths)),
  all(file.info(priority_paths)$size > 0)
)

cat("\n===== SOURCE PRIORITIZATION VALIDATION =====\n")

cat(
  "Ranked publications:",
  nrow(prioritized_sources), "\n"
)

cat(
  "Thematically matched publications:",
  sum(!is.na(thematic_match)), "\n"
)

cat(
  "Unmatched publications:",
  sum(is.na(thematic_match)), "\n"
)

cat(
  "Publications with thematic bonus:",
  sum(prioritized_sources$Thematic_Score > 0),
  "\n"
)

cat(
  "Maximum observed priority score:",
  max(prioritized_sources$Total_Priority_Score),
  "\n"
)

cat("Excluded publications: 0\n")

cat(
  "Exported files:",
  length(priority_paths), "\n"
)

cat("Source prioritization completed successfully.\n")

# ============================================================
# 14.9 - FINAL VALIDATION AND EXPORT
# ============================================================

# ------------------------------------------------------------
# 14.9.1 - Validate corpus and synthesis consistency
# ------------------------------------------------------------

stopifnot(
  nrow(M) == 73,
  sum(M$DB == "SCOPUS") == 61,
  sum(M$DB == "IEEE Xplore") == 12,
  anyDuplicated(M$UT) == 0,
  actual_keyword_count == 135,
  sum(M$TC, na.rm = TRUE) == 738,
  sum(annual$Publications) == 73,
  nrow(prioritized_sources) == 73,
  nrow(rq1_sources) == 73,
  nrow(rq2_sources) == 73,
  setequal(prioritized_sources$Document_ID, M$UT),
  setequal(rq1_sources$Document_ID, M$UT),
  setequal(rq2_sources$Document_ID, M$UT),
  anyDuplicated(prioritized_sources$Document_ID) == 0,
  nrow(integrated_findings) > 0,
  nrow(figure_selection) > 0
)

cat("Corpus and synthesis consistency validated.\n")

# ------------------------------------------------------------
# 14.9.2 - Assign reading priorities
# ------------------------------------------------------------

reading_list <- prioritized_sources

reading_list$Reading_Priority <- ifelse(
  reading_list$Total_Priority_Score >= 10,
  "High",
  ifelse(
    reading_list$Total_Priority_Score >= 5,
    "Medium",
    "Low"
  )
)

reading_list$Thematic_Assignment_Available <-
  !is.na(reading_list$Thematic_Cluster) &
  !tolower(trimws(reading_list$Thematic_Cluster)) %in%
    c("", "n.a.", "na")

reading_priority_summary <- as.data.frame(
  table(
    factor(
      reading_list$Reading_Priority,
      levels = c("High", "Medium", "Low")
    )
  )
)

names(reading_priority_summary) <- c(
  "Reading_Priority",
  "Documents"
)

reading_priority_summary$Percentage <- round(
  reading_priority_summary$Documents /
    nrow(M) * 100,
  2
)

cat("\n===== READING PRIORITIES =====\n")

print(reading_priority_summary)

stopifnot(
  sum(reading_priority_summary$Documents) == 73
)

# ------------------------------------------------------------
# 14.9.3 - Create reading priority methodology
# ------------------------------------------------------------

reading_priority_methodology <- data.frame(
  Priority = c("High", "Medium", "Low"),
  Minimum_Score = c(10, 5, 0),
  Maximum_Score = c(21, 9, 4),
  Purpose = c(
    "Initial full-text reading",
    "Subsequent full-text reading",
    "Additional and complementary reading"
  ),
  Exclusion_Criterion = FALSE,
  stringsAsFactors = FALSE
)

write.csv(
  reading_list,
  file.path(
    source_selection_dir,
    "Prioritized_Reading_List.csv"
  ),
  row.names = FALSE,
  fileEncoding = "UTF-8"
)

write.csv(
  reading_priority_summary,
  file.path(
    source_selection_dir,
    "Reading_Priority_Summary.csv"
  ),
  row.names = FALSE
)

write.csv(
  reading_priority_methodology,
  file.path(
    source_selection_dir,
    "Reading_Priority_Methodology.csv"
  ),
  row.names = FALSE
)

# ------------------------------------------------------------
# 14.9.4 - Create final synthesis indicators
# ------------------------------------------------------------

final_synthesis_summary <- data.frame(
  Indicator = c(
    "Total publications",
    "Scopus publications",
    "IEEE Xplore publications",
    "Distinct sources",
    "Distinct author labels",
    "Distinct institutions",
    "Distinct author keywords",
    "Distinct indexed keywords",
    "Total recorded citations",
    "Publications with citation data",
    "Publications with cited references",
    "Quantitative findings",
    "Conceptual findings",
    "Intellectual findings",
    "Social findings",
    "Integrated findings",
    "Figure selection entries",
    "Ranked publications",
    "Matched thematic records",
    "Publications with assigned thematic cluster",
    "Publications with thematic bonus",
    "High-priority publications",
    "Medium-priority publications",
    "Low-priority publications",
    "Publications excluded during prioritization"
  ),
  Value = c(
    nrow(M),
    sum(M$DB == "SCOPUS"),
    sum(M$DB == "IEEE Xplore"),
    length(unique(M$SO)),
    291,
    109,
    actual_keyword_count,
    346,
    sum(M$TC, na.rm = TRUE),
    sum(!is.na(M$TC)),
    sum(!is.na(M$CR) & trimws(M$CR) != ""),
    nrow(quantitative_findings),
    nrow(conceptual_findings),
    nrow(intellectual_findings),
    nrow(social_findings),
    nrow(integrated_findings),
    nrow(figure_selection),
    nrow(prioritized_sources),
    sum(!is.na(thematic_match)),
    sum(reading_list$Thematic_Assignment_Available),
    sum(reading_list$Thematic_Score > 0),
    sum(reading_list$Reading_Priority == "High"),
    sum(reading_list$Reading_Priority == "Medium"),
    sum(reading_list$Reading_Priority == "Low"),
    0
  )
)

cat("\n===== FINAL SYNTHESIS SUMMARY =====\n")

print(final_synthesis_summary, row.names = FALSE)

write.csv(
  final_synthesis_summary,
  file.path(
    synthesis_tables_dir,
    "Final_Synthesis_Summary.csv"
  ),
  row.names = FALSE
)

# ------------------------------------------------------------
# 14.9.5 - Document final methodological limitations
# ------------------------------------------------------------

final_limitations <- data.frame(
  ID = sprintf("L%02d", 1:15),
  Dimension = c(
    "Database coverage",
    "Search strategy",
    "Corpus eligibility",
    "Publication period",
    "Citation impact",
    "Citation availability",
    "Intellectual structure",
    "Local citations",
    "Author identification",
    "Institution identification",
    "Source identification",
    "Conceptual structure",
    "Research relevance",
    "Source prioritization",
    "Model comparison"
  ),
  Limitation = c(
    "The corpus is restricted to Scopus and IEEE Xplore.",
    "Search fields and indexing practices differ between databases.",
    "Bibliometric inclusion does not establish final full-text eligibility.",
    "The search period excludes publications after 2024.",
    "Citation counts are database-dependent and affected by publication age.",
    "Two publications lack citation counts.",
    "Cited references are unavailable for the twelve IEEE Xplore records.",
    "Local citation indicators may contain reference-matching inconsistencies.",
    "Residual ambiguity may remain after author disambiguation.",
    "Some institutional normalization decisions remain provisional.",
    "Source labels combine publication series and individual conference editions.",
    "Keyword coverage and analytical parameter choices influence thematic results.",
    "Metadata mentions do not establish actual algorithm use or feature importance.",
    "Reading priorities are based on a research-specific heuristic and do not determine exclusion.",
    "Bibliometric evidence cannot establish comparative predictive performance."
  ),
  stringsAsFactors = FALSE
)

write.csv(
  final_limitations,
  file.path(
    synthesis_documentation_dir,
    "Final_Methodological_Limitations.csv"
  ),
  row.names = FALSE
)

# ------------------------------------------------------------
# 14.9.6 - Document research status
# ------------------------------------------------------------

research_status <- data.frame(
  Stage = c(
    "Database search and export",
    "Deduplication and preliminary screening",
    "Corpus integration",
    "Metadata preparation and normalization",
    "Quantitative analysis",
    "Conceptual structure analysis",
    "Intellectual structure analysis",
    "Social structure analysis",
    "Integrated synthesis",
    "Relevant figure selection",
    "Source prioritization",
    "Complete full-text eligibility assessment",
    "Detailed evidence extraction",
    "Comparative model performance synthesis",
    "Final LaTeX manuscript"
  ),
  Status = c(
    rep("Completed", 11),
    rep("Remaining", 4)
  ),
  stringsAsFactors = FALSE
)

write.csv(
  research_status,
  file.path(
    synthesis_documentation_dir,
    "Research_Status.csv"
  ),
  row.names = FALSE
)

cat("\n===== RESEARCH STATUS =====\n")

print(research_status, row.names = FALSE)

# ------------------------------------------------------------
# 14.9.7 - Save complete bibliometric synthesis
# ------------------------------------------------------------

complete_synthesis <- list(
  Research_Questions = research_questions,
  Corpus = M,
  Main_Information = main_information_final,
  Quantitative_Findings = quantitative_findings,
  Conceptual_Findings = conceptual_findings,
  Intellectual_Findings = intellectual_findings,
  Social_Findings = social_findings,
  Integrated_Findings = integrated_findings,
  Research_Algorithm_Summary =
    research_algorithm_summary,
  Figure_Selection = figure_selection,
  Source_Ranking = prioritized_sources,
  RQ1_Source_Ranking = rq1_sources,
  RQ2_Source_Ranking = rq2_sources,
  Reading_List = reading_list,
  Reading_Priority_Summary =
    reading_priority_summary,
  Reading_Priority_Methodology =
    reading_priority_methodology,
  Scoring_Methodology = scoring_methodology,
  Scoring_Limitations = scoring_limitations,
  Final_Summary = final_synthesis_summary,
  Methodological_Limitations = final_limitations,
  Research_Status = research_status
)

complete_synthesis_path <- file.path(
  synthesis_dir,
  "Complete_Bibliometric_Synthesis.rds"
)

saveRDS(
  complete_synthesis,
  complete_synthesis_path
)

reloaded_synthesis <- readRDS(
  complete_synthesis_path
)

stopifnot(
  identical(
    complete_synthesis,
    reloaded_synthesis
  )
)

capture.output(
  sessionInfo(),
  file = file.path(
    synthesis_documentation_dir,
    "Synthesis_Session_Info.txt"
  )
)

# ------------------------------------------------------------
# 14.9.8 - Generate final synthesis inventory
# ------------------------------------------------------------

inventory_path <- file.path(
  synthesis_documentation_dir,
  "Final_Synthesis_File_Inventory.csv"
)

synthesis_files <- list.files(
  synthesis_dir,
  recursive = TRUE,
  full.names = TRUE
)

synthesis_files <- synthesis_files[
  tolower(basename(synthesis_files)) != "desktop.ini" &
  synthesis_files != inventory_path
]

synthesis_file_info <- file.info(
  synthesis_files
)

final_synthesis_inventory <- data.frame(
  File = substring(
    synthesis_files,
    nchar(synthesis_dir) + 2
  ),
  Extension = tolower(
    tools::file_ext(synthesis_files)
  ),
  Size_Bytes = synthesis_file_info$size,
  Size_KB = round(
    synthesis_file_info$size / 1024,
    2
  ),
  Last_Modified = synthesis_file_info$mtime,
  stringsAsFactors = FALSE
)

write.csv(
  final_synthesis_inventory,
  inventory_path,
  row.names = FALSE
)

cat("\n===== SYNTHESIS FILE INVENTORY =====\n")

print(
  table(final_synthesis_inventory$Extension)
)

empty_synthesis_files <- final_synthesis_inventory[
  is.na(final_synthesis_inventory$Size_Bytes) |
  final_synthesis_inventory$Size_Bytes == 0,
]

if (nrow(empty_synthesis_files) > 0) {
  print(empty_synthesis_files)
}

# ------------------------------------------------------------
# 14.9.9 - Final validation
# ------------------------------------------------------------

stopifnot(
  nrow(reading_list) == 73,
  sum(reading_priority_summary$Documents) == 73,
  nrow(empty_synthesis_files) == 0,
  file.exists(complete_synthesis_path),
  file.info(complete_synthesis_path)$size > 0,
  file.exists(inventory_path),
  file.info(inventory_path)$size > 0,
  all(file.exists(priority_paths)),
  all(file.info(priority_paths)$size > 0)
)

cat("\n============================================\n")
cat("FINAL BIBLIOMETRIC SYNTHESIS VALIDATION\n")
cat("============================================\n")

cat("Corpus size:", nrow(M), "\n")

cat(
  "Integrated findings:",
  nrow(integrated_findings), "\n"
)

cat(
  "Figure selection entries:",
  nrow(figure_selection), "\n"
)

cat(
  "Ranked publications:",
  nrow(reading_list), "\n"
)

cat(
  "High-priority publications:",
  sum(reading_list$Reading_Priority == "High"),
  "\n"
)

cat(
  "Synthesis files (including inventory):",
  nrow(final_synthesis_inventory) + 1,
  "\n"
)

cat(
  "Empty files:",
  nrow(empty_synthesis_files), "\n"
)

cat("Complete synthesis RDS validated: TRUE\n")

cat("Publications excluded during prioritization: 0\n")

cat("Bibliometric synthesis completed successfully.\n")

dir.create(
  "Manuscript/figures/social",
  recursive = TRUE,
  showWarnings = FALSE
)

file.copy(
  from = paste0(
    "Results/14_Social_Structure/Biblioshiny/",
    "Countries_Collaboration_World_Map.png"
  ),
  to = "Manuscript/figures/social/country_collaboration_map.png",
  overwrite = TRUE
)

file.exists(
  "Manuscript/figures/social/country_collaboration_map.png"
)

# 15.8.1 - Integrated Bibliometric Findings

synthesis_dir <- "Results/15_Synthesis"
tables_dir <- file.path(synthesis_dir, "Tables")

integrated_findings <- read.csv(
  file.path(tables_dir, "Integrated_Findings.csv"),
  stringsAsFactors = FALSE
)

research_question_coverage <- read.csv(
  file.path(tables_dir, "Research_Question_Coverage.csv"),
  stringsAsFactors = FALSE
)

research_evidence_summary <- read.csv(
  file.path(tables_dir, "Research_Evidence_Summary.csv"),
  stringsAsFactors = FALSE
)

high_priority_findings <- read.csv(
  file.path(tables_dir, "High_Priority_Findings.csv"),
  stringsAsFactors = FALSE
)

# Display results

cat("\n--- Integrated Findings ---\n")
print(integrated_findings)

cat("\n--- Research Question Coverage ---\n")
print(research_question_coverage)

cat("\n--- Research Evidence Summary ---\n")
print(research_evidence_summary)

cat("\n--- High Priority Findings ---\n")
print(high_priority_findings)

source_dir <- "Results/15_Synthesis/Source_Selection"

files_to_inspect <- c(
  "Document_Relevance_Summary.csv",
  "Algorithm_Coverage.csv",
  "Vehicle_Feature_Coverage.csv",
  "Evaluation_Metric_Coverage.csv",
  "Reading_Priority_Summary.csv",
  "Prioritized_Source_Ranking.csv"
)

for (file in files_to_inspect) {
  cat("\n====================================\n")
  cat(file, "\n")
  cat("====================================\n")
  data <- read.csv(
    file.path(source_dir, file),
    stringsAsFactors = FALSE,
    check.names = FALSE
  )
  if (file == "Prioritized_Source_Ranking.csv") {
    print(head(data, 10))
  } else {
    print(data)
  }
}
