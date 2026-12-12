# Bibliometric Analysis
# Predicting Used Car Prices Using Machine Learning

library(bibliometrix)

    # Import dataset
    fisier <- "Dataset_Final_ScreeningDone.csv"

    date <- read.csv(fisier, check.names = FALSE)

    # Dataset dimensions

    # Dataset columns

# Check alternative Scopus dataset

date_scopus <- read.csv("scopus_clean.csv",
                        check.names = FALSE)

# Reconstruct Scopus search query

# Reconstruct Scopus search query

eid <- unique(na.omit(date$EID))

length(eid)

query <- paste0("EID(", eid, ")", collapse = " OR ")

cat(query)

# Import complete Scopus dataset

fisier_complet <- "Scopus_Export_Complete.csv"

date_complete <- read.csv(fisier_complet,
                          check.names = FALSE)

# Check important metadata

campuri <- c("Authors", "Title", "Year",
             "Cited by", "Affiliations",
             "References", "Author Keywords",
             "Index Keywords", "Abstract")

data.frame(
  Camp = campuri,
  Disponibil = campuri %in% names(date_complete)
)

# Verify that both datasets contain the same documents

setequal(date$EID, date_complete$EID)

# Convert Scopus dataset to Bibliometrix format

M <- convert2df(
  file = fisier_complet,
  dbsource = "scopus",
  format = "csv"
)

campuri_M <- c("AU", "TI", "PY", "SO",
               "AB", "DE", "ID", "CR",
               "TC", "C1")

data.frame(
  Camp = campuri_M,
  Disponibil = campuri_M %in% names(M)
)

# Check missing metadata

valori_lipsa <- sapply(M[campuri_M], function(x) {
  sum(is.na(x) | trimws(as.character(x)) == "")
})

data.frame(
  Camp = campuri_M,
  Valori_lipsa = as.integer(valori_lipsa),
  Procent_lipsa = round(valori_lipsa / nrow(M) * 100, 2)
)

# Publication year distribution

table(M$PY)

# Extract author keywords

keywords <- unlist(strsplit(M$DE, ";"))

keywords <- tolower(trimws(keywords))

keywords <- keywords[!is.na(keywords) & keywords != ""]

keyword_freq <- sort(table(keywords),
                     decreasing = TRUE)

length(keyword_freq)

# Create directories for analysis results

folders <- c(
  "Results/01_Data_Preparation",
  "Results/02_Thesaurus",
  "Results/03_Quantitative_Analysis",
  "Results/04_Conceptual_Structure",
  "Results/05_Intellectual_Structure",
  "Results/06_Social_Structure",
  "Results/07_Synthesis"
)

for (folder in folders) {
  dir.create(folder,
             recursive = TRUE,
             showWarnings = FALSE)
}

# Export dataset summary

dataset_summary <- data.frame(
  Indicator = c(
    "Number of documents",
    "Original metadata columns",
    "Bibliometrix columns",
    "First publication year",
    "Last publication year",
    "Distinct author keywords"
  ),
  Value = c(
    nrow(M),
    ncol(date_complete),
    ncol(M),
    min(M$PY),
    max(M$PY),
    length(keyword_freq)
  )
)

write.csv(
  dataset_summary,
  "Results/01_Data_Preparation/dataset_summary.csv",
  row.names = FALSE
)

# Export metadata completeness

metadata_completeness <- data.frame(
  Field = campuri_M,
  Missing = as.integer(valori_lipsa),
  Missing_Percentage = round(
    valori_lipsa / nrow(M) * 100, 2
  )
)

write.csv(
  metadata_completeness,
  "Results/01_Data_Preparation/metadata_completeness.csv",
  row.names = FALSE
)

# Export annual scientific production

annual_production <- as.data.frame(
  table(factor(M$PY, levels = 2016:2025))
)

names(annual_production) <- c("Year", "Publications")

write.csv(
  annual_production,
  "Results/01_Data_Preparation/annual_production.csv",
  row.names = FALSE
)

# Export original keyword frequencies

keywords_before <- as.data.frame(keyword_freq)

names(keywords_before) <- c("Keyword", "Frequency")

write.csv(
  keywords_before,
  "Results/01_Data_Preparation/keywords_before_normalization.csv",
  row.names = FALSE
)

# Save original Bibliometrix dataframe

saveRDS(
  M,
  "Results/01_Data_Preparation/bibliometrix_original.rds"
)

# Verify exported results

# Create keyword thesaurus

thesaurus <- list(
  "machine learning" = c(
    "machine-learning",
    "machine learning algorithm",
    "machine learning algorithms",
    "machine learning models"
  ),
  "random forest" = c(
    "random forest regression",
    "random forest regressor"
  ),
  "xgboost" = c(
    "xg boost",
    "xgb",
    "extreme gradient boosting",
    "extreme gradient boost",
    "extreme gradient boosting (xgboost)",
    "xgboost algorithm",
    "xgboost regression",
    "xgboost regressor"
  ),
  "multiple linear regression" = c(
    "multilinear regression"
  ),
  "gradient boosting regression tree" = c(
    "gbrt"
  ),
  "gradient boosting" = c(
    "gradientboost",
    "gradient boosting regressor"
  ),
  "k-nearest neighbor" = c(
    "knn",
    "knn regression"
  ),
  "lasso regression" = c("lasso"),
  "ridge regression" = c("ridge"),
  "neural networks" = c("neural network"),
  "support vector machine" = c(
    "support vector machines",
    "svm"
  ),
  "supervised learning" = c(
    "supervised machine learning",
    "supervised machine learning algorithms"
  ),
  "ensemble learning" = c(
    "ensemble",
    "ensemble methods",
    "ensemble model"
  ),
  "used cars" = c("used car"),
  "used car price" = c(
    "used car prices",
    "used cars prices"
  ),
  "used car market" = c(
    "secondary car market"
  ),
  "used car price prediction" = c(
    "prediction of used car price",
    "pre-owned car's price prediction"
  ),
  "car price prediction" = c(
    "car-price prediction",
    "car price predictions"
  ),
  "web scraping" = c("web scrapping"),
  "accuracy" = c("asccuracy"),
  "mean squared error" = c("mean squarederror"),
  "prediction model" = c("prediction models"),
  "stacking" = c(
    "stacked generalization",
    "stacking model fusion"
  )
)

# Convert thesaurus to dataframe

thesaurus_df <- data.frame(
  Original_Keyword = unlist(
    thesaurus,
    use.names = FALSE
  ),
  Standardized_Keyword = rep(
    names(thesaurus),
    lengths(thesaurus)
  )
)

# Validate thesaurus

length(thesaurus)

nrow(thesaurus_df)

anyDuplicated(thesaurus_df$Original_Keyword)

setdiff(
  thesaurus_df$Original_Keyword,
  names(keyword_freq)
)

# Export thesaurus

write.csv(
  thesaurus_df,
  "Results/02_Thesaurus/keyword_thesaurus.csv",
  row.names = FALSE
)

# Create a copy of the original dataset

M_clean <- M

# Normalize author keywords

normalize_keywords <- function(x) {
  if (is.na(x) || trimws(x) == "") {
    return(x)
  }
  terms <- unlist(strsplit(x, ";"))
  terms <- tolower(trimws(terms))
  terms <- terms[terms != ""]
  for (standard in names(thesaurus)) {
    terms[terms %in% thesaurus[[standard]]] <- standard
  }
  terms <- unique(terms)
  paste(toupper(terms), collapse = ";")
}

# Apply thesaurus to author keywords

M_clean$DE <- vapply(
  M$DE,
  normalize_keywords,
  FUN.VALUE = character(1)
)

# Extract normalized keywords

keywords_clean <- unlist(
  strsplit(M_clean$DE, ";")
)

keywords_clean <- tolower(trimws(keywords_clean))

keywords_clean <- keywords_clean[
  !is.na(keywords_clean) & keywords_clean != ""
]

keyword_freq_clean <- sort(
  table(keywords_clean),
  decreasing = TRUE
)

length(keyword_freq_clean)

# Compare before and after normalization

normalization_summary <- data.frame(
  Indicator = c(
    "Number of documents",
    "Distinct author keywords",
    "Total keyword occurrences"
  ),
  Before = c(
    nrow(M),
    length(keyword_freq),
    sum(keyword_freq)
  ),
  After = c(
    nrow(M_clean),
    length(keyword_freq_clean),
    sum(keyword_freq_clean)
  )
)

identical(
  M[, names(M) != "DE"],
  M_clean[, names(M_clean) != "DE"]
)

identical(
  M[, names(M) != "DE"],
  M_clean[, names(M_clean) != "DE"]
)
