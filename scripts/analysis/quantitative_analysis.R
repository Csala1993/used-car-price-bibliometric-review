# Quantitative Bibliometric Analysis

library(bibliometrix)
library(ggplot2)

# 10.1 Load final bibliometric corpus

# 10.1.1 Load libraries and dataset

M <- readRDS(
  "Results/10_Final_Corpus/bibliometrix_final.rds"
)

table(M$DB)

stopifnot(
  nrow(M) == 73,
  ncol(M) == 63,
  inherits(M, "bibliometrixDB")
)

# 10.1.2 Create quantitative analysis directories

quantitative_dir <- "Results/11_Quantitative_Analysis"

tables_dir <- file.path(
  quantitative_dir,
  "Tables"
)

figures_dir <- file.path(
  quantitative_dir,
  "Figures"
)

dir.create(
  tables_dir,
  recursive = TRUE,
  showWarnings = FALSE
)

dir.create(
  figures_dir,
  recursive = TRUE,
  showWarnings = FALSE
)

# 10.1.3 Inspect citation coverage

table(
  Database = M$DB,
  Missing_Citations = is.na(M$TC)
)

summary(M$TC)

# Publications with missing citation counts

M[
  is.na(M$TC),
  c("TI", "PY", "DB", "DI")
]

# Publications with zero citations

sum(M$TC == 0, na.rm = TRUE)

# Publications with available citation counts

sum(!is.na(M$TC))

# Total recorded citations

sum(M$TC, na.rm = TRUE)

results <- biblioAnalysis(M, sep = ";")

S <- summary(
  object = results,
  k = 10,
  pause = FALSE
)

# 10.2 Main information about the corpus

# 10.2.1 Generate bibliometric analysis

results <- biblioAnalysis(
  M,
  sep = ";"
)

S <- summary(
  object = results,
  k = 10,
  pause = FALSE
)

# 10.2.2 Inspect bibliometric results

# 10.2.3 Independently validate main indicators

extract_terms <- function(x) {
  x <- x[!is.na(x)]
  terms <- unlist(strsplit(x, ";"))
  terms <- trimws(terms)
  terms <- terms[terms != ""]
  return(terms)
}

authors <- extract_terms(M$AU)

author_keywords <- extract_terms(M$DE)

indexed_keywords <- extract_terms(M$ID)

institutions <- extract_terms(M$AU_UN)

authors_per_document <- lengths(
  strsplit(M$AU, ";")
)

main_information <- data.frame(
  Indicator = c(
    "Documents",
    "Sources",
    "First publication year",
    "Last publication year",
    "Distinct author identifiers",
    "Author appearances",
    "Single-authored documents",
    "Co-authors per document",
    "Distinct institutions",
    "Distinct author keywords",
    "Distinct indexed keywords",
    "Total recorded citations",
    "Mean available citation count",
    "Documents with citation counts",
    "Documents without citation counts",
    "Documents with zero citations",
    "Documents with cited references"
  ),
  Value = c(
    nrow(M),
    length(unique(M$SO)),
    min(M$PY),
    max(M$PY),
    length(unique(authors)),
    length(authors),
    sum(authors_per_document == 1),
    round(mean(authors_per_document), 2),
    length(unique(institutions)),
    length(unique(author_keywords)),
    length(unique(indexed_keywords)),
    sum(M$TC, na.rm = TRUE),
    round(mean(M$TC, na.rm = TRUE), 2),
    sum(!is.na(M$TC)),
    sum(is.na(M$TC)),
    sum(M$TC == 0, na.rm = TRUE),
    sum(!is.na(M$CR) & trimws(M$CR) != "")
  )
)

print(main_information)

# 10.2.4 Citation coverage by database

citation_coverage <- do.call(
  rbind,
  lapply(
    split(M, M$DB),
    function(dataset) {
      data.frame(
        Database = unique(dataset$DB),
        Documents = nrow(dataset),
        Available_Citation_Counts =
          sum(!is.na(dataset$TC)),
        Missing_Citation_Counts =
          sum(is.na(dataset$TC)),
        Zero_Citations =
          sum(dataset$TC == 0, na.rm = TRUE),
        Total_Recorded_Citations =
          sum(dataset$TC, na.rm = TRUE),
        Mean_Available_Citations =
          round(mean(dataset$TC, na.rm = TRUE), 2),
        Coverage_Percentage =
          round(
            mean(!is.na(dataset$TC)) * 100,
            2
          )
      )
    }
  )
)

rownames(citation_coverage) <- NULL

print(citation_coverage)

# 10.2.5 Export preliminary results

write.csv(
  main_information,
  file.path(tables_dir, "Main_Information.csv"),
  row.names = FALSE
)

write.csv(
  citation_coverage,
  file.path(tables_dir, "Citation_Coverage_By_Database.csv"),
  row.names = FALSE
)

saveRDS(
  results,
  file.path(quantitative_dir, "Bibliometric_Analysis.rds")
)

saveRDS(
  S,
  file.path(quantitative_dir, "Bibliometric_Summary.rds")
)

capture.output(
  summary(
    object = results,
    k = 10,
    pause = FALSE
  ),
  file = file.path(
    quantitative_dir,
    "Bibliometric_Summary.txt"
  )
)

# 10.3 Annual Scientific Production

# 10.3.1 Calculate annual scientific production

annual_production <- data.frame(
  Year = 2016:2024,
  Publications = as.integer(
    table(
      factor(M$PY, levels = 2016:2024)
    )
  )
)

annual_production$Percentage <- round(
  annual_production$Publications / nrow(M) * 100,
  2
)

annual_production$Cumulative_Publications <- cumsum(
  annual_production$Publications
)

print(annual_production)

stopifnot(
  sum(annual_production$Publications) == nrow(M)
)

# 10.3.2 Annual production by database

annual_by_database <- as.data.frame.matrix(
  table(
    factor(M$PY, levels = 2016:2024),
    M$DB
  )
)

annual_by_database$Year <- as.integer(
  rownames(annual_by_database)
)

rownames(annual_by_database) <- NULL

annual_by_database <- annual_by_database[
  , c("Year", "SCOPUS", "IEEE Xplore")
]

annual_by_database$Total <-
  annual_by_database$SCOPUS +
  annual_by_database[["IEEE Xplore"]]

print(annual_by_database)

stopifnot(
  sum(annual_by_database$SCOPUS) == 61,
  sum(annual_by_database[["IEEE Xplore"]]) == 12,
  identical(
    annual_by_database$Total,
    annual_production$Publications
  )
)

# 10.3.3 Analyze publication growth

annual_production$Growth_Rate <- NA_real_

for (i in 2:nrow(annual_production)) {
  previous <- annual_production$Publications[i - 1]
  current <- annual_production$Publications[i]
  if (previous > 0) {
    annual_production$Growth_Rate[i] <- round(
      (current - previous) / previous * 100,
      2
    )
  }
}

print(annual_production)

# 10.3.4 Calculate compound annual growth rate

active_years <- annual_production[
  annual_production$Publications > 0,
]

first_year <- min(active_years$Year)
last_year <- max(active_years$Year)

first_count <- active_years$Publications[
  active_years$Year == first_year
]

last_count <- active_years$Publications[
  active_years$Year == last_year
]

cagr <- (
  (last_count / first_count) ^
    (1 / (last_year - first_year)) - 1
) * 100

growth_comparison <- data.frame(
  Method = c(
    "Bibliometrix Annual Growth Rate",
    "Independently calculated CAGR"
  ),
  Growth_Rate = c(
    S$AnnualGrowthRate,
    round(cagr, 2)
  )
)

print(growth_comparison)

# 10.3.5 Export annual production tables

write.csv(
  annual_production,
  file.path(tables_dir, "Annual_Scientific_Production.csv"),
  row.names = FALSE
)

write.csv(
  annual_by_database,
  file.path(tables_dir, "Annual_Production_By_Database.csv"),
  row.names = FALSE
)

write.csv(
  growth_comparison,
  file.path(tables_dir, "Annual_Growth_Rate_Comparison.csv"),
  row.names = FALSE
)

# 10.3.6 Annual scientific production visualizations

# 10.3.6.1 Prepare visualization environment

library(ggplot2)

figures_dir <- file.path(
  quantitative_dir,
  "Figures"
)

dir.create(
  figures_dir,
  recursive = TRUE,
  showWarnings = FALSE
)

theme_bibliometric <- theme_minimal(
  base_size = 11
) +
  theme(
    plot.title = element_text(
      face = "bold",
      hjust = 0.5
    ),
    panel.grid.minor = element_blank(),
    legend.position = "bottom",
    axis.title = element_text(face = "bold"),
    plot.background = element_rect(
      fill = "white",
      color = NA
    )
  )

# 10.3.6.2 Annual scientific production

p_annual <- ggplot(
  annual_production,
  aes(x = Year, y = Publications)
) +
  geom_col(
    fill = "#35618D",
    width = 0.7
  ) +
  geom_text(
    aes(label = Publications),
    vjust = -0.5,
    size = 3.5
  ) +
  scale_x_continuous(
    breaks = 2016:2024
  ) +
  scale_y_continuous(
    expand = expansion(mult = c(0, 0.15))
  ) +
  labs(
    title = "Annual Scientific Production",
    x = "Publication Year",
    y = "Number of Publications"
  ) +
  theme_bibliometric

print(p_annual)

# 10.3.6.3 Annual production by database

annual_database_long <- rbind(
  data.frame(
    Year = annual_by_database$Year,
    Database = "Scopus",
    Publications = annual_by_database$SCOPUS
  ),
  data.frame(
    Year = annual_by_database$Year,
    Database = "IEEE Xplore",
    Publications = annual_by_database[["IEEE Xplore"]]
  )
)

p_database <- ggplot(
  annual_database_long,
  aes(
    x = Year,
    y = Publications,
    fill = Database
  )
) +
  geom_col(width = 0.7) +
  scale_x_continuous(
    breaks = 2016:2024
  ) +
  scale_fill_manual(
    values = c(
      "Scopus" = "#35618D",
      "IEEE Xplore" = "#E69F00"
    )
  ) +
  labs(
    title = "Annual Production by Database",
    x = "Publication Year",
    y = "Number of Publications",
    fill = "Database"
  ) +
  theme_bibliometric

print(p_database)

# 10.3.6.4 Cumulative scientific production

p_cumulative <- ggplot(
  annual_production,
  aes(
    x = Year,
    y = Cumulative_Publications
  )
) +
  geom_line(
    color = "#35618D",
    linewidth = 1
  ) +
  geom_point(
    color = "#35618D",
    size = 2.5
  ) +
  geom_text(
    aes(label = Cumulative_Publications),
    vjust = -0.8,
    size = 3.5
  ) +
  scale_x_continuous(
    breaks = 2016:2024
  ) +
  scale_y_continuous(
    expand = expansion(mult = c(0.02, 0.15))
  ) +
  labs(
    title = "Cumulative Scientific Production",
    x = "Publication Year",
    y = "Cumulative Publications"
  ) +
  theme_bibliometric

print(p_cumulative)

# 10.3.6.5 Export figures

annual_figures <- list(
  "Annual_Scientific_Production" = p_annual,
  "Annual_Production_By_Database" = p_database,
  "Cumulative_Scientific_Production" = p_cumulative
)

for (figure_name in names(annual_figures)) {
  ggsave(
    filename = file.path(
      figures_dir,
      paste0(figure_name, ".pdf")
    ),
    plot = annual_figures[[figure_name]],
    width = 7,
    height = 4,
    units = "in",
    bg = "white"
  )
  ggsave(
    filename = file.path(
      figures_dir,
      paste0(figure_name, ".png")
    ),
    plot = annual_figures[[figure_name]],
    width = 7,
    height = 4,
    units = "in",
    dpi = 300,
    bg = "white"
  )
}

# 10.3.6.6 Validate exported figures

expected_annual_figures <- c(
  paste0(names(annual_figures), ".pdf"),
  paste0(names(annual_figures), ".png")
)

figure_validation <- data.frame(
  File = expected_annual_figures,
  Exists = file.exists(
    file.path(
      figures_dir,
      expected_annual_figures
    )
  ),
  Size_Bytes = file.info(
    file.path(
      figures_dir,
      expected_annual_figures
    )
  )$size
)

print(figure_validation)

stopifnot(
  all(figure_validation$Exists),
  all(figure_validation$Size_Bytes > 0)
)

cat(
  "\nAnnual scientific production analysis completed successfully.\n"
)

# 10.4 Citation Analysis

# 10.4.1 Prepare citation dataset

citation_data <- data.frame(
  Title = M$TI,
  Authors = M$AU,
  Year = M$PY,
  Source = M$SO,
  Database = M$DB,
  DOI = M$DI,
  Document_Type = M$DT,
  Total_Citations = M$TC,
  Author_Keywords = M$DE
)

citation_data$Citation_Available <-
  !is.na(citation_data$Total_Citations)

table(citation_data$Citation_Available)

stopifnot(
  nrow(citation_data) == 73,
  sum(citation_data$Citation_Available) == 71,
  sum(citation_data$Total_Citations, na.rm = TRUE) == 738
)

# 10.4.2 Descriptive citation statistics

available_citations <- citation_data$Total_Citations[
  citation_data$Citation_Available
]

citation_statistics <- data.frame(
  Indicator = c(
    "Total documents",
    "Documents with citation counts",
    "Documents without citation counts",
    "Total recorded citations",
    "Mean citations",
    "Median citations",
    "Standard deviation",
    "Minimum citations",
    "Maximum citations",
    "First quartile",
    "Third quartile",
    "Uncited documents",
    "Cited documents"
  ),
  Value = c(
    nrow(citation_data),
    length(available_citations),
    sum(!citation_data$Citation_Available),
    sum(available_citations),
    mean(available_citations),
    median(available_citations),
    sd(available_citations),
    min(available_citations),
    max(available_citations),
    quantile(available_citations, 0.25),
    quantile(available_citations, 0.75),
    sum(available_citations == 0),
    sum(available_citations > 0)
  )
)

citation_statistics$Value <- round(
  citation_statistics$Value,
  2
)

print(citation_statistics)

# 10.4.3 Most globally cited documents

citation_ranking <- citation_data[
  citation_data$Citation_Available,
]

citation_ranking <- citation_ranking[
  order(
    citation_ranking$Total_Citations,
    decreasing = TRUE
  ),
]

rownames(citation_ranking) <- NULL

citation_ranking$Rank <- rank(
  -citation_ranking$Total_Citations,
  ties.method = "min"
)

citation_ranking <- citation_ranking[
  , c(
    "Rank",
    setdiff(names(citation_ranking), "Rank")
  )
]

top_cited_documents <- citation_ranking[
  citation_ranking$Rank <= 10,
]

print(
  top_cited_documents[
    , c(
      "Rank",
      "Title",
      "Year",
      "Database",
      "Total_Citations"
    )
  ],
  row.names = FALSE
)

# 10.4.4 Citation concentration

top_n <- c(1, 5, 10, 20)

citation_concentration <- data.frame(
  Top_Documents = top_n,
  Recorded_Citations = sapply(
    top_n,
    function(n) {
      sum(head(citation_ranking$Total_Citations, n))
    }
  )
)

citation_concentration$Percentage <- round(
  citation_concentration$Recorded_Citations /
    sum(available_citations) * 100,
  2
)

print(citation_concentration)

# 10.4.5 Export citation tables

write.csv(
  citation_data,
  file.path(tables_dir, "Citation_Dataset.csv"),
  row.names = FALSE
)

write.csv(
  citation_statistics,
  file.path(tables_dir, "Citation_Statistics.csv"),
  row.names = FALSE
)

write.csv(
  citation_ranking,
  file.path(tables_dir, "Global_Citation_Ranking.csv"),
  row.names = FALSE
)

write.csv(
  top_cited_documents,
  file.path(tables_dir, "Most_Globally_Cited_Documents.csv"),
  row.names = FALSE
)

write.csv(
  citation_concentration,
  file.path(tables_dir, "Citation_Concentration.csv"),
  row.names = FALSE
)

# 10.4.6 Citations per year

analysis_year <- 2026

citation_ranking$Publication_Age <-
  analysis_year - citation_ranking$Year + 1

citation_ranking$Citations_Per_Year <-
  citation_ranking$Total_Citations /
  citation_ranking$Publication_Age

citation_yearly_ranking <- citation_ranking[
  order(
    citation_ranking$Citations_Per_Year,
    decreasing = TRUE
  ),
]

rownames(citation_yearly_ranking) <- NULL

citation_yearly_ranking$Yearly_Rank <- rank(
  -citation_yearly_ranking$Citations_Per_Year,
  ties.method = "min"
)

citation_yearly_ranking$Citations_Per_Year <- round(
  citation_yearly_ranking$Citations_Per_Year,
  2
)

top_yearly_cited <- citation_yearly_ranking[
  citation_yearly_ranking$Yearly_Rank <= 10,
]

print(
  top_yearly_cited[
    , c(
      "Yearly_Rank",
      "Title",
      "Year",
      "Database",
      "Total_Citations",
      "Publication_Age",
      "Citations_Per_Year"
    )
  ],
  row.names = FALSE
)

# 10.4.7 Annual citation analysis

annual_citations <- do.call(
  rbind,
  lapply(2016:2024, function(year) {
    documents <- citation_data[
      citation_data$Year == year,
    ]
    citations <- documents$Total_Citations[
      !is.na(documents$Total_Citations)
    ]
    data.frame(
      Year = year,
      Publications = nrow(documents),
      Documents_With_Citations_Data =
        length(citations),
      Documents_Without_Citations_Data =
        sum(is.na(documents$Total_Citations)),
      Total_Citations = if (
        length(citations) > 0
      ) sum(citations) else NA_real_,
      Mean_Citations = if (
        length(citations) > 0
      ) mean(citations) else NA_real_,
      Median_Citations = if (
        length(citations) > 0
      ) median(citations) else NA_real_
    )
  })
)

annual_citations$Mean_Citations_Per_Year <-
  annual_citations$Mean_Citations /
  (analysis_year - annual_citations$Year + 1)

annual_citations$Mean_Citations <- round(
  annual_citations$Mean_Citations, 2
)

annual_citations$Mean_Citations_Per_Year <- round(
  annual_citations$Mean_Citations_Per_Year, 2
)

print(annual_citations)

# 10.4.8 Export and validation

write.csv(
  citation_yearly_ranking,
  file.path(
    tables_dir,
    "Citations_Per_Year_Ranking.csv"
  ),
  row.names = FALSE
)

write.csv(
  top_yearly_cited,
  file.path(
    tables_dir,
    "Most_Cited_Per_Year.csv"
  ),
  row.names = FALSE
)

write.csv(
  annual_citations,
  file.path(
    tables_dir,
    "Annual_Citation_Analysis.csv"
  ),
  row.names = FALSE
)

stopifnot(
  nrow(citation_yearly_ranking) == 71,
  all(citation_yearly_ranking$Publication_Age > 0),
  sum(annual_citations$Publications) == 73,
  sum(
    annual_citations$Documents_With_Citations_Data
  ) == 71,
  sum(
    annual_citations$Total_Citations,
    na.rm = TRUE
  ) == 738
)

cat("\nAnnual citation analysis completed successfully.\n")

# 10.4.9 Citation visualizations

# 10.4.9.1 Citation distribution

citation_distribution_plot <- ggplot(
  citation_ranking,
  aes(x = Total_Citations)
) +
  geom_histogram(
    binwidth = 5,
    boundary = 0,
    fill = "steelblue",
    color = "white"
  ) +
  geom_vline(
    xintercept = mean(available_citations),
    color = "red",
    linetype = "dashed"
  ) +
  geom_vline(
    xintercept = median(available_citations),
    color = "darkgreen",
    linetype = "dashed"
  ) +
  labs(
    title = "Distribution of Global Citations",
    subtitle = "71 documents with available citation counts",
    x = "Total citations",
    y = "Number of documents",
    caption = "Red: mean; Green: median"
  ) +
  theme_minimal()

print(citation_distribution_plot)

# 10.4.9.2 Most globally cited documents

top_cited_plot_data <- top_cited_documents

top_cited_plot_data$Label <- make.unique(
  paste0(
    sub(";.*$", "", top_cited_plot_data$Authors),
    " (",
    top_cited_plot_data$Year,
    ")"
  )
)

global_citations_plot <- ggplot(
  top_cited_plot_data,
  aes(
    x = reorder(Label, Total_Citations),
    y = Total_Citations,
    fill = Database
  )
) +
  geom_col(width = 0.7) +
  geom_text(
    aes(label = Total_Citations),
    hjust = -0.2
  ) +
  coord_flip() +
  scale_y_continuous(
    expand = expansion(mult = c(0, 0.15))
  ) +
  labs(
    title = "Most Globally Cited Documents",
    x = NULL,
    y = "Total citations",
    fill = "Database"
  ) +
  theme_minimal()

print(global_citations_plot)

# 10.4.9.3 Most cited documents per year

top_yearly_plot_data <- top_yearly_cited

top_yearly_plot_data$Label <- make.unique(
  paste0(
    sub(";.*$", "", top_yearly_plot_data$Authors),
    " (",
    top_yearly_plot_data$Year,
    ")"
  )
)

yearly_citations_plot <- ggplot(
  top_yearly_plot_data,
  aes(
    x = reorder(Label, Citations_Per_Year),
    y = Citations_Per_Year,
    fill = Database
  )
) +
  geom_col(width = 0.7) +
  geom_text(
    aes(label = Citations_Per_Year),
    hjust = -0.2
  ) +
  coord_flip() +
  scale_y_continuous(
    expand = expansion(mult = c(0, 0.15))
  ) +
  labs(
    title = "Most Cited Documents per Year",
    x = NULL,
    y = "Average citations per year",
    fill = "Database"
  ) +
  theme_minimal()

print(yearly_citations_plot)

# 10.4.9.4 Average citations per publication year

annual_citations_plot <- ggplot(
  annual_citations[
    annual_citations$Documents_With_Citations_Data > 0,
  ],
  aes(
    x = factor(Year),
    y = Mean_Citations_Per_Year
  )
) +
  geom_col(
    fill = "steelblue",
    width = 0.7
  ) +
  geom_text(
    aes(label = Mean_Citations_Per_Year),
    vjust = -0.4
  ) +
  scale_y_continuous(
    expand = expansion(mult = c(0, 0.15))
  ) +
  labs(
    title = "Average Annual Citations by Publication Year",
    x = "Publication year",
    y = "Mean citations per document per year"
  ) +
  theme_minimal()

print(annual_citations_plot)

# 10.4.9.5 Citation concentration

citation_curve <- data.frame(
  Documents = seq_len(nrow(citation_ranking)),
  Cumulative_Citations = cumsum(
    citation_ranking$Total_Citations
  )
)

citation_curve$Document_Percentage <-
  citation_curve$Documents /
  nrow(citation_ranking) * 100

citation_curve$Citation_Percentage <-
  citation_curve$Cumulative_Citations /
  sum(available_citations) * 100

citation_curve <- rbind(
  data.frame(
    Documents = 0,
    Cumulative_Citations = 0,
    Document_Percentage = 0,
    Citation_Percentage = 0
  ),
  citation_curve
)

citation_concentration_plot <- ggplot(
  citation_curve,
  aes(
    x = Document_Percentage,
    y = Citation_Percentage
  )
) +
  geom_line(
    color = "steelblue",
    linewidth = 1
  ) +
  geom_abline(
    intercept = 0,
    slope = 1,
    linetype = "dashed",
    color = "gray50"
  ) +
  labs(
    title = "Cumulative Citation Concentration",
    x = "Percentage of documents (%)",
    y = "Percentage of citations (%)"
  ) +
  theme_minimal()

print(citation_concentration_plot)

# 10.4.9.6 Export citation visualizations

citation_plots <- list(
  Citation_Distribution = citation_distribution_plot,
  Most_Globally_Cited_Documents = global_citations_plot,
  Most_Cited_Documents_Per_Year = yearly_citations_plot,
  Average_Annual_Citations = annual_citations_plot,
  Citation_Concentration = citation_concentration_plot
)

for (plot_name in names(citation_plots)) {
  ggsave(
    filename = file.path(
      figures_dir,
      paste0(plot_name, ".png")
    ),
    plot = citation_plots[[plot_name]],
    width = 8,
    height = 5,
    dpi = 300,
    bg = "white"
  )
  ggsave(
    filename = file.path(
      figures_dir,
      paste0(plot_name, ".pdf")
    ),
    plot = citation_plots[[plot_name]],
    width = 8,
    height = 5,
    bg = "white"
  )
}

write.csv(
  citation_curve,
  file.path(
    tables_dir,
    "Cumulative_Citation_Concentration.csv"
  ),
  row.names = FALSE
)

# 10.4.10 Final validation

expected_citation_figures <- c(
  paste0(names(citation_plots), ".png"),
  paste0(names(citation_plots), ".pdf")
)

stopifnot(
  all(
    file.exists(
      file.path(
        figures_dir,
        expected_citation_figures
      )
    )
  ),
  tail(citation_curve$Cumulative_Citations, 1) == 738,
  tail(citation_curve$Citation_Percentage, 1) == 100,
  sum(is.na(M$TC)) == 2
)

cat("\nCitation analysis completed successfully.\n")

# 10.5 Most relevant sources

# 10.5.1 Source productivity

source_frequency <- sort(
  table(M$SO),
  decreasing = TRUE
)

source_productivity <- data.frame(
  Source = names(source_frequency),
  Publications = as.integer(source_frequency)
)

source_productivity$Percentage <- round(
  source_productivity$Publications / nrow(M) * 100,
  2
)

source_productivity$Rank <- rank(
  -source_productivity$Publications,
  ties.method = "min"
)

print(head(source_productivity, 20))

nrow(source_productivity)

sum(source_productivity$Publications)

table(source_productivity$Publications)

# 10.5.2 Source productivity summary

source_summary <- data.frame(
  Indicator = c(
    "Total documents",
    "Distinct sources",
    "Sources with one publication",
    "Sources with multiple publications",
    "Percentage of single-publication sources",
    "Mean publications per source",
    "Maximum publications per source"
  ),
  Value = c(
    nrow(M),
    nrow(source_productivity),
    sum(source_productivity$Publications == 1),
    sum(source_productivity$Publications > 1),
    round(
      mean(source_productivity$Publications == 1) * 100,
      2
    ),
    round(
      mean(source_productivity$Publications),
      2
    ),
    max(source_productivity$Publications)
  )
)

print(source_summary)

# 10.5.3 Source citation impact

source_impact <- do.call(
  rbind,
  lapply(split(M, M$SO), function(documents) {
    citations <- documents$TC[
      !is.na(documents$TC)
    ]
    data.frame(
      Source = unique(documents$SO),
      Publications = nrow(documents),
      Documents_With_Citation_Data =
        length(citations),
      Documents_Without_Citation_Data =
        sum(is.na(documents$TC)),
      Total_Citations = if (
        length(citations) > 0
      ) sum(citations) else NA_real_,
      Mean_Citations = if (
        length(citations) > 0
      ) round(mean(citations), 2) else NA_real_,
      Median_Citations = if (
        length(citations) > 0
      ) median(citations) else NA_real_,
      First_Publication = min(documents$PY),
      Last_Publication = max(documents$PY)
    )
  })
)

rownames(source_impact) <- NULL

source_impact <- source_impact[
  order(
    source_impact$Total_Citations,
    decreasing = TRUE,
    na.last = TRUE
  ),
]

rownames(source_impact) <- NULL

print(head(source_impact, 15))

# 10.5.4 Sources by database

source_database_distribution <- as.data.frame.matrix(
  table(M$SO, M$DB)
)

source_database_distribution$Source <-
  rownames(source_database_distribution)

rownames(source_database_distribution) <- NULL

source_database_distribution$Total <-
  rowSums(
    source_database_distribution[
      , c("SCOPUS", "IEEE Xplore")
    ]
  )

source_database_distribution <-
  source_database_distribution[
    , c(
      "Source",
      "SCOPUS",
      "IEEE Xplore",
      "Total"
    )
  ]

source_database_distribution <-
  source_database_distribution[
    order(
      source_database_distribution$Total,
      decreasing = TRUE
    ),
  ]

rownames(source_database_distribution) <- NULL

print(head(source_database_distribution, 15))

# 10.5.5 Export source analysis

write.csv(
  source_productivity,
  file.path(tables_dir, "Source_Productivity.csv"),
  row.names = FALSE
)

write.csv(
  source_summary,
  file.path(tables_dir, "Source_Summary.csv"),
  row.names = FALSE
)

write.csv(
  source_impact,
  file.path(tables_dir, "Source_Citation_Impact.csv"),
  row.names = FALSE
)

write.csv(
  source_database_distribution,
  file.path(tables_dir, "Source_Database_Distribution.csv"),
  row.names = FALSE
)

stopifnot(
  nrow(source_productivity) == 65,
  sum(source_productivity$Publications) == 73,
  sum(source_impact$Publications) == 73,
  sum(source_impact$Total_Citations, na.rm = TRUE) == 738,
  sum(source_impact$Documents_With_Citation_Data) == 71,
  sum(source_database_distribution$SCOPUS) == 61,
  sum(source_database_distribution$`IEEE Xplore`) == 12
)

cat("\nSource analysis tables completed successfully.\n")

# 10.5.6 Most productive sources

productive_sources <- subset(
  source_productivity,
  Publications > 1
)

source_productivity_plot <- ggplot(
  productive_sources,
  aes(
    x = reorder(Source, Publications),
    y = Publications
  )
) +
  geom_col(fill = "steelblue", width = 0.65) +
  geom_text(
    aes(label = Publications),
    hjust = -0.3
  ) +
  coord_flip() +
  scale_x_discrete(
    labels = function(x) {
      stringr::str_wrap(x, width = 35)
    }
  ) +
  scale_y_continuous(
    breaks = 0:5,
    expand = expansion(mult = c(0, 0.15))
  ) +
  labs(
    title = "Most Productive Sources",
    subtitle = "Sources with at least two publications",
    x = NULL,
    y = "Number of publications"
  ) +
  theme_minimal(base_size = 12)

print(source_productivity_plot)

# 10.5.7 Source productivity distribution

source_distribution <- as.data.frame(
  table(source_productivity$Publications)
)

names(source_distribution) <- c(
  "Publications_Per_Source",
  "Number_Of_Sources"
)

source_distribution$Percentage <- round(
  source_distribution$Number_Of_Sources /
    nrow(source_productivity) * 100,
  2
)

print(source_distribution)

source_distribution_plot <- ggplot(
  source_distribution,
  aes(
    x = Publications_Per_Source,
    y = Number_Of_Sources
  )
) +
  geom_col(
    fill = "steelblue",
    width = 0.6
  ) +
  geom_text(
    aes(label = Number_Of_Sources),
    vjust = -0.5
  ) +
  scale_y_continuous(
    expand = expansion(mult = c(0, 0.15))
  ) +
  labs(
    title = "Source Productivity Distribution",
    x = "Publications per source",
    y = "Number of sources"
  ) +
  theme_minimal(base_size = 12)

print(source_distribution_plot)

# 10.5.8 Most cited sources

top_cited_sources <- head(
  source_impact,
  10
)

source_impact_plot <- ggplot(
  top_cited_sources,
  aes(
    x = reorder(Source, Total_Citations),
    y = Total_Citations
  )
) +
  geom_col(
    fill = "steelblue",
    width = 0.65
  ) +
  geom_text(
    aes(label = Total_Citations),
    hjust = -0.2
  ) +
  coord_flip() +
  scale_x_discrete(
    labels = function(x) {
      stringr::str_wrap(x, width = 45)
    }
  ) +
  scale_y_continuous(
    expand = expansion(mult = c(0, 0.15))
  ) +
  labs(
    title = "Most Cited Sources",
    subtitle = "Recorded citations of documents in the corpus",
    x = NULL,
    y = "Total recorded citations"
  ) +
  theme_minimal(base_size = 11)

print(source_impact_plot)

# 10.5.9 Export figures and validation

source_plots <- list(
  Most_Productive_Sources = source_productivity_plot,
  Source_Productivity_Distribution = source_distribution_plot,
  Most_Cited_Sources = source_impact_plot
)

for (plot_name in names(source_plots)) {
  plot_height <- if (
    plot_name == "Most_Cited_Sources"
  ) 8 else 5
  ggsave(
    filename = file.path(
      figures_dir,
      paste0(plot_name, ".png")
    ),
    plot = source_plots[[plot_name]],
    width = 9,
    height = plot_height,
    dpi = 300,
    bg = "white"
  )
  ggsave(
    filename = file.path(
      figures_dir,
      paste0(plot_name, ".pdf")
    ),
    plot = source_plots[[plot_name]],
    width = 9,
    height = plot_height,
    bg = "white"
  )
}

write.csv(
  source_distribution,
  file.path(
    tables_dir,
    "Source_Productivity_Distribution.csv"
  ),
  row.names = FALSE
)

expected_source_figures <- c(
  paste0(names(source_plots), ".png"),
  paste0(names(source_plots), ".pdf")
)

stopifnot(
  all(
    file.exists(
      file.path(
        figures_dir,
        expected_source_figures
      )
    )
  ),
  sum(source_distribution$Number_Of_Sources) == 65,
  nrow(productive_sources) == 4,
  sum(productive_sources$Publications) == 12
)

cat("\nSource analysis completed successfully.\n")

# 10.6 Most Relevant Authors

# 10.6.1 Author frequency

author_list <- lapply(
  strsplit(M$AU, ";"),
  function(x) unique(trimws(x))
)

author_frequency <- sort(
  table(unlist(author_list)),
  decreasing = TRUE
)

author_productivity <- data.frame(
  Author = names(author_frequency),
  Publications = as.integer(author_frequency)
)

print(head(author_productivity, 20))

nrow(author_productivity)

sum(author_productivity$Publications)

table(author_productivity$Publications)

# 10.6.2 Identify recurring authors

recurring_authors <- subset(
  author_productivity,
  Publications > 1
)

print(recurring_authors)

nrow(recurring_authors)

# 10.6.3 Verify author identities

author_identity_check <- do.call(
  rbind,
  lapply(
    recurring_authors$Author,
    function(author) {
      indices <- which(
        vapply(
          author_list,
          function(x) author %in% x,
          logical(1)
        )
      )
      data.frame(
        Author = author,
        Document_Index = indices,
        Title = M$TI[indices],
        Year = M$PY[indices],
        Full_Author_Names = M$AF[indices],
        Author_IDs = M$Author.s..ID[indices],
        Affiliations = M$C1[indices],
        Institutions = M$AU_UN[indices],
        DOI = M$DI[indices],
        Database = M$DB[indices]
      )
    }
  )
)

rownames(author_identity_check) <- NULL

print(author_identity_check)

# 10.6.4 Export author identity report

write.csv(
  author_identity_check,
  file.path(
    tables_dir,
    "Author_Identity_Check.csv"
  ),
  row.names = FALSE,
  fileEncoding = "UTF-8"
)

print(
  author_identity_check[
    , c(
      "Author",
      "Full_Author_Names",
      "Author_IDs",
      "Database"
    )
  ]
)

file.exists(
  file.path(
    tables_dir,
    "Author_Identity_Check.csv"
  )
)

# 10.6.5 Inspect duplicate author labels within documents

author_list_raw <- lapply(
  strsplit(M$AU, ";"),
  function(x) trimws(x)
)

duplicate_author_indices <- which(
  vapply(
    author_list_raw,
    function(x) anyDuplicated(x) > 0,
    logical(1)
  )
)

print(duplicate_author_indices)

duplicate_author_report <- data.frame(
  Document_Index = duplicate_author_indices,
  Title = M$TI[duplicate_author_indices],
  Authors = M$AU[duplicate_author_indices],
  Full_Author_Names = M$AF[duplicate_author_indices],
  Author_IDs = M$Author.s..ID[duplicate_author_indices],
  Database = M$DB[duplicate_author_indices]
)

print(duplicate_author_report)

sum(lengths(author_list_raw))

sum(lengths(author_list))

sum(lengths(author_list_raw)) -
  sum(lengths(author_list))

write.csv(
  duplicate_author_report,
  file.path(
    tables_dir,
    "Duplicate_Author_Labels.csv"
  ),
  row.names = FALSE,
  fileEncoding = "UTF-8"
)

# 10.6.6 Author identity disambiguation

# 10.6.6.1 Define author corrections

author_identity_corrections <- data.frame(
  Document_Index = c(
    21, 44, 44, 48,
    12, 12,
    1, 23,
    37, 44
  ),
  Scopus_ID = c(
    "58366542900",
    "57221102842",
    "59718020000",
    "57209569655",
    "57866310200",
    "58067689500",
    "57947268500",
    "57218941034",
    "57199918775",
    "58835906400"
  ),
  Original_Author = c(
    rep("KUMAR A", 4),
    rep("LI Y", 2),
    rep("CHEN J", 2),
    rep("SHARMA V", 2)
  ),
  Corrected_Author = c(
    "KUMAR AMAN",
    "KUMAR ANANT",
    "KUMAR ASHISH",
    "KUMAR ANKIT",
    "LI YASHI",
    "LI YUXUAN",
    "CHEN JIAN 57947268500",
    "CHEN JIAN 57218941034",
    "SHARMA VINEY",
    "SHARMA VANDANA"
  )
)

print(author_identity_corrections)

# 10.6.6.2 Apply author corrections

M_author_corrected <- M

for (i in seq_len(nrow(author_identity_corrections))) {
  correction <- author_identity_corrections[i, ]
  doc <- correction$Document_Index
  document_authors <- trimws(
    strsplit(M_author_corrected$AU[doc], ";")[[1]]
  )
  document_ids <- trimws(
    strsplit(M_author_corrected$Author.s..ID[doc], ";")[[1]]
  )
  stopifnot(
    length(document_authors) == length(document_ids)
  )
  position <- which(
    document_ids == correction$Scopus_ID
  )
  stopifnot(
    length(position) == 1,
    document_authors[position] ==
      correction$Original_Author
  )
  document_authors[position] <-
    correction$Corrected_Author
  M_author_corrected$AU[doc] <- paste(
    document_authors,
    collapse = ";"
  )
}

# 10.6.6.3 Validate corrected author identities

corrected_author_list <- lapply(
  strsplit(M_author_corrected$AU, ";"),
  function(x) trimws(x)
)

corrected_author_frequency <- sort(
  table(unlist(corrected_author_list)),
  decreasing = TRUE
)

# Number of publications
nrow(M_author_corrected)

# Number of author appearances
sum(lengths(corrected_author_list))

# Number of distinct author labels
length(corrected_author_frequency)

# Documents containing duplicate author labels
which(
  vapply(
    corrected_author_list,
    function(x) anyDuplicated(x) > 0,
    logical(1)
  )
)

# Authors appearing in multiple publications
corrected_author_frequency[
  corrected_author_frequency > 1
]

# 10.6.6.4 Validate document integrity

unchanged_fields <- setdiff(names(M), "AU")

stopifnot(
  nrow(M_author_corrected) == 73,
  sum(lengths(corrected_author_list)) == 292,
  length(corrected_author_frequency) == 291,
  all(
    vapply(
      corrected_author_list,
      function(x) anyDuplicated(x) == 0,
      logical(1)
    )
  ),
  identical(
    M_author_corrected[, unchanged_fields],
    M[, unchanged_fields]
  )
)

cat("\nAuthor identity correction completed successfully.\n")

# 10.6.7 Save author identity corrections

# 10.6.7.1 Create correction summary

author_correction_summary <- data.frame(
  Indicator = c(
    "Publications",
    "Author appearances",
    "Distinct author labels",
    "Documents with duplicate author labels",
    "Author labels with multiple appearances"
  ),
  Before = c(
    nrow(M),
    sum(lengths(author_list_raw)),
    length(unique(unlist(author_list_raw))),
    length(duplicate_author_indices),
    sum(table(unlist(author_list_raw)) > 1)
  ),
  After = c(
    nrow(M_author_corrected),
    sum(lengths(corrected_author_list)),
    length(corrected_author_frequency),
    sum(vapply(
      corrected_author_list,
      function(x) anyDuplicated(x) > 0,
      logical(1)
    )),
    sum(corrected_author_frequency > 1)
  )
)

print(author_correction_summary)

# 10.6.7.2 Export correction reports

author_identity_corrections$Title <-
  M$TI[author_identity_corrections$Document_Index]

author_identity_corrections$Document_ID <-
  M$UT[author_identity_corrections$Document_Index]

write.csv(
  author_identity_corrections,
  file.path(
    tables_dir,
    "Author_Identity_Corrections.csv"
  ),
  row.names = FALSE,
  fileEncoding = "UTF-8"
)

write.csv(
  author_correction_summary,
  file.path(
    tables_dir,
    "Author_Identity_Correction_Summary.csv"
  ),
  row.names = FALSE
)

# 10.6.7.3 Save corrected corpus

corrected_corpus_path <- file.path(
  "Results/10_Final_Corpus",
  "bibliometrix_final_author_corrected.rds"
)

saveRDS(
  M_author_corrected,
  corrected_corpus_path
)

write.csv(
  M_author_corrected,
  "Results/10_Final_Corpus/Final_Bibliometric_Dataset_Author_Corrected.csv",
  row.names = FALSE,
  fileEncoding = "UTF-8"
)

# 10.6.7.4 Validate saved files

expected_correction_files <- c(
  file.path(
    tables_dir,
    "Author_Identity_Corrections.csv"
  ),
  file.path(
    tables_dir,
    "Author_Identity_Correction_Summary.csv"
  ),
  corrected_corpus_path,
  "Results/10_Final_Corpus/Final_Bibliometric_Dataset_Author_Corrected.csv"
)

correction_file_validation <- data.frame(
  File = basename(expected_correction_files),
  Exists = file.exists(expected_correction_files),
  Size_Bytes = file.info(expected_correction_files)$size
)

print(correction_file_validation)

stopifnot(
  all(correction_file_validation$Exists),
  all(correction_file_validation$Size_Bytes > 0),
  identical(
    readRDS(corrected_corpus_path),
    M_author_corrected
  )
)

cat("\nCorrected corpus saved successfully.\n")

# 10.6.7.5 Update working corpus

M <- M_author_corrected

table(M$DB)

length(unique(extract_terms(M$AU)))

# 10.6.8 Recalculate affected bibliometric indicators

# 10.6.8.1 Recalculate bibliometric analysis

results_corrected <- biblioAnalysis(
  M,
  sep = ";"
)

S_corrected <- summary(
  object = results_corrected,
  k = 10,
  pause = FALSE
)

# 10.6.8.2 Recalculate author indicators

authors <- extract_terms(M$AU)

authors_per_document <- lengths(
  strsplit(M$AU, ";")
)

author_indicators <- data.frame(
  Indicator = c(
    "Distinct author labels",
    "Author appearances",
    "Single-authored documents",
    "Multi-authored documents",
    "Mean authors per document",
    "Documents per distinct author",
    "Authors with one publication",
    "Authors with multiple publications"
  ),
  Value = c(
    length(unique(authors)),
    length(authors),
    sum(authors_per_document == 1),
    sum(authors_per_document > 1),
    round(mean(authors_per_document), 3),
    round(nrow(M) / length(unique(authors)), 3),
    sum(table(authors) == 1),
    sum(table(authors) > 1)
  )
)

print(author_indicators)

# 10.6.8.3 Update main information table

main_information_corrected <- main_information

print(main_information_corrected)

author_indicator_index <- grep(
  "^distinct author (identifiers|labels)$",
  main_information_corrected$Indicator,
  ignore.case = TRUE
)

stopifnot(
  length(author_indicator_index) == 1
)

main_information_corrected$Value[
  author_indicator_index
] <- length(unique(authors))
main_information_corrected$Indicator[author_indicator_index] <- "Distinct author labels"

print(main_information_corrected)

# 10.6.8.4 Export updated results

write.csv(
  author_indicators,
  file.path(
    tables_dir,
    "Author_Indicators.csv"
  ),
  row.names = FALSE
)

write.csv(
  main_information_corrected,
  file.path(
    tables_dir,
    "Main_Information_Corrected.csv"
  ),
  row.names = FALSE
)

saveRDS(
  results_corrected,
  file.path(
    quantitative_dir,
    "Bibliometric_Analysis_Corrected.rds"
  )
)

saveRDS(
  S_corrected,
  file.path(
    quantitative_dir,
    "Bibliometric_Summary_Corrected.rds"
  )
)

capture.output(
  print(S_corrected),
  file = file.path(
    quantitative_dir,
    "Bibliometric_Summary_Corrected.txt"
  )
)

# 10.6.8.5 Validate updated results

stopifnot(
  length(unique(authors)) == 291,
  length(authors) == 292,
  sum(authors_per_document) == 292,
  sum(authors_per_document == 1) == 2,
  sum(table(authors) == 1) == 290,
  sum(table(authors) > 1) == 1
)

expected_updated_files <- c(
  file.path(tables_dir, "Author_Indicators.csv"),
  file.path(tables_dir, "Main_Information_Corrected.csv"),
  file.path(quantitative_dir, "Bibliometric_Analysis_Corrected.rds"),
  file.path(quantitative_dir, "Bibliometric_Summary_Corrected.rds"),
  file.path(quantitative_dir, "Bibliometric_Summary_Corrected.txt")
)

updated_file_validation <- data.frame(
  File = basename(expected_updated_files),
  Exists = file.exists(expected_updated_files),
  Size_Bytes = file.info(expected_updated_files)$size
)

print(updated_file_validation)

stopifnot(
  all(updated_file_validation$Exists),
  all(updated_file_validation$Size_Bytes > 0)
)

# Update working analysis objects

results <- results_corrected
S <- S_corrected
main_information <- main_information_corrected

cat("\nBibliometric indicators updated successfully.\n")

# 10.6.9 Author productivity and fractional counting

author_list <- lapply(
  strsplit(M$AU, ";"),
  function(x) unique(trimws(x))
)

author_contributions <- do.call(
  rbind,
  lapply(seq_len(nrow(M)), function(i) {
    document_authors <- author_list[[i]]
    data.frame(
      Author = document_authors,
      Document_ID = M$UT[i],
      Year = M$PY[i],
      Full_Count = 1,
      Fractional_Count = 1 / length(document_authors)
    )
  })
)

author_productivity <- aggregate(
  cbind(Full_Count, Fractional_Count) ~ Author,
  data = author_contributions,
  FUN = sum
)

author_productivity <- author_productivity[
  order(
    -author_productivity$Full_Count,
    -author_productivity$Fractional_Count,
    author_productivity$Author
  ),
]

rownames(author_productivity) <- NULL

print(head(author_productivity, 15))

sum(author_productivity$Full_Count)

sum(author_productivity$Fractional_Count)

nrow(author_productivity)

# 10.6.10 Author productivity distribution

author_distribution <- as.data.frame(
  table(author_productivity$Full_Count)
)

names(author_distribution) <- c(
  "Publications_Per_Author",
  "Number_Of_Authors"
)

author_distribution$Percentage <- round(
  author_distribution$Number_Of_Authors /
    nrow(author_productivity) * 100,
  2
)

print(author_distribution)

# 10.6.11 Visualization and export

author_distribution_plot <- ggplot(
  author_distribution,
  aes(
    x = Publications_Per_Author,
    y = Number_Of_Authors
  )
) +
  geom_col(
    fill = "#35618D",
    width = 0.6
  ) +
  geom_text(
    aes(label = Number_Of_Authors),
    vjust = -0.5
  ) +
  scale_y_continuous(
    expand = expansion(mult = c(0, 0.12))
  ) +
  labs(
    title = "Author Productivity Distribution",
    x = "Publications per Author",
    y = "Number of Authors"
  ) +
  theme_bibliometric

print(author_distribution_plot)

ggsave(
  file.path(
    figures_dir,
    "Author_Productivity_Distribution.pdf"
  ),
  plot = author_distribution_plot,
  width = 7,
  height = 4,
  bg = "white"
)

ggsave(
  file.path(
    figures_dir,
    "Author_Productivity_Distribution.png"
  ),
  plot = author_distribution_plot,
  width = 7,
  height = 4,
  dpi = 300,
  bg = "white"
)

write.csv(
  author_productivity,
  file.path(tables_dir, "Author_Productivity.csv"),
  row.names = FALSE,
  fileEncoding = "UTF-8"
)

write.csv(
  author_distribution,
  file.path(
    tables_dir,
    "Author_Productivity_Distribution.csv"
  ),
  row.names = FALSE
)

stopifnot(
  nrow(author_productivity) == 291,
  sum(author_productivity$Full_Count) == 292,
  isTRUE(all.equal(
    sum(author_productivity$Fractional_Count),
    73
  )),
  sum(author_distribution$Number_Of_Authors) == 291
)

cat("\nAuthor analysis completed successfully.\n")

# 10.7 Most Relevant Institutions

# 10.7.1 Institution productivity

institution_list <- lapply(
  strsplit(M$AU_UN, ";"),
  function(x) unique(trimws(x))
)

institution_frequency <- sort(
  table(unlist(institution_list)),
  decreasing = TRUE
)

institution_productivity <- data.frame(
  Institution = names(institution_frequency),
  Publications = as.integer(institution_frequency)
)

institution_productivity$Percentage <- round(
  institution_productivity$Publications /
    nrow(M) * 100,
  2
)

institution_productivity$Rank <- rank(
  -institution_productivity$Publications,
  ties.method = "min"
)

print(head(institution_productivity, 15))

nrow(institution_productivity)

sum(institution_productivity$Publications)

# 10.7.2 Institution productivity distribution

institution_distribution <- as.data.frame(
  table(institution_productivity$Publications)
)

names(institution_distribution) <- c(
  "Publications_Per_Institution",
  "Number_Of_Institutions"
)

institution_distribution$Percentage <- round(
  institution_distribution$Number_Of_Institutions /
    nrow(institution_productivity) * 100,
  2
)

print(institution_distribution)

institution_summary <- data.frame(
  Indicator = c(
    "Distinct institutions",
    "Institution-document appearances",
    "Institutions with one publication",
    "Institutions with multiple publications",
    "Mean institutions per document",
    "Documents with multiple institutions"
  ),
  Value = c(
    nrow(institution_productivity),
    sum(institution_productivity$Publications),
    sum(institution_productivity$Publications == 1),
    sum(institution_productivity$Publications > 1),
    round(mean(lengths(institution_list)), 2),
    sum(lengths(institution_list) > 1)
  )
)

print(institution_summary)

# 10.7.3 Most relevant institutions visualization

productive_institutions <- subset(
  institution_productivity,
  Publications > 1
)

institution_plot <- ggplot(
  productive_institutions,
  aes(
    x = reorder(Institution, Publications),
    y = Publications
  )
) +
  geom_col(
    fill = "#35618D",
    width = 0.65
  ) +
  geom_text(
    aes(label = Publications),
    hjust = -0.3
  ) +
  coord_flip() +
  scale_x_discrete(
    labels = function(x) stringr::str_wrap(x, width = 35)
  ) +
  scale_y_continuous(
    breaks = 0:4,
    expand = expansion(mult = c(0, 0.15))
  ) +
  labs(
    title = "Most Productive Institutions",
    subtitle = "Institutions with at least two publications",
    x = NULL,
    y = "Number of Publications"
  ) +
  theme_bibliometric

print(institution_plot)

# 10.7.4 Export results

write.csv(
  institution_productivity,
  file.path(tables_dir, "Institution_Productivity.csv"),
  row.names = FALSE,
  fileEncoding = "UTF-8"
)

write.csv(
  institution_distribution,
  file.path(tables_dir, "Institution_Productivity_Distribution.csv"),
  row.names = FALSE
)

write.csv(
  institution_summary,
  file.path(tables_dir, "Institution_Summary.csv"),
  row.names = FALSE
)

ggsave(
  file.path(figures_dir, "Most_Productive_Institutions.pdf"),
  plot = institution_plot,
  width = 9,
  height = 5,
  bg = "white"
)

ggsave(
  file.path(figures_dir, "Most_Productive_Institutions.png"),
  plot = institution_plot,
  width = 9,
  height = 5,
  dpi = 300,
  bg = "white"
)

stopifnot(
  nrow(institution_productivity) == 109,
  sum(institution_productivity$Publications) == 119,
  nrow(productive_institutions) == 7,
  sum(institution_distribution$Number_Of_Institutions) == 109
)

cat("\nInstitution analysis completed successfully.\n")

# 10.8 Most Relevant Keywords

# 10.8.1 Author keyword frequencies

keyword_list <- lapply(
  M$DE,
  function(x) {
    if (is.na(x) || trimws(x) == "") {
      return(character(0))
    }
    terms <- trimws(
      unlist(strsplit(x, ";"))
    )
    unique(terms[terms != ""])
  }
)

keyword_frequency <- sort(
  table(unlist(keyword_list)),
  decreasing = TRUE
)

keyword_productivity <- data.frame(
  Keyword = names(keyword_frequency),
  Publications = as.integer(keyword_frequency)
)

keyword_productivity$Percentage <- round(
  keyword_productivity$Publications /
    nrow(M) * 100,
  2
)

keyword_productivity$Rank <- rank(
  -keyword_productivity$Publications,
  ties.method = "min"
)

print(head(keyword_productivity, 20))

nrow(keyword_productivity)

sum(keyword_productivity$Publications)

# 10.8.2 Keyword coverage and distribution

keywords_per_document <- lengths(keyword_list)

keyword_summary <- data.frame(
  Indicator = c(
    "Total documents",
    "Documents with author keywords",
    "Documents without author keywords",
    "Author keyword coverage (%)",
    "Distinct author keywords",
    "Total keyword occurrences",
    "Mean keywords per document",
    "Mean keywords per document with keywords",
    "Keywords occurring once",
    "Keywords occurring multiple times"
  ),
  Value = c(
    nrow(M),
    sum(keywords_per_document > 0),
    sum(keywords_per_document == 0),
    round(
      mean(keywords_per_document > 0) * 100,
      2
    ),
    nrow(keyword_productivity),
    sum(keyword_productivity$Publications),
    round(mean(keywords_per_document), 2),
    round(
      mean(
        keywords_per_document[
          keywords_per_document > 0
        ]
      ),
      2
    ),
    sum(keyword_productivity$Publications == 1),
    sum(keyword_productivity$Publications > 1)
  )
)

print(keyword_summary)

keyword_distribution <- as.data.frame(
  table(keyword_productivity$Publications)
)

names(keyword_distribution) <- c(
  "Publications_Per_Keyword",
  "Number_Of_Keywords"
)

keyword_distribution$Percentage <- round(
  keyword_distribution$Number_Of_Keywords /
    nrow(keyword_productivity) * 100,
  2
)

print(keyword_distribution)

stopifnot(
  nrow(keyword_productivity) == 135,
  sum(keyword_productivity$Publications) == 366,
  sum(keywords_per_document > 0) == 70,
  sum(keywords_per_document == 0) == 3,
  sum(keyword_distribution$Number_Of_Keywords) == 135
)

cat("\nAuthor keyword analysis validated successfully.\n")

# 10.8.3 Indexed keyword frequencies

# 10.8.3.1 Extract indexed keywords

indexed_keyword_list <- lapply(
  M$ID,
  function(x) {
    if (is.na(x) || trimws(x) == "") {
      return(character(0))
    }
    terms <- trimws(
      unlist(strsplit(x, ";"))
    )
    unique(terms[terms != ""])
  }
)

indexed_keyword_frequency <- sort(
  table(unlist(indexed_keyword_list)),
  decreasing = TRUE
)

indexed_keyword_productivity <- data.frame(
  Keyword = names(indexed_keyword_frequency),
  Publications = as.integer(indexed_keyword_frequency)
)

indexed_keyword_productivity$Percentage <- round(
  indexed_keyword_productivity$Publications /
    nrow(M) * 100,
  2
)

indexed_keyword_productivity$Rank <- rank(
  -indexed_keyword_productivity$Publications,
  ties.method = "min"
)

print(head(indexed_keyword_productivity, 20))

nrow(indexed_keyword_productivity)

sum(indexed_keyword_productivity$Publications)

# 10.8.3.2 Indexed keyword coverage

indexed_keywords_per_document <- lengths(
  indexed_keyword_list
)

indexed_keyword_summary <- data.frame(
  Indicator = c(
    "Total documents",
    "Documents with indexed keywords",
    "Documents without indexed keywords",
    "Indexed keyword coverage (%)",
    "Distinct indexed keywords",
    "Total indexed keyword occurrences",
    "Mean indexed keywords per document",
    "Mean indexed keywords per document with keywords",
    "Indexed keywords occurring once",
    "Indexed keywords occurring multiple times"
  ),
  Value = c(
    nrow(M),
    sum(indexed_keywords_per_document > 0),
    sum(indexed_keywords_per_document == 0),
    round(
      mean(indexed_keywords_per_document > 0) * 100,
      2
    ),
    nrow(indexed_keyword_productivity),
    sum(indexed_keyword_productivity$Publications),
    round(mean(indexed_keywords_per_document), 2),
    round(
      mean(
        indexed_keywords_per_document[
          indexed_keywords_per_document > 0
        ]
      ),
      2
    ),
    sum(indexed_keyword_productivity$Publications == 1),
    sum(indexed_keyword_productivity$Publications > 1)
  )
)

print(indexed_keyword_summary)

# 10.8.3.3 Compare keyword metadata coverage

keyword_coverage <- data.frame(
  Database = M$DB,
  Author_Keywords = keywords_per_document > 0,
  Indexed_Keywords = indexed_keywords_per_document > 0
)

table(
  keyword_coverage$Database,
  keyword_coverage$Author_Keywords
)

table(
  keyword_coverage$Database,
  keyword_coverage$Indexed_Keywords
)

table(
  Author_Keywords = keyword_coverage$Author_Keywords,
  Indexed_Keywords = keyword_coverage$Indexed_Keywords
)

# 10.8.3.4 Validate indexed keyword analysis

stopifnot(
  nrow(indexed_keyword_productivity) == 346,
  sum(indexed_keywords_per_document > 0) == 59,
  sum(indexed_keywords_per_document == 0) == 14,
  sum(indexed_keyword_productivity$Publications) ==
    sum(indexed_keywords_per_document)
)

cat("\nIndexed keyword analysis validated successfully.\n")

# 10.8.4 Author keyword analysis by database

# 10.8.4.1 Calculate keyword frequencies by database

keyword_by_database <- do.call(
  rbind,
  lapply(
    seq_len(nrow(M)),
    function(i) {
      terms <- keyword_list[[i]]
      if (length(terms) == 0) {
        return(NULL)
      }
      data.frame(
        Document_Index = i,
        Keyword = terms,
        Database = M$DB[i]
      )
    }
  )
)

table(keyword_by_database$Database)

# 10.8.4.2 Create database comparison table

keyword_database_comparison <- as.data.frame.matrix(
  table(
    keyword_by_database$Keyword,
    keyword_by_database$Database
  )
)

keyword_database_comparison$Keyword <-
  rownames(keyword_database_comparison)

rownames(keyword_database_comparison) <- NULL

keyword_database_comparison <-
  keyword_database_comparison[
    , c("Keyword", "SCOPUS", "IEEE Xplore")
  ]

keyword_database_comparison$Total <-
  keyword_database_comparison$SCOPUS +
  keyword_database_comparison[["IEEE Xplore"]]

keyword_database_comparison <-
  keyword_database_comparison[
    order(
      -keyword_database_comparison$Total,
      keyword_database_comparison$Keyword
    ),
  ]

rownames(keyword_database_comparison) <- NULL

print(head(keyword_database_comparison, 20))

# 10.8.4.3 Calculate relative keyword frequencies

keyword_database_comparison$Scopus_Percentage <-
  round(
    keyword_database_comparison$SCOPUS /
      sum(M$DB == "SCOPUS") * 100,
    2
  )

keyword_database_comparison$IEEE_Percentage <-
  round(
    keyword_database_comparison[["IEEE Xplore"]] /
      sum(M$DB == "IEEE Xplore") * 100,
    2
  )

print(head(keyword_database_comparison, 20))

# 10.8.4.4 Shared and exclusive keywords

keyword_database_comparison$Presence <- ifelse(
  keyword_database_comparison$SCOPUS > 0 &
    keyword_database_comparison[["IEEE Xplore"]] > 0,
  "Both databases",
  ifelse(
    keyword_database_comparison$SCOPUS > 0,
    "Scopus only",
    "IEEE Xplore only"
  )
)

keyword_database_overlap <- as.data.frame(
  table(keyword_database_comparison$Presence)
)

names(keyword_database_overlap) <- c(
  "Presence",
  "Number_Of_Keywords"
)

keyword_database_overlap$Percentage <- round(
  keyword_database_overlap$Number_Of_Keywords /
    nrow(keyword_database_comparison) * 100,
  2
)

print(keyword_database_overlap)

# Keywords contributed exclusively by IEEE Xplore

ieee_exclusive_keywords <- subset(
  keyword_database_comparison,
  Presence == "IEEE Xplore only"
)

print(ieee_exclusive_keywords)

# 10.8.4.5 Validate database keyword analysis

stopifnot(
  nrow(keyword_by_database) == 366,
  nrow(keyword_database_comparison) == 135,
  sum(keyword_database_comparison$Total) == 366,
  sum(keyword_database_overlap$Number_Of_Keywords) == 135,
  all(
    keyword_database_comparison$Total ==
      as.integer(
        keyword_frequency[
          keyword_database_comparison$Keyword
        ]
      )
  )
)

cat(
  "\nKeyword analysis by database validated successfully.\n"
)

# 10.8.5 Export keyword analysis results

# 10.8.5.1 Export keyword frequency tables

write.csv(
  keyword_productivity,
  file.path(
    tables_dir,
    "Author_Keyword_Frequencies.csv"
  ),
  row.names = FALSE
)

write.csv(
  indexed_keyword_productivity,
  file.path(
    tables_dir,
    "Indexed_Keyword_Frequencies.csv"
  ),
  row.names = FALSE
)

# 10.8.5.2 Export keyword summaries

write.csv(
  keyword_summary,
  file.path(
    tables_dir,
    "Author_Keyword_Summary.csv"
  ),
  row.names = FALSE
)

write.csv(
  indexed_keyword_summary,
  file.path(
    tables_dir,
    "Indexed_Keyword_Summary.csv"
  ),
  row.names = FALSE
)

# 10.8.5.3 Export database comparison results

write.csv(
  keyword_by_database,
  file.path(
    tables_dir,
    "Keyword_Document_Associations.csv"
  ),
  row.names = FALSE
)

write.csv(
  keyword_database_comparison,
  file.path(
    tables_dir,
    "Keyword_Database_Comparison.csv"
  ),
  row.names = FALSE
)

write.csv(
  keyword_database_overlap,
  file.path(
    tables_dir,
    "Keyword_Database_Overlap.csv"
  ),
  row.names = FALSE
)

write.csv(
  ieee_exclusive_keywords,
  file.path(
    tables_dir,
    "IEEE_Exclusive_Keywords.csv"
  ),
  row.names = FALSE
)

# 10.8.5.4 Export keyword coverage

keyword_coverage_summary <- do.call(
  rbind,
  lapply(
    split(keyword_coverage, keyword_coverage$Database),
    function(documents) {
      data.frame(
        Database = unique(documents$Database),
        Publications = nrow(documents),
        Documents_With_DE =
          sum(documents$Author_Keywords),
        Documents_Without_DE =
          sum(!documents$Author_Keywords),
        DE_Coverage = round(
          mean(documents$Author_Keywords) * 100,
          2
        ),
        Documents_With_ID =
          sum(documents$Indexed_Keywords),
        Documents_Without_ID =
          sum(!documents$Indexed_Keywords),
        ID_Coverage = round(
          mean(documents$Indexed_Keywords) * 100,
          2
        )
      )
    }
  )
)

rownames(keyword_coverage_summary) <- NULL

print(keyword_coverage_summary)

write.csv(
  keyword_coverage_summary,
  file.path(
    tables_dir,
    "Keyword_Coverage_By_Database.csv"
  ),
  row.names = FALSE
)

# 10.8.5.5 Validate exported files

expected_keyword_files <- file.path(
  tables_dir,
  c(
    "Author_Keyword_Frequencies.csv",
    "Indexed_Keyword_Frequencies.csv",
    "Author_Keyword_Summary.csv",
    "Indexed_Keyword_Summary.csv",
    "Keyword_Document_Associations.csv",
    "Keyword_Database_Comparison.csv",
    "Keyword_Database_Overlap.csv",
    "IEEE_Exclusive_Keywords.csv",
    "Keyword_Coverage_By_Database.csv"
  )
)

keyword_file_validation <- data.frame(
  File = basename(expected_keyword_files),
  Exists = file.exists(expected_keyword_files),
  Size_Bytes = file.info(expected_keyword_files)$size
)

print(keyword_file_validation)

stopifnot(
  all(keyword_file_validation$Exists),
  all(keyword_file_validation$Size_Bytes > 0),
  sum(keyword_coverage_summary$Publications) == 73,
  sum(keyword_coverage_summary$Documents_With_DE) == 70,
  sum(keyword_coverage_summary$Documents_With_ID) == 59
)

cat(
  "\nKeyword analysis tables exported successfully.\n"
)

# 10.8.6 Keyword visualizations

# 10.8.6.1 Most frequent author keywords

top_author_keywords <- data.frame(
  Keyword = names(keyword_frequency),
  Publications = as.integer(keyword_frequency)
)

top_author_keywords <- subset(
  top_author_keywords,
  Publications >= 4
)

author_keyword_plot <- ggplot(
  top_author_keywords,
  aes(
    x = reorder(Keyword, Publications),
    y = Publications
  )
) +
  geom_col(fill = "#35618D") +
  geom_text(
    aes(label = Publications),
    hjust = -0.2,
    size = 3.5
  ) +
  coord_flip() +
  scale_y_continuous(
    expand = expansion(mult = c(0, 0.12))
  ) +
  labs(
    title = "Most Frequent Author Keywords",
    subtitle = "Normalized author keywords occurring in at least 4 publications",
    x = NULL,
    y = "Number of publications"
  ) +
  theme_bibliometric

print(author_keyword_plot)

# 10.8.6.2 Most frequent indexed keywords

indexed_frequency_plot_data <- sort(
  table(extract_terms(M$ID)),
  decreasing = TRUE
)

top_indexed_keywords <- data.frame(
  Keyword = names(indexed_frequency_plot_data),
  Publications = as.integer(indexed_frequency_plot_data)
)

indexed_threshold <- top_indexed_keywords$Publications[15]

top_indexed_keywords <- subset(
  top_indexed_keywords,
  Publications >= indexed_threshold
)

indexed_keyword_plot <- ggplot(
  top_indexed_keywords,
  aes(
    x = reorder(Keyword, Publications),
    y = Publications
  )
) +
  geom_col(fill = "#35618D") +
  geom_text(
    aes(label = Publications),
    hjust = -0.2,
    size = 3.5
  ) +
  coord_flip() +
  scale_y_continuous(
    expand = expansion(mult = c(0, 0.12))
  ) +
  labs(
    title = "Most Frequent Indexed Keywords",
    subtitle = "Database-assigned indexing terms",
    x = NULL,
    y = "Number of publications"
  ) +
  theme_bibliometric

print(indexed_keyword_plot)

# 10.8.6.3 Author keyword frequency distribution

keyword_frequency_distribution <- as.data.frame(
  table(as.integer(keyword_frequency))
)

names(keyword_frequency_distribution) <- c(
  "Publications_Per_Keyword",
  "Number_Of_Keywords"
)

keyword_frequency_distribution$Publications_Per_Keyword <-
  as.integer(
    as.character(
      keyword_frequency_distribution$Publications_Per_Keyword
    )
  )

keyword_frequency_distribution$Percentage <- round(
  keyword_frequency_distribution$Number_Of_Keywords /
    length(keyword_frequency) * 100,
  2
)

print(keyword_frequency_distribution)

keyword_distribution_plot <- ggplot(
  keyword_frequency_distribution,
  aes(
    x = factor(Publications_Per_Keyword),
    y = Number_Of_Keywords
  )
) +
  geom_col(fill = "#35618D") +
  geom_text(
    aes(label = Number_Of_Keywords),
    vjust = -0.4,
    size = 3.5
  ) +
  scale_y_continuous(
    expand = expansion(mult = c(0, 0.12))
  ) +
  labs(
    title = "Author Keyword Frequency Distribution",
    x = "Publications per keyword",
    y = "Number of distinct keywords"
  ) +
  theme_bibliometric

print(keyword_distribution_plot)

# 10.8.6.4 Author keyword comparison by database

comparison_keywords <- subset(
  keyword_database_comparison,
  Total >= 7
)

keyword_comparison_plot_data <- rbind(
  data.frame(
    Keyword = comparison_keywords$Keyword,
    Database = "Scopus",
    Percentage = comparison_keywords$Scopus_Percentage,
    Total = comparison_keywords$Total
  ),
  data.frame(
    Keyword = comparison_keywords$Keyword,
    Database = "IEEE Xplore",
    Percentage = comparison_keywords$IEEE_Percentage,
    Total = comparison_keywords$Total
  )
)

keyword_comparison_plot <- ggplot(
  keyword_comparison_plot_data,
  aes(
    x = reorder(Keyword, Total),
    y = Percentage,
    fill = Database
  )
) +
  geom_col(
    position = position_dodge(width = 0.8),
    width = 0.7
  ) +
  coord_flip() +
  scale_fill_manual(
    values = c(
      "Scopus" = "#35618D",
      "IEEE Xplore" = "#E69F00"
    )
  ) +
  labs(
    title = "Author Keyword Comparison by Database",
    subtitle = "Keywords occurring in at least 7 publications overall",
    x = NULL,
    y = "Percentage of publications (%)",
    fill = "Database"
  ) +
  theme_bibliometric

print(keyword_comparison_plot)

# 10.8.6.5 Keyword overlap by database

keyword_overlap_plot <- ggplot(
  keyword_database_overlap,
  aes(
    x = Presence,
    y = Number_Of_Keywords,
    fill = Presence
  )
) +
  geom_col(width = 0.6) +
  geom_text(
    aes(
      label = paste0(
        Number_Of_Keywords,
        " (", Percentage, "%)"
      )
    ),
    vjust = -0.5,
    size = 3.5
  ) +
  scale_fill_manual(
    values = c(
      "Scopus only" = "#35618D",
      "IEEE Xplore only" = "#E69F00",
      "Both databases" = "#669966"
    )
  ) +
  scale_y_continuous(
    expand = expansion(mult = c(0, 0.15))
  ) +
  labs(
    title = "Author Keyword Overlap by Database",
    x = NULL,
    y = "Number of distinct keywords"
  ) +
  theme_bibliometric +
  theme(legend.position = "none")

print(keyword_overlap_plot)

# 10.8.6.6 Export visualizations

keyword_plots <- list(
  Most_Frequent_Author_Keywords = author_keyword_plot,
  Most_Frequent_Indexed_Keywords = indexed_keyword_plot,
  Author_Keyword_Frequency_Distribution = keyword_distribution_plot,
  Author_Keyword_Database_Comparison = keyword_comparison_plot,
  Author_Keyword_Database_Overlap = keyword_overlap_plot
)

for (plot_name in names(keyword_plots)) {
  plot_height <- if (
    plot_name %in% c(
      "Most_Frequent_Author_Keywords",
      "Most_Frequent_Indexed_Keywords"
    )
  ) 8 else 5
  ggsave(
    filename = file.path(
      figures_dir,
      paste0(plot_name, ".pdf")
    ),
    plot = keyword_plots[[plot_name]],
    width = 9,
    height = plot_height,
    bg = "white"
  )
  ggsave(
    filename = file.path(
      figures_dir,
      paste0(plot_name, ".png")
    ),
    plot = keyword_plots[[plot_name]],
    width = 9,
    height = plot_height,
    dpi = 300,
    bg = "white"
  )
}

write.csv(
  keyword_frequency_distribution,
  file.path(
    tables_dir,
    "Author_Keyword_Frequency_Distribution.csv"
  ),
  row.names = FALSE
)

# 10.8.6.7 Validate keyword visualizations

expected_keyword_figures <- file.path(
  figures_dir,
  c(
    paste0(names(keyword_plots), ".pdf"),
    paste0(names(keyword_plots), ".png")
  )
)

keyword_figure_validation <- data.frame(
  File = basename(expected_keyword_figures),
  Exists = file.exists(expected_keyword_figures),
  Size_Bytes = file.info(expected_keyword_figures)$size
)

print(keyword_figure_validation)

stopifnot(
  all(keyword_figure_validation$Exists),
  all(keyword_figure_validation$Size_Bytes > 0),
  sum(
    keyword_frequency_distribution$Number_Of_Keywords
  ) == 135,
  sum(
    keyword_frequency_distribution$Publications_Per_Keyword *
      keyword_frequency_distribution$Number_Of_Keywords
  ) == 366
)

cat("\nKeyword analysis completed successfully.\n")

# 10.9 Keyword Evolution Over Time

# 10.9.1 Build keyword-year dataset

keyword_year_data <- do.call(
  rbind,
  lapply(seq_len(nrow(M)), function(i) {
    keywords <- unique(extract_terms(M$DE[i]))
    if (length(keywords) == 0) {
      return(NULL)
    }
    data.frame(
      Document_ID = M$UT[i],
      Year = M$PY[i],
      Keyword = keywords,
      Database = M$DB[i]
    )
  })
)

rownames(keyword_year_data) <- NULL

table(keyword_year_data$Year)

length(unique(keyword_year_data$Keyword))

length(unique(keyword_year_data$Document_ID))

# 10.9.2 Calculate annual keyword frequencies

keyword_year_matrix <- table(
  Keyword = keyword_year_data$Keyword,
  Year = factor(
    keyword_year_data$Year,
    levels = 2016:2024
  )
)

keyword_year_frequency <- as.data.frame(
  keyword_year_matrix,
  stringsAsFactors = FALSE
)

names(keyword_year_frequency) <- c(
  "Keyword",
  "Year",
  "Publications"
)

keyword_year_frequency$Year <- as.integer(
  as.character(keyword_year_frequency$Year)
)

# 10.9.3 Calculate relative keyword frequencies

annual_keyword_coverage <- data.frame(
  Year = 2016:2024,
  Total_Publications = as.integer(
    table(factor(M$PY, levels = 2016:2024))
  ),
  Documents_With_DE = as.integer(
    table(
      factor(
        M$PY[!is.na(M$DE) & trimws(M$DE) != ""],
        levels = 2016:2024
      )
    )
  )
)

annual_keyword_coverage$Documents_Without_DE <-
  annual_keyword_coverage$Total_Publications -
  annual_keyword_coverage$Documents_With_DE

print(annual_keyword_coverage)

keyword_year_frequency <- merge(
  keyword_year_frequency,
  annual_keyword_coverage,
  by = "Year",
  all.x = TRUE
)

keyword_year_frequency$Relative_Frequency <- ifelse(
  keyword_year_frequency$Documents_With_DE > 0,
  round(
    keyword_year_frequency$Publications /
      keyword_year_frequency$Documents_With_DE * 100,
    2
  ),
  NA_real_
)

# 10.9.4 Validate keyword evolution dataset

stopifnot(
  nrow(keyword_year_data) == 366,
  length(unique(keyword_year_data$Keyword)) == 135,
  length(unique(keyword_year_data$Document_ID)) == 70,
  sum(keyword_year_frequency$Publications) == 366,
  sum(annual_keyword_coverage$Total_Publications) == 73,
  sum(annual_keyword_coverage$Documents_With_DE) == 70,
  nrow(keyword_year_frequency) == 135 * 9,
  all(
    keyword_year_frequency$Publications <=
      keyword_year_frequency$Documents_With_DE
  ),
  all(
    keyword_year_frequency$Relative_Frequency >= 0 &
      keyword_year_frequency$Relative_Frequency <= 100,
    na.rm = TRUE
  )
)

cat("\nKeyword evolution dataset validated successfully.\n")

# 10.9.5 Evolution of most frequent keywords

overall_keyword_frequency <- sort(
  rowSums(keyword_year_matrix),
  decreasing = TRUE
)

top_keyword_names <- names(
  head(overall_keyword_frequency, 10)
)

print(top_keyword_names)

top_keyword_evolution <- subset(
  keyword_year_frequency,
  Keyword %in% top_keyword_names
)

top_keyword_evolution <- top_keyword_evolution[
  order(
    match(
      top_keyword_evolution$Keyword,
      top_keyword_names
    ),
    top_keyword_evolution$Year
  ),
]

rownames(top_keyword_evolution) <- NULL

print(top_keyword_evolution)

keyword_year_matrix[top_keyword_names, ]

# 10.9.6 Evolution of research-relevant algorithms

research_algorithms <- c(
  "LINEAR REGRESSION",
  "MULTIPLE LINEAR REGRESSION",
  "RANDOM FOREST",
  "GRADIENT BOOSTING",
  "GRADIENT BOOSTING REGRESSION TREE",
  "XGBOOST",
  "LIGHTGBM",
  "DECISION TREE",
  "DECISION TREE REGRESSION",
  "K-NEAREST NEIGHBOR",
  "SUPPORT VECTOR MACHINE",
  "SUPPORT VECTOR REGRESSION",
  "NEURAL NETWORKS",
  "LASSO REGRESSION",
  "RIDGE REGRESSION"
)

algorithm_availability <- data.frame(
  Algorithm = research_algorithms,
  Available = research_algorithms %in%
    rownames(keyword_year_matrix)
)

print(algorithm_availability)

available_algorithms <- research_algorithms[
  research_algorithms %in%
    rownames(keyword_year_matrix)
]

algorithm_evolution <- subset(
  keyword_year_frequency,
  Keyword %in% available_algorithms
)

algorithm_evolution <- algorithm_evolution[
  order(
    match(
      algorithm_evolution$Keyword,
      available_algorithms
    ),
    algorithm_evolution$Year
  ),
]

rownames(algorithm_evolution) <- NULL

keyword_year_matrix[available_algorithms, ]

# 10.9.7 Keyword temporal indicators

keyword_temporal_indicators <- do.call(
  rbind,
  lapply(
    split(keyword_year_data, keyword_year_data$Keyword),
    function(documents) {
      data.frame(
        Keyword = unique(documents$Keyword),
        Total_Publications = nrow(documents),
        First_Appearance = min(documents$Year),
        Last_Appearance = max(documents$Year),
        Active_Years = length(unique(documents$Year)),
        Mean_Publication_Year = round(
          mean(documents$Year), 2
        ),
        Median_Publication_Year = median(
          documents$Year
        ),
        Publications_2022 = sum(
          documents$Year == 2022
        ),
        Publications_2023 = sum(
          documents$Year == 2023
        ),
        Publications_2024 = sum(
          documents$Year == 2024
        )
      )
    }
  )
)

rownames(keyword_temporal_indicators) <- NULL

keyword_temporal_indicators <-
  keyword_temporal_indicators[
    order(
      -keyword_temporal_indicators$Total_Publications,
      -keyword_temporal_indicators$Mean_Publication_Year
    ),
  ]

# 10.9.8 Validate temporal indicators

stopifnot(
  nrow(top_keyword_evolution) == 10 * 9,
  nrow(algorithm_evolution) ==
    length(available_algorithms) * 9,
  nrow(keyword_temporal_indicators) == 135,
  sum(
    keyword_temporal_indicators$Total_Publications
  ) == 366,
  all(
    keyword_temporal_indicators$First_Appearance <=
      keyword_temporal_indicators$Last_Appearance
  ),
  all(
    keyword_temporal_indicators$Active_Years >= 1
  )
)

cat("\nKeyword temporal indicators validated successfully.\n")

# 10.9.9 Keyword evolution visualizations

# 10.9.9.1 Most frequent keywords evolution

top_keyword_plot_data <- subset(
  top_keyword_evolution,
  Documents_With_DE > 0
)

top_keyword_plot_data$Keyword <- factor(
  top_keyword_plot_data$Keyword,
  levels = top_keyword_names
)

keyword_evolution_plot <- ggplot(
  top_keyword_plot_data,
  aes(x = Year, y = Publications)
) +
  geom_line(
    color = "#35618D",
    linewidth = 0.9
  ) +
  geom_point(
    color = "#35618D",
    size = 2
  ) +
  facet_wrap(
    ~ Keyword,
    ncol = 2
  ) +
  scale_x_continuous(
    breaks = c(2018, 2020, 2022, 2024)
  ) +
  labs(
    title = "Evolution of Most Frequent Author Keywords",
    x = "Publication year",
    y = "Number of publications"
  ) +
  theme_bibliometric

print(keyword_evolution_plot)

# 10.9.9.2 Research-relevant algorithms evolution

core_algorithms <- c(
  "LINEAR REGRESSION",
  "MULTIPLE LINEAR REGRESSION",
  "RANDOM FOREST",
  "GRADIENT BOOSTING",
  "GRADIENT BOOSTING REGRESSION TREE",
  "XGBOOST",
  "LIGHTGBM"
)

core_algorithm_data <- subset(
  algorithm_evolution,
  Keyword %in% core_algorithms &
    Documents_With_DE > 0
)

algorithm_evolution_plot <- ggplot(
  core_algorithm_data,
  aes(
    x = Year,
    y = Publications,
    color = Keyword,
    group = Keyword
  )
) +
  geom_line(linewidth = 0.9) +
  geom_point(size = 2.5) +
  scale_x_continuous(
    breaks = 2018:2024
  ) +
  labs(
    title = "Temporal Evolution of Selected ML Algorithms",
    x = "Publication year",
    y = "Number of publications",
    color = "Algorithm"
  ) +
  theme_bibliometric +
  guides(
    color = guide_legend(ncol = 2)
  )

print(algorithm_evolution_plot)

# 10.9.9.3 Relative algorithm frequency

relative_algorithm_data <- subset(
  core_algorithm_data,
  Year >= 2021
)

relative_algorithm_plot <- ggplot(
  relative_algorithm_data,
  aes(
    x = Year,
    y = Relative_Frequency,
    color = Keyword,
    group = Keyword
  )
) +
  geom_line(linewidth = 0.9) +
  geom_point(size = 2.5) +
  scale_x_continuous(
    breaks = 2021:2024
  ) +
  scale_y_continuous(
    limits = c(0, 100),
    labels = function(x) paste0(x, "%")
  ) +
  labs(
    title = "Relative Frequency of Selected ML Algorithms",
    x = "Publication year",
    y = "Publications containing the keyword (%)",
    color = "Algorithm"
  ) +
  theme_bibliometric +
  guides(
    color = guide_legend(ncol = 2)
  )

print(relative_algorithm_plot)

# 10.9.9.4 Keyword evolution heatmap

algorithm_order <- names(
  sort(
    rowSums(
      keyword_year_matrix[available_algorithms, ]
    ),
    decreasing = TRUE
  )
)

heatmap_data <- subset(
  algorithm_evolution,
  Year >= 2018
)

heatmap_data$Keyword <- factor(
  heatmap_data$Keyword,
  levels = rev(algorithm_order)
)

heatmap_data$Display_Frequency <- ifelse(
  heatmap_data$Documents_With_DE > 0,
  heatmap_data$Publications,
  NA_real_
)

keyword_heatmap <- ggplot(
  heatmap_data,
  aes(
    x = factor(Year),
    y = Keyword,
    fill = Display_Frequency
  )
) +
  geom_tile(color = "white") +
  geom_text(
    aes(
      label = ifelse(
        is.na(Display_Frequency),
        "-",
        Publications
      )
    ),
    size = 3
  ) +
  scale_fill_gradient(
    low = "#F0F5FA",
    high = "#35618D",
    na.value = "grey80"
  ) +
  labs(
    title = "Temporal Distribution of Machine Learning Algorithms",
    x = "Publication year",
    y = NULL,
    fill = "Publications"
  ) +
  theme_bibliometric +
  theme(
    panel.grid = element_blank()
  )

print(keyword_heatmap)

# 10.9.9.5 Trend topics

trend_topics <- do.call(
  rbind,
  lapply(
    split(
      keyword_year_data,
      keyword_year_data$Keyword
    ),
    function(documents) {
      data.frame(
        Keyword = unique(documents$Keyword),
        Frequency = nrow(documents),
        Q1_Year = as.numeric(
          quantile(documents$Year, 0.25)
        ),
        Median_Year = median(
          documents$Year
        ),
        Q3_Year = as.numeric(
          quantile(documents$Year, 0.75)
        )
      )
    }
  )
)

rownames(trend_topics) <- NULL

trend_topics_selected <- subset(
  trend_topics,
  Frequency >= 4
)

trend_topics_selected <- trend_topics_selected[
  order(
    trend_topics_selected$Median_Year,
    trend_topics_selected$Frequency
  ),
]

trend_topics_selected$Keyword <- factor(
  trend_topics_selected$Keyword,
  levels = trend_topics_selected$Keyword
)

print(trend_topics_selected)

trend_topics_plot <- ggplot(
  trend_topics_selected,
  aes(y = Keyword)
) +
  geom_segment(
    aes(
      x = Q1_Year,
      xend = Q3_Year,
      yend = Keyword
    ),
    color = "#35618D",
    linewidth = 0.8
  ) +
  geom_point(
    aes(
      x = Median_Year,
      size = Frequency
    ),
    color = "#35618D",
    alpha = 0.8
  ) +
  scale_size_area(max_size = 9) +
  scale_x_continuous(
    breaks = 2018:2024
  ) +
  labs(
    title = "Trend Topics Based on Author Keywords",
    subtitle = "Minimum keyword frequency: 4 publications",
    x = "Publication year",
    y = NULL,
    size = "Frequency"
  ) +
  theme_bibliometric

print(trend_topics_plot)

# 10.9.9.6 Improve visualization readability
# 10.9.9.6 Improve visualization readability

# Most frequent keywords evolution

top_keyword_plot_data <- top_keyword_evolution

top_keyword_plot_data$Keyword <- factor(
  top_keyword_plot_data$Keyword,
  levels = top_keyword_names
)

top_keyword_plot_data$Publications[
  top_keyword_plot_data$Documents_With_DE == 0
] <- NA_real_

keyword_evolution_plot <- ggplot(
  top_keyword_plot_data,
  aes(x = Year, y = Publications)
) +
  geom_line(
    color = "#35618D",
    linewidth = 0.9,
    na.rm = TRUE
  ) +
  geom_point(
    color = "#35618D",
    size = 2,
    na.rm = TRUE
  ) +
  facet_wrap(
    ~ Keyword,
    ncol = 2
  ) +
  scale_x_continuous(
    breaks = 2018:2024,
    limits = c(2018, 2024)
  ) +
  scale_y_continuous(
    breaks = seq(0, 20, by = 5)
  ) +
  labs(
    title = "Evolution of Most Frequent Author Keywords",
    x = "Publication year",
    y = "Number of publications"
  ) +
  theme_bibliometric +
  theme(
    strip.text = element_text(size = 9),
    panel.spacing = grid::unit(1, "lines"),
    axis.text = element_text(size = 9)
  )

# Research-relevant algorithms evolution

core_algorithm_data <- subset(
  algorithm_evolution,
  Keyword %in% core_algorithms &
    Year >= 2018
)

core_algorithm_data$Publications[
  core_algorithm_data$Documents_With_DE == 0
] <- NA_real_

algorithm_evolution_plot <- ggplot(
  core_algorithm_data,
  aes(
    x = Year,
    y = Publications,
    color = Keyword,
    group = Keyword
  )
) +
  geom_line(
    linewidth = 0.9,
    na.rm = TRUE
  ) +
  geom_point(
    size = 2.5,
    na.rm = TRUE
  ) +
  scale_x_continuous(
    breaks = 2018:2024
  ) +
  labs(
    title = "Temporal Evolution of ML Algorithms",
    x = "Publication year",
    y = "Number of publications",
    color = NULL
  ) +
  theme_bibliometric +
  guides(
    color = guide_legend(ncol = 2)
  ) +
  theme(
    legend.text = element_text(size = 9),
    legend.position = "bottom"
  )

# Relative algorithm frequency

relative_algorithm_data <- subset(
  core_algorithm_data,
  Year >= 2021
)

relative_algorithm_plot <- ggplot(
  relative_algorithm_data,
  aes(
    x = Year,
    y = Relative_Frequency,
    color = Keyword,
    group = Keyword
  )
) +
  geom_line(linewidth = 0.9) +
  geom_point(size = 2.5) +
  scale_x_continuous(
    breaks = 2021:2024
  ) +
  scale_y_continuous(
    limits = c(0, 100),
    breaks = seq(0, 100, by = 20),
    labels = function(x) paste0(x, "%")
  ) +
  labs(
    title = "Relative Frequency of ML Algorithms",
    subtitle = "Based on publications with available author keywords",
    x = "Publication year",
    y = "Relative frequency (%)",
    color = NULL
  ) +
  theme_bibliometric +
  guides(
    color = guide_legend(ncol = 2)
  ) +
  theme(
    legend.text = element_text(size = 9),
    legend.position = "bottom"
  )

# Keyword evolution heatmap

algorithm_order <- names(
  sort(
    rowSums(
      keyword_year_matrix[available_algorithms, ]
    ),
    decreasing = TRUE
  )
)

heatmap_data <- subset(
  algorithm_evolution,
  Year >= 2018
)

heatmap_data$Keyword <- factor(
  heatmap_data$Keyword,
  levels = rev(algorithm_order)
)

heatmap_data$Display_Frequency <- ifelse(
  heatmap_data$Documents_With_DE > 0,
  heatmap_data$Publications,
  NA_real_
)

keyword_heatmap <- ggplot(
  heatmap_data,
  aes(
    x = factor(Year),
    y = Keyword,
    fill = Display_Frequency
  )
) +
  geom_tile(color = "white") +
  geom_text(
    aes(
      label = ifelse(
        is.na(Display_Frequency),
        "-",
        Publications
      ),
      color = !is.na(Display_Frequency) &
        Display_Frequency >= 10
    ),
    size = 3.5
  ) +
  scale_color_manual(
    values = c(
      "FALSE" = "black",
      "TRUE" = "white"
    ),
    guide = "none"
  ) +
  scale_fill_gradient(
    low = "#F0F5FA",
    high = "#35618D",
    na.value = "grey80"
  ) +
  labs(
    title = "Temporal Distribution of ML Algorithms",
    subtitle = "Grey cells indicate unavailable keyword data",
    x = "Publication year",
    y = NULL,
    fill = "Publications"
  ) +
  theme_bibliometric +
  theme(
    panel.grid = element_blank(),
    axis.text.y = element_text(size = 9),
    axis.text.x = element_text(size = 10)
  )

# Trend topics

trend_topics_plot <- ggplot(
  trend_topics_selected,
  aes(y = Keyword)
) +
  geom_segment(
    aes(
      x = Q1_Year,
      xend = Q3_Year,
      yend = Keyword
    ),
    color = "#35618D",
    linewidth = 0.8
  ) +
  geom_point(
    aes(
      x = Median_Year,
      size = Frequency
    ),
    color = "#35618D",
    alpha = 0.8
  ) +
  scale_size_area(
    max_size = 6,
    breaks = c(5, 10, 20, 30, 40)
  ) +
  scale_x_continuous(
    breaks = 2018:2024
  ) +
  labs(
    title = "Trend Topics Based on Author Keywords",
    subtitle = "Minimum keyword frequency: 4 publications",
    x = "Publication year",
    y = NULL,
    size = "Frequency"
  ) +
  theme_bibliometric +
  theme(
    axis.text.y = element_text(size = 9),
    panel.grid.minor = element_blank(),
    panel.grid.major.y = element_blank()
  )

# Display all updated visualizations

print(keyword_evolution_plot)

print(algorithm_evolution_plot)

print(relative_algorithm_plot)

print(keyword_heatmap)

print(trend_topics_plot)

cat("\nAll five visualizations updated successfully.\n")

# 10.9.10 Export and validation

# 10.9.10.1 Export tables

temporal_tables <- list(
  Keyword_Year_Dataset = keyword_year_data,
  Annual_Keyword_Frequencies = keyword_year_frequency,
  Annual_Keyword_Coverage = annual_keyword_coverage,
  Top_Keyword_Evolution = top_keyword_evolution,
  Algorithm_Availability = algorithm_availability,
  Algorithm_Evolution = algorithm_evolution,
  Keyword_Temporal_Indicators = keyword_temporal_indicators,
  Trend_Topics_All = trend_topics,
  Trend_Topics_Selected = trend_topics_selected
)

for (table_name in names(temporal_tables)) {
  write.csv(
    temporal_tables[[table_name]],
    file.path(
      tables_dir,
      paste0(table_name, ".csv")
    ),
    row.names = FALSE
  )
}

# 10.9.10.2 Export figures

temporal_plots <- list(
  Most_Frequent_Keywords_Evolution = keyword_evolution_plot,
  Research_Algorithms_Evolution = algorithm_evolution_plot,
  Relative_Algorithm_Frequency = relative_algorithm_plot,
  Algorithm_Evolution_Heatmap = keyword_heatmap,
  Trend_Topics = trend_topics_plot
)

plot_dimensions <- data.frame(
  Plot = names(temporal_plots),
  Width = c(10, 10, 10, 11, 10),
  Height = c(10, 6, 6, 7, 9)
)

for (i in seq_along(temporal_plots)) {
  plot_name <- names(temporal_plots)[i]
  ggsave(
    filename = file.path(
      figures_dir,
      paste0(plot_name, ".pdf")
    ),
    plot = temporal_plots[[i]],
    width = plot_dimensions$Width[i],
    height = plot_dimensions$Height[i],
    units = "in",
    bg = "white"
  )
  ggsave(
    filename = file.path(
      figures_dir,
      paste0(plot_name, ".png")
    ),
    plot = temporal_plots[[i]],
    width = plot_dimensions$Width[i],
    height = plot_dimensions$Height[i],
    units = "in",
    dpi = 300,
    bg = "white"
  )
}

# 10.9.10.3 Validate exported results

expected_temporal_tables <- file.path(
  tables_dir,
  paste0(names(temporal_tables), ".csv")
)

expected_temporal_figures <- file.path(
  figures_dir,
  c(
    paste0(names(temporal_plots), ".pdf"),
    paste0(names(temporal_plots), ".png")
  )
)

expected_temporal_files <- c(
  expected_temporal_tables,
  expected_temporal_figures
)

temporal_file_validation <- data.frame(
  File = basename(expected_temporal_files),
  Exists = file.exists(expected_temporal_files),
  Size_Bytes = file.info(expected_temporal_files)$size
)

print(temporal_file_validation)

stopifnot(
  all(temporal_file_validation$Exists),
  all(temporal_file_validation$Size_Bytes > 0),
  length(temporal_tables) == 9,
  length(temporal_plots) == 5,
  nrow(trend_topics) == 135,
  nrow(trend_topics_selected) == 22,
  sum(trend_topics$Frequency) == 366
)

cat("\nKeyword evolution analysis completed successfully.\n")

# 10.10 Quantitative Synthesis

# 10.10.1 Consolidate quantitative indicators

quantitative_synthesis <- data.frame(
  Category = c(
    rep("Corpus", 7),
    rep("Scientific Production", 4),
    rep("Citation Impact", 6),
    rep("Sources", 3),
    rep("Authors", 4),
    rep("Institutions", 3),
    rep("Keywords", 6)
  ),
  Indicator = c(
    # Corpus
    "Total publications",
    "Scopus publications",
    "IEEE Xplore publications",
    "Journal articles",
    "Conference papers",
    "Book chapters",
    "Publication timespan",
    # Scientific production
    "Most productive year",
    "Publications in most productive year",
    "Publications between 2022 and 2024",
    "Percentage of publications between 2022 and 2024",
    # Citation impact
    "Total recorded citations",
    "Mean citations per document with available data",
    "Median citations per document with available data",
    "Maximum citations",
    "Documents with citation data",
    "Documents without citation data",
    # Sources
    "Distinct sources",
    "Sources with one publication",
    "Sources with multiple publications",
    # Authors
    "Distinct author labels",
    "Author appearances",
    "Mean authors per document",
    "Single-authored documents",
    # Institutions
    "Distinct institutions",
    "Institution-document associations",
    "Institutions with multiple publications",
    # Keywords
    "Distinct author keywords",
    "Distinct indexed keywords",
    "Author keyword-document associations",
    "Documents with author keywords",
    "Documents with indexed keywords",
    "Author keyword coverage (%)"
  ),
  Value = c(
    # Corpus
    nrow(M),
    sum(M$DB == "SCOPUS"),
    sum(M$DB == "IEEE Xplore"),
    sum(M$DT == "ARTICLE"),
    sum(M$DT == "CONFERENCE PAPER"),
    sum(M$DT == "BOOK CHAPTER"),
    paste(min(M$PY), max(M$PY), sep = "-"),
    # Scientific production
    annual_production$Year[
      which.max(annual_production$Publications)
    ],
    max(annual_production$Publications),
    sum(M$PY >= 2022 & M$PY <= 2024),
    round(
      mean(M$PY >= 2022 & M$PY <= 2024) * 100,
      2
    ),
    # Citation impact
    sum(M$TC, na.rm = TRUE),
    round(mean(M$TC, na.rm = TRUE), 2),
    median(M$TC, na.rm = TRUE),
    max(M$TC, na.rm = TRUE),
    sum(!is.na(M$TC)),
    sum(is.na(M$TC)),
    # Sources
    length(unique(M$SO)),
    sum(table(M$SO) == 1),
    sum(table(M$SO) > 1),
    # Authors
    length(unique(extract_terms(M$AU))),
    length(extract_terms(M$AU)),
    round(mean(lengths(strsplit(M$AU, ";"))), 2),
    sum(lengths(strsplit(M$AU, ";")) == 1),
    # Institutions
    nrow(institution_productivity),
    sum(institution_productivity$Publications),
    sum(institution_productivity$Publications > 1),
    # Keywords
    nrow(keyword_productivity),
    nrow(indexed_keyword_productivity),
    nrow(keyword_year_data),
    sum(keywords_per_document > 0),
    sum(indexed_keywords_per_document > 0),
    round(mean(keywords_per_document > 0) * 100, 2)
  )
)

print(quantitative_synthesis, row.names = FALSE)

stopifnot(
  nrow(quantitative_synthesis) == 33,
  ncol(quantitative_synthesis) == 3,
  !anyNA(quantitative_synthesis),
  anyDuplicated(quantitative_synthesis$Indicator) == 0
)

cat("\nQuantitative indicators consolidated successfully.\n")

# 10.10.2 Research-Relevant Algorithm Summary

# 10.10.2.1 Define research-relevant algorithms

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

# 10.10.2.2 Identify publications associated
# with each algorithm family

algorithm_presence <- sapply(
  research_algorithm_groups,
  function(algorithm_terms) {
    vapply(
      keyword_list,
      function(document_keywords) {
        any(document_keywords %in% algorithm_terms)
      },
      FUN.VALUE = logical(1)
    )
  }
)

colSums(algorithm_presence)

# 10.10.2.3 Create algorithm summary

research_algorithm_summary <- data.frame(
  Algorithm_Family = names(research_algorithm_groups),
  Publications = as.integer(
    colSums(algorithm_presence)
  )
)

research_algorithm_summary$Percentage_Of_Corpus <-
  round(
    research_algorithm_summary$Publications /
      nrow(M) * 100,
    2
  )

research_algorithm_summary$Percentage_Of_Documents_With_DE <-
  round(
    research_algorithm_summary$Publications /
      sum(keywords_per_document > 0) * 100,
    2
  )

research_algorithm_summary$Rank <- rank(
  -research_algorithm_summary$Publications,
  ties.method = "min"
)

research_algorithm_summary <-
  research_algorithm_summary[
    order(research_algorithm_summary$Rank),
  ]

rownames(research_algorithm_summary) <- NULL

print(research_algorithm_summary)

# 10.10.2.4 Calculate combined algorithm coverage

algorithm_count_per_document <- rowSums(
  algorithm_presence
)

research_algorithm_coverage <- data.frame(
  Indicator = c(
    "Total publications",
    "Publications mentioning at least one target family",
    "Publications mentioning exactly one target family",
    "Publications mentioning exactly two target families",
    "Publications mentioning all three target families",
    "Publications with DE mentioning no target family",
    "Publications without author keywords",
    "Target algorithm coverage (%)"
  ),
  Value = c(
    nrow(M),
    sum(algorithm_count_per_document >= 1),
    sum(algorithm_count_per_document == 1),
    sum(algorithm_count_per_document == 2),
    sum(algorithm_count_per_document == 3),
    sum(
      algorithm_count_per_document == 0 &
        keywords_per_document > 0
    ),
    sum(keywords_per_document == 0),
    round(
      mean(algorithm_count_per_document >= 1) * 100,
      2
    )
  )
)

print(research_algorithm_coverage, row.names = FALSE)

stopifnot(
  nrow(algorithm_presence) == 73,
  ncol(algorithm_presence) == 3,
  !anyNA(algorithm_presence),
  sum(algorithm_count_per_document >= 1) <= 70,
  sum(research_algorithm_summary$Publications) ==
    sum(algorithm_presence)
)

cat("\nResearch-relevant algorithm summary completed successfully.\n")

# 10.10.3 Document Metadata Limitations

# 10.10.3.1 Calculate metadata coverage

analysis_metadata_fields <- c(
  "AU",
  "AF",
  "TI",
  "PY",
  "SO",
  "AB",
  "DE",
  "ID",
  "KW_Merged",
  "TC",
  "CR",
  "DI",
  "C1",
  "AU_UN",
  "AU1_UN"
)

metadata_available <- sapply(
  M[analysis_metadata_fields],
  function(x) {
    sum(
      !is.na(x) &
        trimws(as.character(x)) != ""
    )
  }
)

analysis_metadata_coverage <- data.frame(
  Field = analysis_metadata_fields,
  Total_Documents = nrow(M),
  Available = as.integer(metadata_available)
)

analysis_metadata_coverage$Missing <-
  nrow(M) - analysis_metadata_coverage$Available

analysis_metadata_coverage$Coverage_Percentage <-
  round(
    analysis_metadata_coverage$Available /
      nrow(M) * 100,
    2
  )

print(analysis_metadata_coverage)

# 10.10.3.2 Calculate metadata coverage by database

analysis_metadata_by_database <- do.call(
  rbind,
  lapply(
    split(M, M$DB),
    function(documents) {
      available <- sapply(
        documents[analysis_metadata_fields],
        function(x) {
          sum(
            !is.na(x) &
              trimws(as.character(x)) != ""
          )
        }
      )
      data.frame(
        Database = unique(documents$DB),
        Field = analysis_metadata_fields,
        Total_Documents = nrow(documents),
        Available = as.integer(available),
        Missing = nrow(documents) -
          as.integer(available),
        Coverage_Percentage = round(
          available / nrow(documents) * 100,
          2
        )
      )
    }
  )
)

rownames(analysis_metadata_by_database) <- NULL

print(analysis_metadata_by_database)

# 10.10.3.3 Identify metadata limitations

analysis_metadata_limitations <-
  analysis_metadata_coverage[
    analysis_metadata_coverage$Missing > 0,
  ]

analysis_metadata_limitations <-
  analysis_metadata_limitations[
    order(
      analysis_metadata_limitations$Coverage_Percentage
    ),
  ]

rownames(analysis_metadata_limitations) <- NULL

print(analysis_metadata_limitations)

# 10.10.3.4 Define analysis applicability

analysis_applicability <- data.frame(
  Analysis = c(
    "Co-word Analysis",
    "Thematic Map",
    "Thematic Evolution",
    "Conceptual Structure Map",
    "Abstract Analysis",
    "Co-citation Network",
    "Bibliographic Coupling",
    "Historiograph",
    "Author Collaboration Network",
    "Institution Collaboration Network"
  ),
  Required_Metadata = c(
    "DE",
    "DE",
    "DE;PY",
    "DE",
    "AB",
    "CR",
    "CR",
    "CR;PY",
    "AU",
    "AU_UN"
  ),
  stringsAsFactors = FALSE
)

analysis_applicability$Available_Documents <- vapply(
  analysis_applicability$Required_Metadata,
  function(fields) {
    required_fields <- strsplit(fields, ";")[[1]]
    valid_documents <- rep(TRUE, nrow(M))
    for (field in required_fields) {
      valid_documents <- valid_documents &
        !is.na(M[[field]]) &
        trimws(as.character(M[[field]])) != ""
    }
    sum(valid_documents)
  },
  FUN.VALUE = integer(1)
)

analysis_applicability$Unavailable_Documents <-
  nrow(M) - analysis_applicability$Available_Documents

analysis_applicability$Coverage_Percentage <- round(
  analysis_applicability$Available_Documents /
    nrow(M) * 100,
  2
)

print(analysis_applicability, row.names = FALSE)

# 10.10.3.5 Document methodological decisions

analysis_applicability$Planned_Scope <- c(
  rep("Combined corpus - available author keywords", 4),
  "Combined corpus",
  rep("Scopus subset - cited references available", 3),
  rep("Combined corpus", 2)
)

analysis_applicability$Methodological_Note <- c(
  "Use normalized author keywords as the primary field.",
  "Explore frequency thresholds and clustering options.",
  "Select time periods according to publication volume.",
  "Evaluate dimensionality reduction and clustering options.",
  "Use abstracts as complementary conceptual evidence.",
  "IEEE Xplore cited references are unavailable.",
  "Restrict reference-based similarity to Scopus documents.",
  "Historical citation relationships are limited to available references.",
  "Use standardized and disambiguated author labels.",
  "Use standardized institution names and full counting."
)

print(
  analysis_applicability[
    , c(
      "Analysis",
      "Available_Documents",
      "Coverage_Percentage",
      "Planned_Scope"
    )
  ],
  row.names = FALSE
)

# 10.10.3.6 Validate metadata analysis

stopifnot(
  nrow(analysis_metadata_coverage) == 15,
  nrow(analysis_metadata_by_database) == 30,
  all(
    analysis_metadata_coverage$Available +
      analysis_metadata_coverage$Missing == nrow(M)
  ),
  nrow(analysis_applicability) == 10,
  all(
    analysis_applicability$Available_Documents ==
      c(70, 70, 70, 70, 73, 61, 61, 61, 73, 73)
  )
)

cat(
  "\nMetadata limitations and analysis applicability",
  "documented successfully.\n"
)

# 10.10.4 Export Quantitative Synthesis

# Create synthesis directory

synthesis_dir <- file.path(
  quantitative_dir,
  "Synthesis"
)

dir.create(
  synthesis_dir,
  recursive = TRUE,
  showWarnings = FALSE
)

# Collect metadata synthesis tables

synthesis_tables <- list(
  Analysis_Metadata_Coverage =
    analysis_metadata_coverage,
  Analysis_Metadata_By_Database =
    analysis_metadata_by_database,
  Analysis_Metadata_Limitations =
    analysis_metadata_limitations,
  Analysis_Applicability =
    analysis_applicability
)

# Export CSV tables

for (table_name in names(synthesis_tables)) {
  write.csv(
    synthesis_tables[[table_name]],
    file.path(
      synthesis_dir,
      paste0(table_name, ".csv")
    ),
    row.names = FALSE,
    fileEncoding = "UTF-8"
  )
}

# Save R objects

saveRDS(
  synthesis_tables,
  file.path(
    synthesis_dir,
    "Metadata_Analysis_Synthesis.rds"
  )
)

# Verify exported files

expected_synthesis_files <- file.path(
  synthesis_dir,
  c(
    paste0(names(synthesis_tables), ".csv"),
    "Metadata_Analysis_Synthesis.rds"
  )
)

synthesis_file_validation <- data.frame(
  File = basename(expected_synthesis_files),
  Exists = file.exists(expected_synthesis_files),
  Size_Bytes = file.info(
    expected_synthesis_files
  )$size
)

print(synthesis_file_validation)

stopifnot(
  all(synthesis_file_validation$Exists),
  all(synthesis_file_validation$Size_Bytes > 0)
)

# Identify remaining synthesis objects

ls(
  pattern = "summary|synthesis|indicator|research"
)

cat(
  "\nMetadata synthesis exported successfully.\n"
)

# 10.10.5 Complete Synthesis Export and Final Validation

# Collect all quantitative synthesis tables

complete_synthesis_tables <- c(
  synthesis_tables,
  list(
    Quantitative_Synthesis =
      quantitative_synthesis,
    Research_Algorithm_Summary =
      research_algorithm_summary,
    Research_Algorithm_Coverage =
      research_algorithm_coverage
  )
)

# Export all synthesis tables

for (table_name in names(complete_synthesis_tables)) {
  write.csv(
    complete_synthesis_tables[[table_name]],
    file.path(
      synthesis_dir,
      paste0(table_name, ".csv")
    ),
    row.names = FALSE,
    fileEncoding = "UTF-8"
  )
}

# Save complete synthesis as an R object

saveRDS(
  list(
    Tables = complete_synthesis_tables,
    Algorithm_Groups = research_algorithm_groups
  ),
  file.path(
    synthesis_dir,
    "Complete_Quantitative_Synthesis.rds"
  )
)

# Validate corpus integrity

stopifnot(
  nrow(M) == 73,
  sum(M$DB == "SCOPUS") == 61,
  sum(M$DB == "IEEE Xplore") == 12,
  sum(M$TC, na.rm = TRUE) == 738,
  sum(!is.na(M$TC)) == 71,
  sum(!is.na(M$DE) & trimws(M$DE) != "") == 70,
  sum(!is.na(M$CR) & trimws(M$CR) != "") == 61,
  length(unique(extract_terms(M$AU))) == 291,
  length(unique(extract_terms(M$AU_UN))) == 109,
  length(unique(extract_terms(M$DE))) == 135,
  length(unique(M$SO)) == 65
)

# Identify exported quantitative files

quantitative_files <- list.files(
  quantitative_dir,
  recursive = TRUE,
  full.names = TRUE
)

# Build final file inventory

quantitative_file_inventory <- data.frame(
  File = basename(quantitative_files),
  Path = quantitative_files,
  Format = tools::file_ext(quantitative_files),
  Size_Bytes = file.info(quantitative_files)$size,
  Exists = file.exists(quantitative_files),
  stringsAsFactors = FALSE
)

# Validate exported files

stopifnot(
  all(quantitative_file_inventory$Exists),
  all(quantitative_file_inventory$Size_Bytes > 0),
  length(complete_synthesis_tables) == 7
)

# Save file inventory

write.csv(
  quantitative_file_inventory,
  file.path(
    synthesis_dir,
    "Quantitative_File_Inventory.csv"
  ),
  row.names = FALSE
)

# Save session information

capture.output(
  sessionInfo(),
  file = file.path(
    synthesis_dir,
    "Quantitative_Session_Info.txt"
  )
)

# Display final quantitative synthesis

print(
  quantitative_synthesis,
  row.names = FALSE
)

# Display research algorithm summary

print(
  research_algorithm_summary,
  row.names = FALSE
)

# Display exported file counts

print(
  table(quantitative_file_inventory$Format)
)

cat(
  "\nValidated quantitative files:",
  nrow(quantitative_file_inventory),
  "\n"
)

cat(
  "\nQuantitative analysis completed successfully.\n"
)

# 10.11 Publication-ready quantitative figures

library(ggplot2)

# 10.11.1 Define directories

quantitative_dir <- "Results/11_Quantitative_Analysis"

tables_dir <- file.path(
  quantitative_dir,
  "Tables"
)

figures_dir <- file.path(
  quantitative_dir,
  "Figures"
)

backup_dir <- file.path(
  quantitative_dir,
  "Figure_Backup"
)

dir.create(
  backup_dir,
  recursive = TRUE,
  showWarnings = FALSE
)

# 10.11.2 Load previously exported data

citation_figure_data <- read.csv(
  file.path(
    tables_dir,
    "Most_Globally_Cited_Documents.csv"
  ),
  stringsAsFactors = FALSE
)

keyword_figure_data <- read.csv(
  file.path(
    tables_dir,
    "Author_Keyword_Frequencies.csv"
  ),
  stringsAsFactors = FALSE
)

keyword_figure_data <- subset(
  keyword_figure_data,
  Publications >= 4
)

# 10.11.3 Validate source data

stopifnot(
  nrow(citation_figure_data) == 10,
  max(citation_figure_data$Total_Citations) == 118,
  nrow(keyword_figure_data) == 22,
  max(keyword_figure_data$Publications) == 39,
  all(keyword_figure_data$Publications >= 4)
)

print(
  citation_figure_data[
    , c("Authors", "Year", "Total_Citations")
  ]
)

print(keyword_figure_data)

# 10.11.4 Backup original figures

figure_names <- c(
  "Most_Globally_Cited_Documents",
  "Most_Frequent_Author_Keywords"
)

for (figure_name in figure_names) {
  for (extension in c(".pdf", ".png")) {
    filename <- paste0(
      figure_name,
      extension
    )
    original_file <- file.path(
      figures_dir,
      filename
    )
    backup_file <- file.path(
      backup_dir,
      filename
    )
    if (
      file.exists(original_file) &&
      !file.exists(backup_file)
    ) {
      file.copy(
        original_file,
        backup_file,
        overwrite = FALSE
      )
    }
  }
}

# 10.11.5 Define publication-ready theme

theme_publication <- theme_minimal(
  base_size = 13
) +
  theme(
    axis.text = element_text(
      color = "black"
    ),
    axis.title = element_text(
      color = "black",
      face = "bold",
      size = 12
    ),
    panel.grid.minor = element_blank(),
    panel.grid.major.y = element_blank(),
    panel.grid.major.x = element_line(
      color = "grey88",
      linewidth = 0.3
    ),
    legend.position = "bottom",
    legend.title = element_text(
      size = 11,
      face = "bold"
    ),
    legend.text = element_text(
      size = 11
    ),
    plot.background = element_rect(
      fill = "white",
      color = NA
    ),
    plot.margin = margin(
      6, 12, 6, 6
    )
  )

# 10.11.6 Most globally cited documents

citation_figure_data$Label <- make.unique(
  paste0(
    sub(
      ";.*$",
      "",
      citation_figure_data$Authors
    ),
    " (",
    citation_figure_data$Year,
    ")"
  )
)

global_citations_publication <- ggplot(
  citation_figure_data,
  aes(
    x = reorder(Label, Total_Citations),
    y = Total_Citations,
    fill = Database
  )
) +
  geom_col(
    width = 0.72
  ) +
  geom_text(
    aes(label = Total_Citations),
    hjust = -0.2,
    size = 4,
    color = "black"
  ) +
  coord_flip() +
  scale_fill_manual(
    values = c(
      "IEEE Xplore" = "#F8766D",
      "SCOPUS" = "#00BFC4"
    ),
    labels = c(
      "IEEE Xplore" = "IEEE Xplore",
      "SCOPUS" = "Scopus"
    )
  ) +
  scale_y_continuous(
    breaks = seq(0, 120, by = 30),
    expand = expansion(
      mult = c(0, 0.15)
    )
  ) +
  labs(
    x = NULL,
    y = "Total citations",
    fill = "Database"
  ) +
  theme_publication +
  theme(
    axis.text.y = element_text(
      size = 12,
      color = "black"
    ),
    axis.text.x = element_text(
      size = 11
    )
  )

print(global_citations_publication)

# 10.11.7 Most frequent author keywords

author_keywords_publication <- ggplot(
  keyword_figure_data,
  aes(
    x = reorder(Keyword, Publications),
    y = Publications
  )
) +
  geom_col(
    fill = "#35618D",
    width = 0.75
  ) +
  geom_text(
    aes(label = Publications),
    hjust = -0.2,
    size = 3.8,
    color = "black"
  ) +
  coord_flip() +
  scale_y_continuous(
    breaks = seq(0, 40, by = 10),
    expand = expansion(
      mult = c(0, 0.15)
    )
  ) +
  labs(
    x = NULL,
    y = "Number of publications"
  ) +
  theme_publication +
  theme(
    axis.text.y = element_text(
      size = 11,
      color = "black"
    ),
    axis.text.x = element_text(
      size = 11
    )
  )

print(author_keywords_publication)

# 10.11.8 Export optimized figures

publication_figures <- list(
  Most_Globally_Cited_Documents = list(
    plot = global_citations_publication,
    width = 5,
    height = 3.8
  ),
  Most_Frequent_Author_Keywords = list(
    plot = author_keywords_publication,
    width = 5,
    height = 6.5
  )
)

for (figure_name in names(publication_figures)) {
  figure <- publication_figures[[figure_name]]
  ggsave(
    filename = file.path(
      figures_dir,
      paste0(figure_name, ".pdf")
    ),
    plot = figure$plot,
    width = figure$width,
    height = figure$height,
    units = "in",
    bg = "white"
  )
  ggsave(
    filename = file.path(
      figures_dir,
      paste0(figure_name, ".png")
    ),
    plot = figure$plot,
    width = figure$width,
    height = figure$height,
    units = "in",
    dpi = 300,
    bg = "white"
  )
}

# 10.11.9 Validate exported figures

expected_files <- c(
  paste0(figure_names, ".pdf"),
  paste0(figure_names, ".png")
)

figure_paths <- file.path(
  figures_dir,
  expected_files
)

publication_figure_validation <- data.frame(
  File = expected_files,
  Exists = file.exists(
    figure_paths
  ),
  Size_Bytes = file.info(
    figure_paths
  )$size
)

print(publication_figure_validation)

stopifnot(
  all(publication_figure_validation$Exists),
  all(publication_figure_validation$Size_Bytes > 0)
)

cat(
  "\nPublication-ready figures exported successfully.\n"
)

library(bibliometrix)

packageVersion("bibliometrix")

args(biblioNetwork)

args(networkPlot)
