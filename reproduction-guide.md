# Reproduction guide

The reference is Sebastian Csala's 13-page manuscript, *Predicting Used Car Prices Using Machine Learning*. The study combines quantitative analysis with conceptual, intellectual, and social science mapping.

## 1. Prepare the R environment and private inputs

The replay was tested on Windows with R 4.4.2, bibliometrix 5.3.0, ggplot2 3.5.2, igraph 2.3.0, bibtex 0.5.3, and readxl 1.4.5. Point the runner to the directory containing the packages and their dependencies.

Use the [database queries and selection counts](website/methods.qmd) to understand the retrieval. Use the original snapshots when comparing exact values with the paper. Database coverage and citation counts can change. Keep the metadata and the screening artifacts in a private input directory with the following structure.

| Private input | Role |
|---|---|
| `Dataset_init.csv`, `Dataset_beforeScreening_2026.csv` | Initial Scopus export and the 84 year-eligible records |
| `Dataset_Final_ScreeningDone.csv`, `scopus_clean.csv` | Retained Scopus EIDs and screening checkpoint |
| `Scopus_Export_Complete.csv` | Full metadata for the retained Scopus set |
| `IEEE_Export.csv`, `IEEE_Export.bib` | IEEE search export and author metadata |
| `Results/00_IEEE_Data_Preparation/Screening/IEEE_ASReview_Screening_Complete.csv` | Locked decisions for the 13 IEEE candidates |
| `Results/09_Corpus_Preparation/Institution_Thesaurus.csv` | Manual affiliation harmonization rules |
| `Results/12_Conceptual_Structure/`, `Results/13_Intellectual_Structure/`, `Results/14_Social_Structure/` | Archived inputs for the optional synthesis replay |

The [screening audit](screening-audit.md) explains the recovered ASReview and OpenRefine decisions. Archiving human decisions lets the machine-executable stages replay the same selection.

## 2. Run the scripts in order

Run the command from the repository root with a new or empty output location.

```sh
Rscript --vanilla scripts/replay-original.R "/path/to/private-inputs" "private/replay" "/path/to/R-library"
```

| Script | What it does |
|---|---|
| `bibliometric_analysis.R` | Checks the Scopus input and converts the full metadata export. Writes an R corpus and the initial keyword thesaurus. |
| `ieee_data_preparation.R` | Maps fields, applies the year filter, and matches IEEE records to Scopus using DOI and title. Writes the 13 unmatched candidates. |
| `ieee_screening.R` | Uses the stored ASReview labels and matches them to candidate records by DOI. Writes the 12 relevant IEEE records. |
| `dataset_integration.R` | Integrates the two sources and harmonizes bibliographic identifiers, author names, affiliations, sources, and keywords. Writes the uncorrected 73-publication corpus. |
| `quantitative_analysis.R` | Computes production, citations, keywords, and metadata relevance. Applies author corrections and writes the corrected corpus, tables and figures. |
| `synthesis_analysis.R` | With `--with-archived-maps`, combines quantitative indicators with the archived science mapping outputs and regenerates the reading priorities. |

The runner uses the repository copies of the six analysis scripts. It compares both corpora with archived R objects when they are available in the private input directory. The working directory and replay log may contain source records.

## 3. Validate results

```sh
Rscript --vanilla scripts/verify-corpus.R private/replay/Results/10_Final_Corpus/bibliometrix_final_author_corrected.rds
Rscript --vanilla scripts/verify-maps.R private/replay/Results/10_Final_Corpus/bibliometrix_final_author_corrected.rds "/path/to/private-inputs/Results" private/maps "/path/to/R-library"
Rscript --vanilla scripts/verify-intellectual-social.R private/replay/Results/10_Final_Corpus/bibliometrix_final_author_corrected.rds "/path/to/private-inputs/Results" private/networks "/path/to/R-library"
```

The first command checks the paper's corpus indicators and annual counts. The second regenerates the four conceptual analyses in R and compares their tables with the original exports.

The third command reproduces the country and institution collaboration networks from the affiliations and compares cluster membership and node indicators with the archived tables. The archived collaboration closeness and PageRank match when calculated on the unweighted graph. The script also verifies the six international pairs and their frequencies, and the ten historiograph documents, citation counts, and cluster membership.

The same command regenerates the 29-node Louvain co-citation network. It compares node labels after trimming whitespace and treats cluster numbers as arbitrary labels. Node membership, clusters, and betweenness match. The maximum absolute differences for closeness and PageRank are 0.000210 and 0.000374, respectively. Their comparisons are recorded in the private output directory. The synthesis uses the archived mapping exports to preserve the published results.

The manuscript's screening counts describe the bibliometric corpus. Full-text eligibility was pending.

## 4. Scope of the source cleanup

All eleven R scripts in the original project were reviewed. The six pipeline scripts were retained with their analysis logic, shortened by removing console exploration and redundant whitespace, and adapted at the few points required for a clean run. The [screening audit](screening-audit.md#replay-and-comparison) records the changes affecting sequence and author indicators.

| Original helper | Decision |
|---|---|
| `conceptual_analysis.R` | Excluded. Prepares a Biblioshiny session. `verify-maps.R` runs the conceptual calculations directly. |
| `conceptual_figure_optimization.R` | Excluded. The Walktrap reconstruction is covered by the verified keyword network. |
| `export_validation.R` | Excluded. Organizes exported files and can rename or delete files. |
| `manuscript.R` | Excluded. Scaffolds LaTeX files for manuscript authoring. |
| `references_preparation.R` | Excluded. Extracts candidate manuscript references for editing. |
