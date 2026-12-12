# Screening and search provenance

The reference manuscript is `Predicting_Used_Car_Prices_Using_Machine_Learning-1.pdf`. Record-level checks used local archives. This report contains aggregate counts.

## Scopus

The original CSV is preserved as `Dataset_1.csv` and `Dataset_init.csv`. The two copies have identical SHA-256 hashes. The 117 rows consist of 84 records within the final eligibility window and 33 published in 2025. The 84 EIDs match the before-screening dataset exactly. The 61 EIDs in the final screening CSV match the full-metadata export exactly.

An alternate ASReview project contains only a few decisions. The complete ASReview 3.0.8 project used the exact 117-row export and contains 90 positive and 27 negative labels. Within the final year window, 65 labels are positive and 19 are negative. The OpenRefine input snapshot contains 86 of those 90 positively labelled records. Four eligible positive records are absent from this snapshot, two from 2022 and one each from 2023 and 2024. The archives examined do not record why these four were absent. This accounts for the difference between the 19 negative labels within the eligibility window and the 23 exclusions in manuscript Table II.

OpenRefine 3.10.0 recorded the deletion of 25 positively labelled records, all from 2025, leaving the same 61 EIDs as the final corpus input. An alternate OpenRefine copy records four `Include` decisions with full text marked available. The final screening CSV supplied to R has those full-text fields blank for all 61 records. The four entries do not change which Scopus records contributed to the bibliometric corpus.

### Candidate retrieval query for 117 records

Two October 2026 records associate the initial export with these criteria. The note `literature_search_and_selection.txt` explicitly calls the following expression a proposed query to verify against Scopus search history.

```text
TITLE-ABS-KEY(("used car" OR "used cars" OR "used vehicle" OR "second-hand car" OR "pre-owned car")
AND ("price prediction" OR "price estimation" OR "resale value")
AND ("machine learning" OR "regression"))
AND PUBYEAR > 2015 AND PUBYEAR < 2026
AND (DOCTYPE(ar) OR DOCTYPE(cp) OR DOCTYPE(ch))
AND LANGUAGE(english)
```

The October Word note uses “user vehicle” in place of “used vehicle.” A saved Scopus history entry or dated query export would be needed to confirm the literal expression submitted. The manuscript's final eligibility expression ends at 2024. An EID query in the R script retrieves the selected 61 for a richer metadata export.

## IEEE Xplore

Filtering the 92-row export to the final years yields 54 records. The original R code matches 30 to retained Scopus publications and 11 to records previously excluded from Scopus. The 13 remaining candidates have complete ASReview labels. The stored project decisions agree with the screening CSV for every DOI, with 12 positive and one negative label. The manuscript gives vehicle recommendation as the reason for the exclusion.

## Replay and comparison

The original preparation, integration and quantitative scripts were rerun in an isolated directory with the original metadata exports, archived screening decisions, and the institution thesaurus. The uncorrected and author-corrected 73-publication R corpus objects both matched the archived objects exactly. Annual production, citation statistics and the author correction summary matched the archived CSVs.

The replay moves the IEEE BibTeX DOI matching step before the comparison that needs it and saves the completed in-memory corpus for the quantitative script. It also targets the author count explicitly when preparing the corrected summary. The archived intermediate CSV had assigned 291 to the author keyword row. The replay preserves the manuscript's 291 distinct author labels and 135 distinct author keywords.

The synthesis was rerun using the saved conceptual, intellectual, and social mapping exports. The synthesis summary, priority distribution, evidence summary and reading priority summary matched the archive. A separate R script now regenerates and checks the four conceptual analyses directly from the corrected corpus. The verified scope and remaining mapping dependencies are documented in the [reproduction guide](README.md#regenerate-and-verify-the-conceptual-analyses).
