# Predicting Used Car Prices Using Machine Learning

Reproducibility companion for Sebastian Csala's bibliometric paper. See the [reproduction guide](reproduction-guide.md) for private inputs, script order and the review of the original R scripts. See [methods and search queries](website/methods.qmd) and [findings](website/index.qmd) for the study.

## Verify the archived results

From this directory, run the following command using R 4.4.2.

```sh
Rscript --vanilla scripts/verify-corpus.R "/path/to/Results/10_Final_Corpus/bibliometrix_final_author_corrected.rds"
```

The script uses base R to compare core manuscript indicators and annual publication counts with the archived corpus. It prints aggregate results and exits with an error on a mismatch. The corpus contains restricted bibliographic metadata. Keep it outside the repository or inside the ignored `private/` directory.

## Render the website

```sh
quarto render website
```

Open `website/_site/index.html`. The site builds from static, aggregate material.

For GitHub Pages, use **Settings → Pages → Source → GitHub Actions**. The included workflow renders and uploads only the Quarto site directory. See the [GitHub Pages setup guide](https://docs.github.com/en/pages/getting-started-with-github-pages/creating-a-github-pages-site).

## Replay the original R scripts

The [screening and search audit](screening-audit.md) records the verified decisions, the candidate initial query, and the comparisons with archived results.

```sh
Rscript --vanilla scripts/replay-original.R "/path/to/original-project" "private/replay" "/path/to/R-library"
```

Pass the private input directory, a new or empty private output directory, and the library path with the listed packages. The replay copies the required inputs into its private output directory and executes the reviewed script copies in `scripts/analysis/`. The tested versions are listed in the reproduction guide.

Add `--with-archived-maps` to replay the synthesis using the original conceptual, intellectual, and social mapping exports. These three inputs are required for that option. The replay log may contain source metadata and belongs with the private outputs.

## Regenerate and verify the conceptual analyses

```sh
Rscript --vanilla scripts/verify-maps.R "private/replay/Results/10_Final_Corpus/bibliometrix_final_author_corrected.rds" "/path/to/original-project/Results" "private/maps" "/path/to/R-library"
```

The script computes the conceptual results directly from the corrected corpus without launching Biblioshiny. It compares the regenerated tables with the archived exports and writes tables and two PDFs into a new or empty output directory. In the verified run, it matched the 29 keyword network nodes and their indicators, 10 thematic clusters and all 73 document assignments, 47 MDS terms and their rounded coordinates and clusters, and 15 thematic transitions. The 30-term MDS setting applies the frequency of the 30th term as a cutoff and therefore retains tied terms.

The [intellectual and social checks](reproduction-guide.md#3-validate-results) reproduce the country and institution collaboration tables and the historiograph. They also reproduce co-citation membership and betweenness. Co-citation closeness and PageRank retain small differences, so the synthesis continues to use the original mapping exports. These checks cover tables and group membership. The generated plots may have different layouts.

The site's annual production plot comes from the archived `FIG01_Annual_Scientific_Production.pdf`, which corresponds to Figure 2 of the manuscript. The corpus check verifies its nine annual counts.
