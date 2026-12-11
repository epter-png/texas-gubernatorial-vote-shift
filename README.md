# Texas gubernatorial vote shift, 2022 to 2026

DATASCI 506 final project. The analysis measures how Texas counties contributed to the statewide change in the Democratic minus Republican gubernatorial vote margin. It compares the governor's race with six other statewide races.

## Run the analysis and render the report

Requirements: R, Quarto with Typst support, and the R packages data.table, ggplot2, scales, knitr, and rmarkdown.

From the repository root:

```sh
Rscript analysis_expanded.R
quarto render report.qmd
```

In RStudio, open analysis_expanded.R and choose **Source**, then open report.qmd and choose **Render**. The analysis writes the appendix inputs to expanded-results/. The two input CSVs are in data/. The shorter analysis.R provides the core objects used by the report.

## Raw sources and optional rebuild

The 2022 county returns are from [CivicTexas](https://civictexas.com/elections/results/2022-11-08-general/governor). Use the same election URL with the office slugs governor, lieutenant-governor, attorney-general, comptroller, land-commissioner, agriculture-commissioner, and railroad-commissioner. Save each page under raw/ as 2022-<office>.html.

The 2026 returns are from the [Texas Secretary of State's county canvass report](https://www.sos.texas.gov/elections/find-current-election-information). Save the county-by-county canvass PDF for the November 3, 2026 general election as raw/texas-2026-county-canvass.pdf.

When raw/ exists, analysis_expanded.R uses Python and PyMuPDF to rebuild the CSVs in a temporary directory and compare them with the included inputs. The analysis can also run from the included CSVs.
The data/raw_inputs_audit.csv file records the verified raw rebuild. When the original files are unavailable, the report uses this saved record for Table A8.
