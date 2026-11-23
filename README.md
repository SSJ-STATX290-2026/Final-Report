# Final Report — How Much of the Error in State Presidential Polls Was Systematic?

## Overview
This report asks how much of the state-level polling error in the 2012 and 2016 United States
presidential elections was systematic rather than random.
The polling data consists of 1,135 state polls in 2012 and 1,303 in 2016; the 2,104 polls that
ended 0–180 days before Election Day are compared with the certified state-level results
from the 1976–2024 returns.
The analysis answers three sub-questions:
(a) how the variation in poll error splits into a part shared by all polls of a state-election,
a part linked to the polling organisation, and poll-to-poll noise;
(b) whether the shared part is associated with a state's partisan lean at the previous election,
and whether this differs between 2012 and 2016;
(c) what the shared part meant in practice (averaging polls, wrong-winner calls).

## Team Members
- Yetong Liang (a1871938)
- Sarah Binte Rawnak (a1963649)
- Shenyu Huang (a1989979)
- Sahani Jagpal (a1923326)

## Team contributions

| Team member | Contributions |
|---|---|
| Suhani Jagpal | Data cleaning (R/01_clean.R), Report: Method, Introduction |
| Shenyu Huang | Persistence and robust standard errors for (b); sub-question (c) (averaging, quasi-binomial model); sensitivity analyses; Results (c) and Discussion; Report: Result (b,c) |
| Yetong Liang | Sub-question (a) (nested models, house effects, assumption checks) and the lean regression for (b); Figures 1 and 2; Results (a), (b) and Discussion; Report: Result (a,b) |
| Sarah Binte Rawnak | Repository structure, README and reproducibility (R project, relative paths, linting, report reading saved results); Report: Executive summary and Introduction |

## Project structure

```
statx290-final/
├── README.md                 <- this file
├── statx290-final.Rproj      <- RStudio project (open this first)
├── .lintr                    <- shared code-style rules, checked with lintr
├── R/
│   ├── Combination.qmd       <- the complete analysis in one notebook, with explanations
│   ├── Combination.html      <- the notebook rendered as a self-contained web page
│   ├── 01_clean.R            <- fully reproducible record of the data cleaning
│   └── 02_analysis.R         <- all models, tables and figures
├── report/
│   ├── final-report.qmd      <- report source (no modelling code; reads saved results)
│   ├── final-report.pdf      <- rendered report
│   ├── report-references.bib <- reference database
│   └── apa.csl               <- APA 7 citation style
├── figures/                  <- 10 figures, each as PDF, PNG and TIFF
│   ├── fig1_state_errors     <- poll error by state
│   ├── fig2_lean             <- state mean error vs previous-election lean
│   ├── fig3_averaging        <- single-poll error vs error of the state average
│   ├── fig4_wrong_winner     <- predicted probability of naming the wrong winner
│   └── figA1 ... figA6       <- appendix: coverage, house effects, diagnostics, convergence
├── output/
│   ├── tables/               <- report tables (CSV)
│   └── models/               <- saved results (RDS) read by the report
└── data/
    ├── raw/                  <- PUT DATA HERE: read-only, never edited
    │   ├── state_polls_2012.csv
    │   ├── state_polls_2016.csv
    │   ├── 1976-2024-president.csv
    │   └── codebook-us-president.md
    └── clean/                <- CLEANED DATA HERE
        ├── polls_clean.csv           <- one row per poll (2,104 polls), main analysis file
        ├── state_results.csv         <- certified state results, 2008–2020
        ├── state_year_summary.csv    <- one row per polled state-election
        ├── coverage_counts.csv       <- polls per state-election, including zeros
        ├── pollster_lookup.csv       <- raw pollster text to organisation
        └── cleaning_log.csv          <- rows remaining after each cleaning step
```

## Data Sources
- The 2012 and 2016 polling data is sourced from HuffPost Pollster
  (http://elections.huffingtonpost.com/pollster), which aggregated US opinion polls, and was
  accessed via the pollstR R package. The pollstR repository was archived by its owner on
  25 December 2020 and is now read-only, and the underlying Pollster API is no longer actively
  maintained.

- The 1976–2024 presidential returns data is sourced from MIT Election Data and Science Lab.
  2017. "U.S. President 1976–2024." Harvard Dataverse. https://doi.org/10.7910/DVN/42MVDX.
  Data retrieved: TODO.

## How to Reproduce
Requirements: R >= 4.3, Quarto >= 1.4 and a LaTeX distribution (run `quarto install tinytex`
once if you have none).

1. Clone this repo
2. Open `statx290-final.Rproj` in RStudio
3. Install the packages once: the `install.packages()` call is a comment at the top of
   `R/02_analysis.R`; remove the `# ` from its three lines and run it
4. Run `R/01_clean.R` first to generate the cleaned data, then `R/02_analysis.R` to generate
   `output/` and `figures/` (or open `R/Combination.qmd` and choose *Run All*, which does both)
5. Render `report/final-report.qmd` to view the full report



**The golden rule:** `data/raw/` is immutable. Never edit those files by
hand and never write over those files. Every cleaning, recoding, or reshaping decision is **coded**,
so that anyone can reproduce `data/clean/` from `data/raw/` by re-running the `R/01_clean.R`
code. If you find yourself opening a CSV in Excel to "fix" something, stop and write it as code instead.
