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
- Yetong Liang
- Sarah Binte Rawnak
- Shenyu Huang
- Sahani Jagpal

## Team contributions

| Team member | Contributions |
|---|---|
| Suhani Jagpal | TODO |
| Shenyu Huang | TODO |
| Yetong Liang | TODO |
| Sarah Binte Rawnak | TODO |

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





### TO BE ADDED TO THE REPORT PROPERLY
# Results {#sec-results}


## (b) Shared error and partisan lean

In both elections, the more Republican a state had voted, the more its polls favoured the Democrat (@fig-lean). Each 10 points of Republican lean added `r f2(lean$estimate)` points of pro-Democratic error (`r ci(lean$conf.low, lean$conf.high)`; @tbl-state), and at the same lean 2016 polls were `r f2(shift$estimate)` points (`r ci(shift$conf.low, shift$conf.high)`) more pro-Democratic than 2012 polls. There was no evidence that the slope differed between elections (F(`r fint$Df[2]`, `r fint$Res.Df[2]`) = `r f2(fint$F[2])`, `r pv(fint$"Pr(>F)"[2])`), although an unweighted fit, driven by thinly polled states, suggested a steeper 2016 slope (`r pv(p_int_unw)`; @tbl-robust). The error also persisted: states erred in the same direction in both elections (r = `r f2(cp$estimate)`, `r ci(cp$conf.int[1], cp$conf.int[2])`, `r pv(cp$p.value)`), and a state's 2012 error still predicted its 2016 error after adjusting for lean (`r f2(pers$estimate)` points per point; @tbl-state). The slope was similar without the District of Columbia (`r f2(filter(rb$add_nodc, term == "lean10")$estimate)`) and stayed clearly positive with state-clustered standard errors (`r ci(cl_lean$conf.low, cl_lean$conf.high)`; @sec-app-checks).

## (c) Consequences of shared error

Averaging cancels only errors that point in different directions: it removed `r pct(red12)` of single-poll error in 2012 but only `r pct(red16)` in 2016 (@fig-averaging; Welch t(`r f1(tred$parameter)`) = `r f2(tred$statistic)`, `r pv(tred$p.value)`).

Wrong calls followed the same pattern (@fig-wrong). Each extra 5 points of previous-election margin multiplied the odds that a poll named the wrong winner by `r f2(orcl$or)` (`r ci(orcl$or_low, orcl$or_high)`), and at the same margin a 2016 poll had `r f2(or16$or)` times the odds of a 2012 poll (`r ci(or16$or_low, or16$or_high)`; F(1, `r or16$df_resid`) = `r f1(f_year$statistic)`, `r pv(f_year$p.value)`). The binomial model was overdispersed (dispersion `r f1(rc$dispersion)`), as expected when polls of a state-election are correlated; clustering by state widened the 2016 interval to `r ci(or16_cl$or_low, or16_cl$or_high)` (@tbl-robust). Evidence that the 2016 increase was larger in close states was borderline (F(`r fcy$Df[2]`, `r fcy$"Resid. Df"[2]`) = `r f2(fcy$F[2])`, `r pv(fcy$"Pr(>F)"[2])`; @tbl-ormargin). In-sample discrimination was good (AUC `r f2(rc$auc_ci[2])`) but optimistic, because it was computed on the fitting data. Under `r num_word(nrow(sens) - 1)` alternative choices, including raw error, excluding multi-state surveys and using the final 21 days only, the key results kept their direction (@sec-app-sensitivity); in the final 21 days, however, averaging removed a similar share of error in both elections (`r pct(sens21$reduction_2012)` and `r pct(sens21$reduction_2016)`).



#Results {#sec-results}

## (a) Where the error sits

Poll errors clustered by state (@fig-clusters). In 2012 the polls of `r neg12` of the `r nfig12` most-polled states centred slightly on the Republican side of zero. In 2016 almost every state's polls centred on the Democratic side, most strongly in `r knitr::combine_words(nice_state(top16$state), oxford_comma = FALSE)` (mean errors of `r f0(min(top16$m))` to `r f0(max(top16$m))` points).

![Poll errors cluster by state. Box plots of the two-party error of every poll (@eq-error) for states with at least `r min_polls_figure1` polls in that election (a, 2012: `r nfig12` states, `r f0(nfig_p12)` polls; b, 2016: `r nfig16` states, `r f0(nfig_p16)` polls), ordered by median error. Box fill shows the mean error of the state's polls on a diverging scale (red, Republican overstated; blue, Democrat overstated); + marks the mean; dots are outlying polls; the dashed line marks zero error. Polls within a state tend to err in the same direction, instead of scattering evenly around zero.](../figures/fig1_state_errors.pdf){#fig-clusters width=100%}

Adding the state-by-year term reduced the residual SD from `r f2(t3$"Residual SD"[1])` to `r f2(t3$"Residual SD"[2])` points (F(`r t3$"df (num, den)"[2]`) = `r f1(t3$F[2])`, `r pv(t3$p[2])`; @tbl-models). It explained `r pct(by12$r2_state_year)` of within-election variation in 2012 and `r pct(by16$r2_state_year)` in 2016. Polling organisation explained a further `r pct(ra$shares$share[2], 1)` (F(`r t3$"df (num, den)"[3]`) = `r f1(t3$F[3])`, `r pv(t3$p[3])`). This contribution is detectable (`r num_word(n_house_sig)` organisations differed from the average after Holm correction; @sec-app-results) but small, and BIC preferred the model without it. Days before the election and population surveyed added `r pct(ra$shares$share[3], 1)`.

After removing state-election and organisation effects, the remaining scatter matched 2012 sampling errors (residual SD of `r f1(by12$resid_sd)` points against an expected `r f1(by12$expected_sd)`). In 2016 it exceeded sampling error by `r pct(excess16)` (`r f1(by16$resid_sd)` against `r f1(by16$expected_sd)` points). Most error beyond sampling errors was therefore shared by the polls of a state-election. Residuals were heavier-tailed than normal and more variable in 2016 (Levene `r  v(ra$levene$p.value)`), but fitting each election separately gave the same conclusions (@sec-app-checks).


## (b) Shared error and partisan lean

In both elections, the more Republican a state had voted, the more its polls favoured the Democrat (@fig-lean). Each 10 points of Republican lean was associated with a further `r f2(lean$estimate)` points of pro-Democratic error (`r ci(lean$conf.low, lean$conf.high)`; @tbl-state). Across the range from an evenly split state to one that voted 30 points Republican, this amounts to about `r f1(3 * lean$estimate)` points of error, enough to reverse the apparent winner in a close race. At the same lean, 2016 polls were `r f2(shift$estimate)` points (`r ci(shift$conf.low, shift$conf.high)`) more pro-Democratic than 2012 polls. There was no evidence that the slope differed between elections (F(`r fint$Df[2]`, `r fint$Res.Df[2]`) = `r f2(fint$F[2])`, `r pv(fint$"Pr(>F)"[2])`). An unweighted fit suggested a steeper 2016 slope (`r pv(p_int_unw)`; @tbl-robust), driven by thinly polled states. The error also persisted across elections: the same states erred in the same direction in both elections (r = `r f2(cp$estimate)`, `r ci(cp$conf.int[1], cp$conf.int[2])`, `r pv(cp$p.value)`). After adjusting for lean, a state's 2012 error still predicted its 2016 error (`r f2(pers$estimate)` points per point; @tbl-state). The lean slope was similar without the District of Columbia (`r f2(filter(rb$add_nodc, term == "lean10")$estimate)`) and remained clearly positive with standard errors clustered by state (`r ci(cl_lean$conf.low, cl_lean$conf.high)`; @sec-app-checks).

![Shared error rises with partisan lean. Each point is one of `r nrow(rb$states)` state-elections (`r f0(n_polls)` polls): mean two-party error of its polls against the Republican two-party margin at the previous election (a, 2012; b, 2016). Point size is the number of polls; fill shows lean (red, Republican; blue, Democratic). Lines and grey bands are the weighted interaction model and its 95% confidence band; the dashed line marks zero error. The District of Columbia (lean about `r f0(mean(rb$states$rep_lean_prev[rb$states$state == "DISTRICT OF COLUMBIA"]))` points) lies outside the plotted range but is included in the model.](../figures/fig2_lean.pdf){#fig-lean width=100%}

## (c) Consequences of shared error
Averaging cancels only errors that point in different directions. Averaging a state's polls removed `r pct(red12)` of single-poll error in 2012 but only `r pct(red16)` in 2016 (@fig-averaging; Welch t(`r f1(tred$parameter)`) = `r f2(tred$statistic)`, `r pv(tred$p.value)`). A 2016 state poll average was therefore still about `r pct(1 - red16)` as wrong as a typical single poll.

![Averaging removes random error but not shared error. Each point is one state-election with at least `r min_polls_average` polls (`r rc$avg_by_year$states[1]` in 2012, `r rc$avg_by_year$states[2]` in 2016): mean absolute error of a single poll (x) against the absolute error of the state's poll average (y), for 2012 (a) and 2016 (b). Points on the dashed line gained nothing from averaging. Fill shows the direction of the average's error; size is the number of polls; the percentage in each panel is the share of single-poll error removed by averaging, across all state-elections in that year.](../figures/fig3_averaging.pdf){#fig-averaging width=100%}

Wrong calls followed the same pattern (@fig-wrong). Each extra 5 points of previous-election margin multiplied the odds that a poll named the wrong winner by `r f2(orcl$or)` (`r ci(orcl$or_low, orcl$or_high)`). At the same margin, a 2016 poll had `r f2(or16$or)` times the odds of a 2012 poll (`r ci(or16$or_low, or16$or_high)`; F(1, `r or16$df_resid`) = `r f1(f_year$statistic)`, `r pv(f_year$p.value)`). The binomial model was overdispersed (dispersion `r f1(rc$dispersion)`), as expected when polls of the same state-election are not independent, so quasi-binomial standard errors were used. Clustering by state, which also allows a state's polls to be correlated across elections, widened the 2016 interval to `r ci(or16_cl$or_low, or16_cl$or_high)` (@tbl-robust).

Evidence that the 2016 increase was larger in close states was borderline (closeness × year interaction F(`r fcy$Df[2]`, `r fcy$"Resid. Df"[2]`) = `r f2(fcy$F[2])`, `r pv(fcy$"Pr(>F)"[2])`). The 2016 odds ratio was `r f1(ormarg$or[1])` at a previous margin of zero and `r f1(ormarg$or[3])` at 10 points (@tbl-ormargin), so the single estimate of `r f2(or16$or)` averages over margins. In-sample discrimination was good (AUC `r f2(rc$auc_ci[2])`), but this value is optimistic because it was computed on the data used to fit the model. Under `r num_word(nrow(sens) - 1)` alternative choices, including raw error, excluding multi-state surveys and using the final 21 days only, the key results kept their direction (@sec-app-sensitivity). In the final 21 days, however, averaging removed `r pct(sens21$reduction_2012)` of single-poll error in 2012 and `r pct(sens21$reduction_2016)` in 2016, so the gap between elections largely disappeared.


![Polls in close states named the wrong winner more often, especially in 2016. Probability that a single poll named the wrong winner, by closeness of the state at the previous election. Lines and bands are quasi-binomial logistic predictions with 95% confidence intervals (grey solid, 2012; orange dashed, 2016); points are observed proportions per state-election, sized by number of polls. Sample: `r f0(rc$n_called)` polls that named a leader, in `r nrow(rc$logit_data)` state-elections. Curves are from the additive model; @tbl-ormargin gives the interaction model.](../figures/fig4_wrong_winner.pdf){#fig-wrong width=70%}


