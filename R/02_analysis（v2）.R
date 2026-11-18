if (!dir.exists("data/raw") && dir.exists("../data/raw")) setwd("..")

# =============================================================================
# Part 0: Setup
# =============================================================================

# ---- 0. Install missing packages (first run on a new computer only) ---------
# Install the packages once on a new computer: remove the "# " at the start of
# the three lines below and run them.
# install.packages(c("tidyverse", "broom", "car", "sandwich", "pROC", "ggrepel",
#                    "patchwork", "scales", "kableExtra", "knitr", "rmarkdown",
#                    "ragg", "systemfonts"))

# ---- 1. Packages ------------------------------------------------------------
suppressPackageStartupMessages({
  library(tidyverse)
  library(broom)
  library(car)
  library(pROC)
  library(ggrepel)
  library(patchwork)
  library(sandwich)
})

# ---- 2. Folder paths --------------------------------------------------------
# All folders in one place; missing output folders are created below.
paths <- list(
  raw     = "data/raw",
  clean   = "data/clean",
  tables  = "output/tables",
  models  = "output/models",
  figures = "figures"
)
walk(paths, dir.create, showWarnings = FALSE, recursive = TRUE)

# ---- 3. Study-design constants ----------------------------------------------
election_day <- c(
  "2012" = as.Date("2012-11-06"),
  "2016" = as.Date("2016-11-08")
)
window_days        <- 180
min_polls_pollster <- 10
min_polls_average  <- 3
min_polls_figure1  <- 20

nominees <- tribble(
  ~year, ~party, ~pattern,
  2008,  "dem",  "^OBAMA",
  2008,  "rep",  "^MCCAIN",
  2012,  "dem",  "^OBAMA",
  2012,  "rep",  "^ROMNEY",
  2016,  "dem",  "^CLINTON",
  2016,  "rep",  "^TRUMP",
  2020,  "dem",  "^BIDEN",
  2020,  "rep",  "^TRUMP"
)

# Saved so that the report quotes exactly the thresholds used here.
saveRDS(
  list(window_days = window_days, min_polls_pollster = min_polls_pollster,
       min_polls_average = min_polls_average, min_polls_figure1 = min_polls_figure1),
  file.path(paths$models, "settings.rds")
)

# ---- 4. Colours -------------------------------------------------------------
# Colour meaning is fixed: red = Republican side, blue = Democratic side.
# Years never use red/blue (panels, shapes or grey/orange instead).
pal <- list(
  div = c("#d43325", "#e45238", "#ef764f", "#fbb475", "#fff2ad",
          "#f4fad4", "#b8d7e9", "#7dacd1", "#4476b3"),
  rep = "#d43325",
  dem = "#4476b3",
  seq = c("#f4fad4", "#b8d7e9", "#7dacd1", "#4476b3"),
  year = c("2012" = "#4d4d4d", "2016" = "#ef764f"),
  ink = "#1a1a1a",
  grid = "#e6e6e6"
)

# ---- 5. Journal ("SCI") figure style ----------------------------------------
# Journal format: 89/120/183 mm widths, Arial (or Liberation Sans) 6-8 pt.
sci_font <- local({
  fams <- unique(systemfonts::system_fonts()$family)
  if ("Arial" %in% fams) "Arial" else if ("Liberation Sans" %in% fams) "Liberation Sans" else "sans"
})
fig_width <- c(single = 89, onehalf = 120, double = 183)

theme_sci <- function(base_size = 8, base_family = sci_font) {
  theme_classic(base_size = base_size, base_family = base_family) +
    theme(
      text              = element_text(colour = pal$ink),
      axis.text         = element_text(colour = pal$ink, size = rel(0.9)),
      axis.line         = element_line(linewidth = 0.3, colour = pal$ink),
      axis.ticks        = element_line(linewidth = 0.3, colour = pal$ink),
      axis.ticks.length = unit(1.2, "mm"),
      panel.grid.major  = element_line(linewidth = 0.2, colour = pal$grid),
      strip.background  = element_blank(),
      strip.text        = element_text(face = "bold", hjust = 0, size = rel(1)),
      legend.key.size   = unit(3.5, "mm"),
      legend.title      = element_text(size = rel(0.9)),
      legend.text       = element_text(size = rel(0.85)),
      plot.tag          = element_text(face = "bold", size = rel(1.2)),
      plot.margin       = margin(2, 3, 2, 2, "mm")
    )
}

# cairo_pdf needs XQuartz on a Mac; without it no PDF is written. Test whether
# cairo_pdf really opens a device and, if not, use the Mac's built-in quartz PDF
# device so the figures are always saved.
cairo_works <- local({
  n_open <- length(dev.list())
  ok <- tryCatch({
    suppressWarnings(cairo_pdf(tempfile(fileext = ".pdf")))
    length(dev.list()) > n_open
  }, error = function(e) FALSE)
  if (ok) dev.off()
  ok
})
pdf_device <- if (cairo_works) {
  cairo_pdf
} else if (capabilities("aqua")) {
  function(filename, ...) quartz(file = filename, type = "pdf", ...)
} else {
  pdf
}

# Vector PDF for the report + 600 dpi PNG and TIFF (LZW) for submission.
save_sci <- function(plot, name, width_mm, height_mm) {
  base <- file.path(paths$figures, name)
  ggsave(paste0(base, ".pdf"), plot, width = width_mm, height = height_mm,
         units = "mm", device = pdf_device)
  ggsave(paste0(base, ".png"), plot, width = width_mm, height = height_mm,
         units = "mm", dpi = 600, device = ragg::agg_png, bg = "white")
  ggsave(paste0(base, ".tiff"), plot, width = width_mm, height = height_mm,
         units = "mm", dpi = 600, device = ragg::agg_tiff, bg = "white",
         compression = "lzw")
  invisible(base)
}

# ---- 6. Small helpers -------------------------------------------------------
nice_state <- function(x) {
  str_to_title(x) |> str_replace(" Of ", " of ")
}

read_clean_polls <- function() {
  read_csv(
    file.path(paths$clean, "polls_clean.csv"),
    col_types = cols(
      .default = col_double(),
      poll_id = col_character(), state = col_character(), state_po = col_character(),
      state_year = col_character(), pollster_raw = col_character(),
      pollster_firm = col_character(), pollster_group = col_character(),
      population = col_character(), mode = col_character(),
      partisanship = col_character(), start_date = col_date(),
      end_date = col_date(), multi_state_release = col_logical()
    )
  )
}

set.seed(2026)

# The cleaned data must exist before the analysis can run.
if (!file.exists(file.path(paths$clean, "polls_clean.csv"))) {
  stop("Cleaned data not found. Run R/01_clean.R first.")
}

# =============================================================================
# Part 2: Describing the sample (Tables 1 and 2)
# =============================================================================

polls    <- read_clean_polls()
coverage <- read_csv(file.path(paths$clean, "coverage_counts.csv"), show_col_types = FALSE)

# ---- Table 1: variable dictionary -------------------------------------------
n_groups <- n_distinct(polls$pollster_group)
table1 <- tribble(
  ~Variable, ~Source, ~Meaning, ~`Type / units`, ~Role,
  "Election year", "Poll files",
    "2012 or 2016 presidential election",
    "Categorical (2 levels; reference 2012)",
    "Grouping, predictor",
  "State", "Poll files", "State polled (50 states + DC)", "Categorical", "Grouping",
  "Polling organisation", "Poll files",
    "Firm that ran the poll, sponsors removed; < 10 polls grouped as 'Other'",
    paste0("Categorical (", n_groups, " levels)"),
    "Predictor (house effect)",
  "Days before Election Day", "Poll files",
    "Election day minus last fieldwork day",
    "Count (days, 0-180)",
    "Control",
  "Population surveyed", "Poll files",
    "Likely voters, registered voters or adults",
    "Categorical (reference: likely voters)",
    "Control",
  "Sample size", "Poll files", "Number of respondents", "Count", "Sampling benchmark",
  "Democratic / Republican support", "Poll files",
    "Share naming each major-party nominee",
    "Percent",
    "Builds the outcome",
  "Certified votes", "MEDSL results",
    "Votes for each nominee, summed over ballot lines",
    "Count",
    "Builds the outcome",
  "Polling error", "Derived",
    paste("Poll two-party margin (D - R) minus certified two-party margin;",
          "positive = too favourable to the Democrat"),
    "Percentage points",
    "Outcome (a), (b)",
  "Absolute error", "Derived",
    "Size of the polling error, ignoring direction",
    "Percentage points",
    "Outcome (c)",
  "Partisan lean", "Derived",
    "Republican two-party margin at the previous election (2008 for 2012; 2012 for 2016)",
    "Percentage points",
    "Predictor (b)",
  "Closeness", "Derived",
    "Absolute two-party margin at the previous election",
    "Percentage points",
    "Predictor (c)",
  "Wrong winner", "Derived",
    "Poll's leader was not the certified winner (ties excluded)",
    "Binary (1 = wrong)",
    "Outcome (c)"
)
write_csv(table1, file.path(paths$tables, "table1_variables.csv"))

# ---- Table 2: descriptive statistics by year --------------------------------
table2 <- polls |>
  group_by(Year = factor(year)) |>
  summarise(
    Polls                     = n(),
    `States polled`           = n_distinct(state),
    `Polling organisations`   = n_distinct(pollster_firm),
    `Median sample size`      = median(sample_size, na.rm = TRUE),
    `Mean error (pts)`        = mean(error_2p),
    `Mean absolute error (pts)` = mean(abs_error_2p),
    `Expected sampling SD (pts)` = sqrt(mean(sampling_sd^2, na.rm = TRUE)),
    `Polls naming wrong winner (%)` = 100 * mean(wrong_winner, na.rm = TRUE),
    .groups = "drop"
  )
write_csv(table2, file.path(paths$tables, "table2_descriptives.csv"))

# ---- Poll average of each state: did it name the wrong winner? --------------
avg_wrong <- polls |>
  group_by(year, state) |>
  summarise(avg_margin = mean(poll_margin_2p), margin_2p = first(margin_2p), .groups = "drop") |>
  filter(sign(avg_margin) != sign(margin_2p)) |>
  mutate(state = nice_state(state))

# ---- Numbers quoted in the text ---------------------------------------------
unpolled <- coverage |> filter(n_polls == 0) |> mutate(state = nice_state(state))
descriptives <- list(
  n_polls        = nrow(polls),
  n_polls_year   = count(polls, year),
  n_state_years  = n_distinct(polls$state_year),
  n_firms        = n_distinct(polls$pollster_firm),
  n_groups       = n_distinct(polls$pollster_group),
  share_other    = mean(polls$pollster_group == "Other"),
  n_multi        = sum(polls$multi_state_release),
  n_ties         = sum(is.na(polls$wrong_winner)),
  unpolled       = unpolled,
  avg_wrong      = avg_wrong,
  share_close    = mean(polls$closeness_prev < 10),
  share_close_states = mean(coverage$closeness_prev < 10),
  table2         = table2
)
saveRDS(descriptives, file.path(paths$models, "descriptives.rds"))
print(table2)

# =============================================================================
# Part 3: Sub-question (a): where does the error sit?
# =============================================================================

# ---- 1. Prepare variable types ----------------------------------------------
polls <- read_clean_polls() |>
  mutate(
    year           = factor(year),
    state_year     = factor(state_year),
    population     = factor(population, levels = c("Likely Voters", "Registered Voters", "Adults")),
    pollster_group = fct_relevel(factor(pollster_group), "Other", after = Inf)
  )

k_pollster <- nlevels(polls$pollster_group)
# Deviation coding: each house effect is relative to the average organisation.
contrasts(polls$pollster_group) <- contr.sum(k_pollster)

# ---- 2. Nested models -------------------------------------------------------
m0 <- lm(error_2p ~ year, data = polls)
m1 <- lm(error_2p ~ state_year, data = polls)
m2 <- lm(error_2p ~ state_year + pollster_group, data = polls)
m3 <- lm(error_2p ~ state_year + pollster_group + days_before + population, data = polls)
models <- list(M0 = m0, M1 = m1, M2 = m2, M3 = m3)

# Sequential F-tests. H0: the added block explains no extra variation.
nested_anova <- anova(m0, m1, m2, m3)

table3 <- map_dfr(models, glance, .id = "Model") |>
  transmute(
    Model,
    Terms = c("Election year", "+ State x year", "+ Polling organisation",
              "+ Days before election, population"),
    Parameters = map_int(models, \(m) sum(!is.na(coef(m)))),
    R2 = r.squared, `Adj. R2` = adj.r.squared, `Residual SD` = sigma,
    AIC, BIC
  ) |>
  mutate(
    F = nested_anova$F, `df (num, den)` = if_else(
      is.na(nested_anova$Df), NA_character_,
      paste0(nested_anova$Df, ", ", nested_anova$Res.Df)),
    p = nested_anova$`Pr(>F)`
  )
write_csv(table3, file.path(paths$tables, "table3_nested_models.csv"))

type2 <- car::Anova(m3, type = 2) |>
  tidy() |>
  rename(Term = term, `Sum of squares` = sumsq, df = df, F = statistic, p = p.value)
write_csv(type2, file.path(paths$tables, "tableA_type2_anova.csv"))

# ---- 3. How the within-year variation is shared -----------------------------
rss <- map_dbl(models, deviance)
shares <- tibble(
  part  = c("State x year", "Polling organisation", "Days + population", "Poll-to-poll (residual)"),
  share = c(rss["M0"] - rss["M1"], rss["M1"] - rss["M2"], rss["M2"] - rss["M3"], rss["M3"]) / rss["M0"]
)

by_year <- polls |>
  group_by(year) |>
  group_modify(\(d, key) {
    d <- droplevels(d)
    contrasts(d$pollster_group) <- contr.sum(nlevels(d$pollster_group))
    a <- lm(error_2p ~ state_year, data = d)
    b <- lm(error_2p ~ state_year + pollster_group, data = d)
    tibble(
      n = nrow(d),
      r2_state_year = summary(a)$r.squared,
      r2_plus_pollster = summary(b)$r.squared,
      f_pollster = anova(a, b)$F[2],
      df1_pollster = anova(a, b)$Df[2],
      df2_pollster = anova(a, b)$Res.Df[2],
      p_pollster = anova(a, b)$`Pr(>F)`[2],
      resid_sd = sigma(b),
      expected_sd = sqrt(mean(d$sampling_sd^2, na.rm = TRUE))
    )
  }) |>
  ungroup() |>
  mutate(ratio = resid_sd / expected_sd)

# ---- 4. Sampling benchmark --------------------------------------------------
benchmark <- list(
  resid_sd_m2  = sigma(m2),
  expected_sd  = sqrt(mean(polls$sampling_sd^2, na.rm = TRUE)),
  total_sd     = sd(polls$error_2p),
  within_sd    = sigma(m0)
)

# ---- 5. House effects (deviation coding) ------------------------------------
pcols <- grep("^pollster_group", names(coef(m2)))
# All 35 effects = contrast matrix x coefficients; SEs from L V L'.
contrast_mat <- contr.sum(k_pollster)
b            <- coef(m2)[pcols]
coef_vcov    <- vcov(m2)[pcols, pcols]
house <- tibble(
  pollster = levels(polls$pollster_group),
  effect   = as.vector(contrast_mat %*% b),
  se       = sqrt(diag(contrast_mat %*% coef_vcov %*% t(contrast_mat)))
) |>
  left_join(count(polls, pollster = as.character(pollster_group), name = "n_polls"),
            by = "pollster") |>
  mutate(
    t        = effect / se,
    p        = 2 * pt(-abs(t), df = df.residual(m2)),
    # Holm correction for 35 simultaneous tests.
    p_holm   = p.adjust(p, method = "holm"),
    conf_low = effect - qt(0.975, df.residual(m2)) * se,
    conf_high = effect + qt(0.975, df.residual(m2)) * se,
    # Simultaneous 95% intervals for all 35 effects (Bonferroni width).
    simul_low  = effect - qt(1 - 0.025 / k_pollster, df.residual(m2)) * se,
    simul_high = effect + qt(1 - 0.025 / k_pollster, df.residual(m2)) * se
  ) |>
  arrange(pollster == "Other", pollster)
write_csv(house, file.path(paths$tables, "tableA_house_effects.csv"))

# ---- 6. Assumption checks ---------------------------------------------------
diag_m2 <- augment(m2) |>
  mutate(year = polls$year) |>
  select(year, .fitted, .resid, .std.resid, .hat, .cooksd)
levene <- car::leveneTest(.resid ~ year, data = diag_m2) |> tidy()

# ---- 7. Save everything the report needs ------------------------------------
saveRDS(
  list(table3 = table3, nested_anova = nested_anova, type2 = type2,
       shares = shares, by_year = by_year, benchmark = benchmark,
       house = house, diag_m2 = diag_m2, levene = levene,
       df_resid_m2 = df.residual(m2), n = nrow(polls),
       k_pollster = k_pollster, n_state_year = nlevels(polls$state_year)),
  file.path(paths$models, "analysis_a.rds")
)
print(table3)
print(shares)
print(by_year)

# =============================================================================
# Part 4: Sub-question (b): is the shared error linked to partisan lean?
# =============================================================================

# ---- 1. Data ----------------------------------------------------------------
states <- read_csv(file.path(paths$clean, "state_year_summary.csv"), show_col_types = FALSE) |>
  mutate(lean10 = rep_lean_prev / 10, year = factor(year))

# ---- 2. Models --------------------------------------------------------------
# Weighted least squares: state means from more polls count more.
mb_add <- lm(mean_error_2p ~ lean10 + year, data = states, weights = n_polls)
mb_int <- lm(mean_error_2p ~ lean10 * year, data = states, weights = n_polls)

# H0: the lean slope is the same in 2012 and 2016.
f_interaction <- anova(mb_add, mb_int)

mb_add_unw <- lm(mean_error_2p ~ lean10 + year, data = states)
mb_int_unw <- lm(mean_error_2p ~ lean10 * year, data = states)

# ---- 3. Persistence across elections ----------------------------------------
wide <- states |>
  select(state, year, mean_error_2p, lean10, n_polls) |>
  pivot_wider(names_from = year, values_from = c(mean_error_2p, lean10, n_polls)) |>
  drop_na()
mb_persist <- lm(mean_error_2p_2016 ~ mean_error_2p_2012 + lean10_2016, data = wide)
cor_persist <- cor.test(wide$mean_error_2p_2012, wide$mean_error_2p_2016)

# ---- 4. Influence: District of Columbia -------------------------------------
cooks <- states |>
  mutate(cooks_d = cooks.distance(mb_int), leverage = hatvalues(mb_int)) |>
  arrange(desc(cooks_d))
mb_add_nodc <- update(mb_add, data = filter(states, state != "DISTRICT OF COLUMBIA"))

# ---- 5. Cluster-robust inference --------------------------------------------
# A state appears in both elections and its errors persist, so the 96 rows are not
# independent: cluster by state (t reference with clusters - 1 df). HC3 for unequal variance.
n_clusters <- n_distinct(states$state)
robust_coefs <- function(m, vc, label) {
  tibble(term = names(coef(m)), estimate = coef(m), se = sqrt(diag(vc)), se_type = label) |>
    mutate(df = n_clusters - 1,
           conf.low = estimate - qt(0.975, df) * se,
           conf.high = estimate + qt(0.975, df) * se,
           p.value = 2 * pt(-abs(estimate / se), df))
}
robust_b <- bind_rows(
  robust_coefs(mb_add, vcov(mb_add), "model"),
  robust_coefs(mb_add, vcovHC(mb_add, type = "HC3"), "HC3"),
  robust_coefs(mb_add, vcovCL(mb_add, cluster = ~state, type = "HC1"), "state-clustered"),
  robust_coefs(mb_int, vcovCL(mb_int, cluster = ~state, type = "HC1"), "state-clustered (interaction)")
)

# ---- 6. Table 4: three models side by side ----------------------------------
fmt_ci <- function(m, name) {
  tidy(m, conf.int = TRUE) |>
    transmute(term, !!name := sprintf("%.2f [%.2f, %.2f]", estimate, conf.low, conf.high),
              p = p.value)
}
term_labels <- c(
  "(Intercept)"              = "Intercept",
  "lean10"                   = "Republican lean (per 10 pts)",
  "year2016"                 = "2016 (vs 2012)",
  "lean10:year2016"          = "Lean x 2016",
  "mean_error_2p_2012"       = "2012 state error (per 1 pt)",
  "lean10_2016"              = "Republican lean, 2012 result (per 10 pts)"
)
table4 <- list(
  fmt_ci(mb_add, "Additive"),
  fmt_ci(mb_int, "Interaction"),
  fmt_ci(mb_persist, "Persistence")
) |>
  map(\(d) select(d, -p)) |>
  reduce(full_join, by = "term") |>
  mutate(term = term_labels[term]) |>
  bind_rows(tibble(
    term = c("States (n)", "R2", "AIC"),
    Additive    = c(nobs(mb_add), round(summary(mb_add)$r.squared, 2), round(AIC(mb_add), 1)),
    Interaction = c(nobs(mb_int), round(summary(mb_int)$r.squared, 2), round(AIC(mb_int), 1)),
    Persistence = c(nobs(mb_persist), round(summary(mb_persist)$r.squared, 2), round(AIC(mb_persist), 1))
  ) |> mutate(across(-term, as.character)))
write_csv(table4, file.path(paths$tables, "table4_state_models.csv"))

# ---- 7. Assumption checks ---------------------------------------------------
diag_b <- augment(mb_int) |>
  mutate(state = states$state, year = states$year, n_polls = states$n_polls)

# ---- 8. Save ----------------------------------------------------------------
saveRDS(
  list(states = states, wide = wide, table4 = table4,
       add = tidy(mb_add, conf.int = TRUE), int = tidy(mb_int, conf.int = TRUE),
       add_unw = tidy(mb_add_unw, conf.int = TRUE), int_unw = tidy(mb_int_unw, conf.int = TRUE),
       add_nodc = tidy(mb_add_nodc, conf.int = TRUE),
       persist = tidy(mb_persist, conf.int = TRUE),
       glance_add = glance(mb_add), glance_int = glance(mb_int),
       f_interaction = f_interaction, cor_persist = cor_persist,
       cooks = cooks, diag_b = diag_b, robust_b = robust_b, n_clusters = n_clusters),
  file.path(paths$models, "analysis_b.rds")
)
print(table4)
print(f_interaction)
print(cor_persist)
print(head(select(cooks, state, year, cooks_d, leverage), 4))

# =============================================================================
# Part 5: Sub-question (c): what did the shared error mean in practice?
# =============================================================================

states <- read_csv(file.path(paths$clean, "state_year_summary.csv"), show_col_types = FALSE) |>
  mutate(year = factor(year))
polls <- read_clean_polls() |> mutate(year = factor(year))

# ---- 1. Averaging -----------------------------------------------------------
avg <- states |>
  filter(n_polls >= min_polls_average) |>
  # Share of single-poll error removed by averaging.
  mutate(reduction = 1 - abs_error_of_avg / mae_single)

avg_by_year <- avg |>
  group_by(year) |>
  summarise(
    states            = n(),
    mae_single        = mean(mae_single),
    abs_error_of_avg  = mean(abs_error_of_avg),
    reduction_overall = 1 - abs_error_of_avg / mae_single,
    reduction_mean    = mean(reduction),
    .groups = "drop"
  )

t_reduction <- t.test(reduction ~ year, data = avg, var.equal = FALSE)

# ---- 2. Wrong-winner logistic model -----------------------------------------
logit_data <- states |>
  mutate(n_right = n_called - n_wrong, closeness5 = closeness_prev / 5) |>
  filter(n_called > 0)

mc_bin <- glm(cbind(n_wrong, n_right) ~ closeness5 + year,
              family = binomial, data = logit_data)

# Pearson dispersion about 1 if binomial is right; > 1 -> quasi-binomial.
dispersion <- sum(residuals(mc_bin, type = "pearson")^2) / df.residual(mc_bin)
mc_qb <- glm(cbind(n_wrong, n_right) ~ closeness5 + year,
             family = quasibinomial, data = logit_data)

# Quasi model: CIs use the t distribution with residual df.
or_table <- tidy(mc_qb) |>
  mutate(
    df_resid  = df.residual(mc_qb),
    or        = exp(estimate),
    or_low    = exp(estimate - qt(0.975, df_resid) * std.error),
    or_high   = exp(estimate + qt(0.975, df_resid) * std.error)
  )
write_csv(or_table, file.path(paths$tables, "tableA_logistic.csv"))

drop1_qb <- drop1(mc_qb, test = "F") |> tidy()

mc_poll <- glm(wrong_winner ~ I(closeness_prev / 5) + year, family = binomial,
               data = filter(polls, !is.na(wrong_winner)))
same_coefs <- all.equal(unname(coef(mc_poll)), unname(coef(mc_bin)), tolerance = 1e-6)

# ---- 3. Does the 2016 effect depend on closeness? ---------------------------
mc_int <- glm(cbind(n_wrong, n_right) ~ closeness5 * year,
              family = quasibinomial, data = logit_data)
f_close_year <- anova(mc_qb, mc_int, test = "F")
b_int <- coef(mc_int)
v_int <- vcov(mc_int)
year_or_by_margin <- map_dfr(c(0, 5, 10, 20), \(m) {
  x   <- c(0, 0, 1, m / 5)
  est <- sum(x * b_int)
  se  <- sqrt(drop(t(x) %*% v_int %*% x))
  tq  <- qt(0.975, df.residual(mc_int))
  tibble(margin = m, or = exp(est), or_low = exp(est - tq * se), or_high = exp(est + tq * se))
})

# ---- 4. Cluster-robust intervals --------------------------------------------
# Quasi-binomial allows extra variation within a state-election, not correlation
# between a state's two elections; cluster by state as a check.
vc_state <- vcovCL(mc_qb, cluster = ~state, type = "HC1")
or_state_cl <- tibble(term = names(coef(mc_qb)), estimate = coef(mc_qb),
                      se = sqrt(diag(vc_state))) |>
  mutate(or = exp(estimate), or_low = exp(estimate - qnorm(0.975) * se),
         or_high = exp(estimate + qnorm(0.975) * se))

# Poll level, clustered two ways: by state and by polling organisation.
poll_logit <- polls |>
  filter(!is.na(wrong_winner)) |>
  mutate(closeness5 = closeness_prev / 5)
mc_poll2 <- glm(wrong_winner ~ closeness5 + year, family = binomial, data = poll_logit)
vc_two <- vcovCL(mc_poll2, cluster = ~ state + pollster_firm, type = "HC1", fix = TRUE)
or_twoway <- tibble(term = names(coef(mc_poll2)), estimate = coef(mc_poll2),
                    se = sqrt(diag(vc_two))) |>
  mutate(or = exp(estimate), or_low = exp(estimate - qnorm(0.975) * se),
         or_high = exp(estimate + qnorm(0.975) * se))
mc_poll2_int <- update(mc_poll2, . ~ closeness5 * year)
vc_two_int <- vcovCL(mc_poll2_int, cluster = ~ state + pollster_firm, type = "HC1", fix = TRUE)
p_int_twoway <- 2 * pnorm(-abs(coef(mc_poll2_int)[4] / sqrt(vc_two_int[4, 4])))

# ---- 5. ROC curve and AUC ---------------------------------------------------
roc_data <- polls |>
  filter(!is.na(wrong_winner)) |>
  mutate(closeness5 = closeness_prev / 5)
roc_data$pred <- predict(mc_qb, newdata = roc_data, type = "response")
roc_obj <- pROC::roc(roc_data$wrong_winner, roc_data$pred, quiet = TRUE)
auc_ci  <- as.numeric(pROC::ci.auc(roc_obj))
roc_df  <- tibble(fpr = 1 - roc_obj$specificities, tpr = roc_obj$sensitivities)

# ---- 6. Prediction curves for Figure 4 --------------------------------------
grid <- expand_grid(closeness_prev = seq(0, 30, by = 0.25), year = factor(c(2012, 2016))) |>
  mutate(closeness5 = closeness_prev / 5)
pr <- predict(mc_qb, newdata = grid, type = "link", se.fit = TRUE)
tq <- qt(0.975, df.residual(mc_qb))
pred_curve <- grid |>
  mutate(prob = plogis(pr$fit),
         low  = plogis(pr$fit - tq * pr$se.fit),
         high = plogis(pr$fit + tq * pr$se.fit))

# ---- 7. Assumption checks ---------------------------------------------------
binned <- roc_data |>
  mutate(bin = ntile(pred, 10)) |>
  group_by(bin) |>
  summarise(pred = mean(pred), obs = mean(wrong_winner), n = n(), .groups = "drop") |>
  mutate(resid = obs - pred, se2 = 2 * sqrt(pred * (1 - pred) / n))

saveRDS(
  list(avg = avg, avg_by_year = avg_by_year, t_reduction = t_reduction,
       logit_data = logit_data, dispersion = dispersion, or_table = or_table,
       drop1_qb = drop1_qb, glance_qb = glance(mc_qb), same_coefs = same_coefs,
       auc_ci = auc_ci, roc_df = roc_df, pred_curve = pred_curve,
       binned = binned, n_called = nrow(roc_data),
       n_wrong = sum(roc_data$wrong_winner),
       f_close_year = f_close_year, year_or_by_margin = year_or_by_margin,
       or_state_cl = or_state_cl, or_twoway = or_twoway, p_int_twoway = unname(p_int_twoway)),
  file.path(paths$models, "analysis_c.rds")
)
print(avg_by_year)
print(t_reduction)
print(dispersion)
print(or_table)
print(drop1_qb)
print(auc_ci)
print(same_coefs)
print(f_close_year)
print(year_or_by_margin)
print(or_state_cl)
print(or_twoway)
print(p_int_twoway)

# =============================================================================
# Part 6: Robustness checks
# =============================================================================

polls_all <- read_clean_polls()
coverage  <- read_csv(file.path(paths$clean, "coverage_counts.csv"), show_col_types = FALSE)

# ---- 1. A function that recomputes the headline numbers ---------------------
# One function re-run for every variant, so each is analysed identically.
key_results <- function(polls, outcome = "error_2p", min_firm = min_polls_pollster) {
  d <- polls |>
    mutate(
      y = .data[[outcome]],
      year = factor(year),
      state_year = factor(state_year),
      pollster_group = if_else(ave(seq_along(pollster_firm), pollster_firm, FUN = length) >= min_firm,
                               pollster_firm, "Other")
    )
  m0 <- lm(y ~ year, data = d)
  m1 <- lm(y ~ state_year, data = d)
  m2 <- lm(y ~ state_year + pollster_group, data = d)
  r2_year <- map_dbl(c("2012", "2016"), \(yr) {
    s <- filter(d, year == yr)
    summary(lm(y ~ state_year, data = s))$r.squared
  })
  st <- d |>
    group_by(year, state) |>
    summarise(mean_y = mean(y), n = n(), lean10 = first(rep_lean_prev) / 10, .groups = "drop")
  add <- lm(mean_y ~ lean10 + year, data = st, weights = n)
  int <- lm(mean_y ~ lean10 * year, data = st, weights = n)
  slope <- tidy(add, conf.int = TRUE) |> filter(term == "lean10")
  wide <- st |>
    select(state, year, mean_y) |>
    pivot_wider(names_from = year, values_from = mean_y) |>
    drop_na()
  red <- st |>
    left_join(d |> group_by(year, state) |> summarise(mae = mean(abs(y)), .groups = "drop"),
              by = c("year", "state")) |>
    filter(n >= min_polls_average) |>
    group_by(year) |>
    summarise(r = 1 - mean(abs(mean_y)) / mean(mae), .groups = "drop")
  lg <- d |>
    filter(!is.na(wrong_winner)) |>
    group_by(year, state) |>
    summarise(k = sum(wrong_winner), n = n(), close5 = first(closeness_prev) / 5, .groups = "drop")
  qb <- glm(cbind(k, n - k) ~ close5 + year, family = quasibinomial, data = lg)
  se_2016 <- sqrt(vcov(qb)["year2016", "year2016"])
  or <- exp(coef(qb)["year2016"] + c(0, -1, 1) * qt(0.975, df.residual(qb)) * se_2016)

  tibble(
    polls = nrow(d),
    share_state_2012 = r2_year[1],
    share_state_2016 = r2_year[2],
    pollster_added = (deviance(m1) - deviance(m2)) / deviance(m0),
    lean_slope = slope$estimate, lean_low = slope$conf.low, lean_high = slope$conf.high,
    interaction_p = anova(add, int)$`Pr(>F)`[2],
    persistence_r = cor(wide$`2012`, wide$`2016`),
    reduction_2012 = red$r[red$year == "2012"],
    reduction_2016 = red$r[red$year == "2016"],
    or_2016 = or[1], or_low = or[2], or_high = or[3]
  )
}

# ---- 2. The variants --------------------------------------------------------
variants <- list(
  "Main analysis"                          = list(data = polls_all),
  "Raw margin error (midterm definition)"  = list(data = polls_all, outcome = "error_raw"),
  "Excluding surveys released for several states" = list(data = filter(polls_all, !multi_state_release)),
  "Organisations grouped below 20 polls"   = list(data = polls_all, min_firm = 20),
  "No grouping of organisations"           = list(data = polls_all, min_firm = 1),
  "Excluding District of Columbia"         = list(data = filter(polls_all, state != "DISTRICT OF COLUMBIA")),
  "Last 21 days only"                      = list(data = filter(polls_all, days_before <= 21))
)
sensitivity <- imap_dfr(variants, \(v, name) {
  args <- c(list(polls = v$data), v[setdiff(names(v), "data")])
  do.call(key_results, args) |> mutate(variant = name, .before = 1)
})
write_csv(sensitivity, file.path(paths$tables, "tableA_sensitivity.csv"))

# ---- 3. Where did pollsters poll? (Poisson -> quasi-Poisson) ----------------
coverage <- coverage |> mutate(closeness10 = closeness_prev / 10, year = factor(year))
pois <- glm(n_polls ~ closeness10 + year, family = poisson, data = coverage)
# Poisson assumes mean = variance; dispersion >> 1 -> quasi-Poisson.
pois_dispersion <- sum(residuals(pois, type = "pearson")^2) / df.residual(pois)
qpois <- glm(n_polls ~ closeness10 + year, family = quasipoisson, data = coverage)
coverage_rr <- tidy(qpois) |>
  mutate(rr = exp(estimate),
         rr_low = exp(estimate - qt(0.975, df.residual(qpois)) * std.error),
         rr_high = exp(estimate + qt(0.975, df.residual(qpois)) * std.error))

# ---- 4. Convergence ---------------------------------------------------------
convergence <- polls_all |>
  mutate(bin = cut(days_before, breaks = c(-1, 7, 14, 30, 60, 180),
                   labels = c("0-7", "8-14", "15-30", "31-60", "61-180"))) |>
  group_by(year, bin, state) |>
  filter(n() >= 3) |>
  summarise(sd_margin = sd(poll_margin_2p), mean_error = mean(error_2p), .groups = "drop") |>
  group_by(year, bin) |>
  summarise(states = n(), sd_margin = mean(sd_margin), mean_error = mean(mean_error),
            .groups = "drop") |>
  mutate(bin = fct_rev(bin))

saveRDS(
  list(sensitivity = sensitivity, pois_dispersion = pois_dispersion,
       coverage_rr = coverage_rr, convergence = convergence,
       glance_pois = glance(pois)),
  file.path(paths$models, "sensitivity.rds")
)
print(sensitivity, width = 200)
print(pois_dispersion)
print(coverage_rr)
print(convergence)

# =============================================================================
# Part 7: Figures
# =============================================================================

polls  <- read_clean_polls()
res_a  <- readRDS(file.path(paths$models, "analysis_a.rds"))
res_b  <- readRDS(file.path(paths$models, "analysis_b.rds"))
res_c  <- readRDS(file.path(paths$models, "analysis_c.rds"))
res_s  <- readRDS(file.path(paths$models, "sensitivity.rds"))
coverage <- read_csv(file.path(paths$clean, "coverage_counts.csv"), show_col_types = FALSE)

base <- 7
year_labels <- c("2012" = "a   2012 election", "2016" = "b   2016 election")
x_error_lab <- "Polling error (percentage points; > 0 = too favourable to the Democrat)"

# ---- Figure 1: poll errors cluster by state (sub-question a) ----------------
fig1_data <- polls |>
  group_by(year, state) |>
  filter(n() >= min_polls_figure1) |>
  mutate(state_mean = mean(error_2p), state_median = median(error_2p)) |>
  ungroup() |>
  mutate(
    state_label = nice_state(state),
    y_key = paste(state_label, year, sep = "___"),
    y_key = fct_reorder(y_key, state_median + 1000 * (year == 2016))
  )
lim1 <- ceiling(max(abs(fig1_data$state_mean)))

fig1 <- ggplot(fig1_data, aes(x = error_2p, y = y_key)) +
  geom_vline(xintercept = 0, linetype = "dashed", linewidth = 0.3, colour = "grey40") +
  geom_boxplot(aes(fill = state_mean), width = 0.7, linewidth = 0.25,
               outlier.size = 0.5, outlier.colour = pal$ink, colour = pal$ink) +
  stat_summary(fun = mean, geom = "point", shape = 3, size = 1.4, stroke = 0.45,
               colour = pal$ink) +
  scale_fill_gradientn(colours = pal$div, limits = c(-lim1, lim1),
                       oob = scales::squish, breaks = seq(-10, 10, 5),
                       name = paste0("Mean error of the state's polls (pts):  ",
                                     "red = Republican overstated,  blue = Democrat overstated")) +
  scale_y_discrete(labels = \(x) sub("___.*", "", x)) +
  facet_wrap(~year, scales = "free_y", labeller = as_labeller(year_labels)) +
  labs(x = x_error_lab, y = NULL) +
  theme_sci(base) +
  theme(legend.position = "bottom",
        legend.key.width = unit(14, "mm"), legend.key.height = unit(2.2, "mm"),
        panel.grid.major.y = element_blank()) +
  guides(fill = guide_colourbar(title.position = "top", title.hjust = 0.5))
save_sci(fig1, "fig1_state_errors", fig_width["double"], 112)

# ---- Figure 2: shared error vs partisan lean (sub-question b) ---------------
states <- res_b$states |> mutate(year = factor(year))
int_coef <- res_b$int
fit_int <- lm(mean_error_2p ~ lean10 * year, data = states, weights = n_polls)
line_grid <- expand_grid(rep_lean_prev = seq(-50, 50, by = 1),
                         year = factor(c(2012, 2016))) |>
  mutate(lean10 = rep_lean_prev / 10)
pred2 <- predict(fit_int, newdata = line_grid, interval = "confidence")
line_grid <- bind_cols(line_grid, as_tibble(pred2))

key_states <- c("MICHIGAN", "PENNSYLVANIA", "WISCONSIN", "OHIO", "FLORIDA", "NORTH CAROLINA",
                "CALIFORNIA", "TEXAS")
fig2_data <- states |>
  filter(state != "DISTRICT OF COLUMBIA") |>
  mutate(label = if_else(state %in% key_states, nice_state(state), NA_character_))

fig2 <- ggplot(fig2_data, aes(x = rep_lean_prev, y = mean_error_2p)) +
  geom_hline(yintercept = 0, linetype = "dashed", linewidth = 0.3, colour = "grey40") +
  geom_vline(xintercept = 0, linetype = "dotted", linewidth = 0.3, colour = "grey60") +
  geom_ribbon(data = line_grid, aes(x = rep_lean_prev, ymin = lwr, ymax = upr),
              inherit.aes = FALSE, fill = "grey80", alpha = 0.6) +
  geom_line(data = line_grid, aes(x = rep_lean_prev, y = fit), inherit.aes = FALSE,
            linewidth = 0.5, colour = pal$ink) +
  geom_point(aes(size = n_polls, fill = rep_lean_prev), shape = 21, stroke = 0.25,
             colour = pal$ink) +
  geom_text_repel(aes(label = label), size = 2.1, family = sci_font, na.rm = TRUE,
                  min.segment.length = 0, segment.size = 0.2, box.padding = 0.3,
                  seed = 1) +
  scale_fill_gradientn(colours = rev(pal$div), limits = c(-40, 40), oob = scales::squish,
                       name = "Republican lean\nat previous\nelection (pts)") +
  scale_size(range = c(0.8, 4.5), breaks = c(5, 20, 60), name = "Polls in\nstate") +
  scale_x_continuous(limits = c(-50, 50), breaks = seq(-40, 40, 20)) +
  facet_wrap(~year, labeller = as_labeller(year_labels)) +
  labs(x = "Republican two-party margin at the previous election (percentage points)",
       y = "Mean polling error of the state (pts)") +
  theme_sci(base) +
  theme(legend.position = "right")
save_sci(fig2, "fig2_lean", fig_width["double"], 80)

# ---- Figure 3: what averaging removes (sub-question c) ----------------------
avg <- res_c$avg |>
  mutate(direction = if_else(mean_error_2p > 0, "Democrat overstated", "Republican overstated"))
lab3 <- res_c$avg_by_year |>
  mutate(label = sprintf("Error removed by\naveraging: %.0f%%", 100 * reduction_overall))
lim3 <- ceiling(max(c(avg$mae_single, avg$abs_error_of_avg)))

fig3 <- ggplot(avg, aes(x = mae_single, y = abs_error_of_avg)) +
  geom_abline(slope = 1, intercept = 0, linetype = "dashed", linewidth = 0.3, colour = "grey40") +
  annotate("text", x = lim3 * 0.98, y = lim3 * 0.93, label = "No gain from\naveraging",
           hjust = 1, size = 2.1, family = sci_font, colour = "grey30") +
  geom_point(aes(size = n_polls, fill = direction), shape = 21, stroke = 0.25,
             colour = pal$ink, alpha = 0.9) +
  geom_text(data = lab3, aes(x = 0.3, y = lim3 * 0.98, label = label), hjust = 0, vjust = 1,
            size = 2.3, family = sci_font, fontface = "bold", inherit.aes = FALSE) +
  scale_fill_manual(values = c("Democrat overstated" = pal$dem, "Republican overstated" = pal$rep),
                    name = "Direction of the\nstate's average error") +
  scale_size(range = c(0.8, 4.5), breaks = c(5, 20, 60), name = "Polls in\nstate") +
  coord_equal(xlim = c(0, lim3), ylim = c(0, lim3)) +
  facet_wrap(~year, labeller = as_labeller(year_labels)) +
  labs(x = "Mean absolute error of a single poll (pts)",
       y = "Absolute error of the state's poll average (pts)") +
  theme_sci(base) +
  guides(fill = guide_legend(override.aes = list(size = 2.5)))
save_sci(fig3, "fig3_averaging", fig_width["double"], 88)

# ---- Figure 4: probability that a single poll names the wrong winner (c) ----
pc <- res_c$pred_curve
obs4 <- res_c$logit_data |>
  mutate(prop = n_wrong / n_called, year = factor(year)) |>
  filter(closeness_prev <= 30)

fig4 <- ggplot() +
  geom_ribbon(data = pc, aes(x = closeness_prev, ymin = low, ymax = high, fill = year),
              alpha = 0.18) +
  geom_point(data = obs4, aes(x = closeness_prev, y = prop, size = n_called,
                              colour = year, shape = year),
             stroke = 0.4, alpha = 0.75) +
  geom_line(data = pc, aes(x = closeness_prev, y = prob, colour = year, linetype = year),
            linewidth = 0.6) +
  scale_colour_manual(values = pal$year, name = "Election") +
  scale_fill_manual(values = pal$year, name = "Election") +
  scale_linetype_manual(values = c("2012" = "solid", "2016" = "dashed"), name = "Election") +
  scale_shape_manual(values = c("2012" = 1, "2016" = 2), name = "Election") +
  scale_size_area(max_size = 3.5, breaks = c(5, 20, 60), name = "Polls in\nstate") +
  scale_y_continuous(labels = scales::percent, limits = c(0, 1)) +
  labs(x = "Two-party margin at the previous election (absolute, percentage points)",
       y = "Polls naming the wrong winner") +
  theme_sci(base) +
  theme(legend.position = "right")
save_sci(fig4, "fig4_wrong_winner", fig_width["onehalf"], 72)

# ---- A1: where the polls were (coverage) ------------------------------------
cov <- coverage |>
  mutate(state_label = nice_state(state)) |>
  group_by(state_label) |>
  mutate(order_key = mean(closeness_prev)) |>
  ungroup() |>
  mutate(state_label = fct_reorder(state_label, -order_key))
fig_a1 <- ggplot(cov, aes(x = factor(year), y = state_label, fill = n_polls)) +
  geom_tile(colour = "white", linewidth = 0.4) +
  geom_text(aes(label = n_polls, colour = n_polls > 40), size = 1.9, family = sci_font) +
  scale_fill_gradientn(colours = c("white", pal$seq), values = scales::rescale(c(0, 1, 10, 40, 110)),
                       name = "Polls") +
  scale_colour_manual(values = c("FALSE" = pal$ink, "TRUE" = "white"), guide = "none") +
  labs(x = "Election", y = "State (ordered from closest to least close at the previous election)") +
  theme_sci(6) +
  theme(axis.line = element_blank(), axis.ticks = element_blank(), panel.grid.major = element_blank())
save_sci(fig_a1, "figA1_coverage", fig_width["single"], 175)

# ---- A2: house effects ------------------------------------------------------
house <- res_a$house |>
  mutate(
    signif = p_holm < 0.05,
    fill_cat = case_when(signif & effect > 0 ~ "Democrat overstated (Holm p < 0.05)",
                         signif & effect < 0 ~ "Republican overstated (Holm p < 0.05)",
                         TRUE ~ "Not significant after Holm"),
    # Alphabetical with "Other" last: the figure is not a ranking.
    pollster = paste0(pollster, " (", n_polls, ")"),
    pollster = factor(pollster, levels = rev(pollster))
  )
fig_a2 <- ggplot(house, aes(x = effect, y = pollster)) +
  geom_vline(xintercept = 0, linetype = "dashed", linewidth = 0.3, colour = "grey40") +
  geom_errorbarh(aes(xmin = simul_low, xmax = simul_high), height = 0, linewidth = 0.3) +
  geom_point(aes(fill = fill_cat), shape = 21, size = 1.8, stroke = 0.3) +
  scale_fill_manual(values = c("Democrat overstated (Holm p < 0.05)" = pal$dem,
                               "Republican overstated (Holm p < 0.05)" = pal$rep,
                               "Not significant after Holm" = "white"), name = NULL) +
  labs(x = "House effect vs the average organisation (pts, simultaneous 95% interval)",
       y = "Polling organisation (number of polls)") +
  theme_sci(6.5) +
  theme(legend.position = "bottom", legend.direction = "vertical")
save_sci(fig_a2, "figA2_house_effects", fig_width["onehalf"], 135)

# ---- A3: assumption checks for model M2 -------------------------------------
# The only poll of a state-year has leverage 1, so no standardised residual.
d2 <- res_a$diag_m2 |> filter(is.finite(.std.resid))
p_a3a <- ggplot(d2, aes(.fitted, .resid)) +
  geom_hline(yintercept = 0, linewidth = 0.3, colour = "grey40") +
  geom_point(size = 0.4, alpha = 0.35, colour = pal$ink) +
  geom_smooth(method = "loess", formula = y ~ x, se = FALSE, linewidth = 0.5, colour = pal$rep) +
  labs(x = "Fitted value (pts)", y = "Residual (pts)", tag = "a")
p_a3b <- ggplot(d2, aes(sample = .std.resid)) +
  stat_qq(size = 0.4, alpha = 0.35, colour = pal$ink) +
  stat_qq_line(linewidth = 0.4, colour = pal$rep) +
  labs(x = "Theoretical normal quantile", y = "Standardised residual", tag = "b")
p_a3c <- ggplot(d2, aes(.fitted, sqrt(abs(.std.resid)))) +
  geom_point(size = 0.4, alpha = 0.35, colour = pal$ink) +
  geom_smooth(method = "loess", formula = y ~ x, se = FALSE, linewidth = 0.5, colour = pal$rep) +
  labs(x = "Fitted value (pts)", y = expression(sqrt("|standardised residual|")), tag = "c")
p_a3d <- ggplot(d2, aes(x = year, y = .resid)) +
  geom_boxplot(aes(fill = year), width = 0.5, linewidth = 0.3, outlier.size = 0.4) +
  scale_fill_manual(values = c("2012" = "grey85", "2016" = pal$div[4]), guide = "none") +
  labs(x = "Election", y = "Residual (pts)", tag = "d")
fig_a3 <- (p_a3a | p_a3b) / (p_a3c | p_a3d) & theme_sci(base)
save_sci(fig_a3, "figA3_diagnostics_m2", fig_width["double"], 120)

# ---- A4: assumption checks for the state-level model ------------------------
db <- res_b$diag_b |>
  mutate(idx = row_number(),
         lab = if_else(rank(-.cooksd) <= 3, paste(nice_state(state), year), NA_character_))
p_a4a <- ggplot(db, aes(.fitted, .resid)) +
  geom_hline(yintercept = 0, linewidth = 0.3, colour = "grey40") +
  geom_point(aes(size = n_polls), shape = 21, fill = "grey80", stroke = 0.25) +
  scale_size_area(max_size = 3, guide = "none") +
  labs(x = "Fitted value (pts)", y = "Residual (pts)", tag = "a")
p_a4b <- ggplot(db, aes(sample = .std.resid)) +
  stat_qq(size = 0.8, colour = pal$ink) +
  stat_qq_line(linewidth = 0.4, colour = pal$rep) +
  labs(x = "Theoretical normal quantile", y = "Standardised residual", tag = "b")
p_a4c <- ggplot(db, aes(idx, .cooksd)) +
  geom_segment(aes(xend = idx, yend = 0), linewidth = 0.3, colour = "grey50") +
  geom_text_repel(aes(label = lab), size = 2, family = sci_font, na.rm = TRUE, seed = 1) +
  labs(x = "State-year (row)", y = "Cook's distance", tag = "c")
fig_a4 <- (p_a4a | p_a4b | p_a4c) & theme_sci(base)
save_sci(fig_a4, "figA4_diagnostics_state", fig_width["double"], 62)

# ---- A5: logistic model - ROC curve and binned residuals --------------------
auc <- res_c$auc_ci
p_a5a <- ggplot(res_c$roc_df, aes(fpr, tpr)) +
  geom_abline(linetype = "dashed", linewidth = 0.3, colour = "grey50") +
  geom_step(linewidth = 0.5, colour = pal$dem, direction = "vh") +
  annotate("text", x = 0.55, y = 0.15, size = 2.3, family = sci_font,
           label = sprintf("AUC = %.2f (95%% CI %.2f-%.2f)", auc[2], auc[1], auc[3])) +
  coord_equal() +
  labs(x = "1 - specificity", y = "Sensitivity", tag = "a")
p_a5b <- ggplot(res_c$binned, aes(pred, resid)) +
  geom_hline(yintercept = 0, linewidth = 0.3, colour = "grey40") +
  geom_line(aes(y = se2), linetype = "dashed", linewidth = 0.3, colour = "grey50") +
  geom_line(aes(y = -se2), linetype = "dashed", linewidth = 0.3, colour = "grey50") +
  geom_point(size = 1.2, colour = pal$ink) +
  labs(x = "Mean predicted probability (decile of polls)",
       y = "Observed - predicted proportion", tag = "b")
fig_a5 <- (p_a5a | p_a5b) & theme_sci(base)
save_sci(fig_a5, "figA5_logistic_checks", fig_width["double"], 72)

# ---- A6: convergence of polls over the campaign -----------------------------
conv <- res_s$convergence |> mutate(year = factor(year))
p_a6a <- ggplot(conv, aes(bin, sd_margin, group = year, colour = year, linetype = year)) +
  geom_line(linewidth = 0.5) + geom_point(aes(shape = year), size = 1.3) +
  labs(x = "Days before Election Day", y = "Spread between polls\nof a state (SD, pts)", tag = "a")
p_a6b <- ggplot(conv, aes(bin, mean_error, group = year, colour = year, linetype = year)) +
  geom_hline(yintercept = 0, linewidth = 0.3, colour = "grey40") +
  geom_line(linewidth = 0.5) + geom_point(aes(shape = year), size = 1.3) +
  labs(x = "Days before Election Day", y = "Mean error of the\nstate's polls (pts)", tag = "b")
fig_a6 <- (p_a6a | p_a6b) + plot_layout(guides = "collect") &
  scale_colour_manual(values = pal$year, name = "Election") &
  scale_linetype_manual(values = c("2012" = "solid", "2016" = "dashed"), name = "Election") &
  scale_shape_manual(values = c("2012" = 16, "2016" = 17), name = "Election") &
  theme_sci(base)
save_sci(fig_a6, "figA6_convergence", fig_width["double"], 62)

message("Figures written to ", paths$figures)
