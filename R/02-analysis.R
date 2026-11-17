# 02-analysis.R
# Loads the cleaned files and builds the data frames and helper functions that
# final-report.qmd uses. The models themselves are fitted in the report, in
# labelled chunks that are printed in the statistical appendix.

library(dplyr)
library(tidyr)
library(readr)
library(stringr)
library(ggplot2)
library(here)

# ---- Constants set by the research design -----------------------------------

window_days <- 180 # polls that ended within this many days of Election Day
org_threshold <- 10 # organisations with fewer polls are grouped as "Other"
min_polls_average <- 3 # polls needed before a state average is compared
min_polls_figure <- 5 # polls needed for a state to appear in the cluster figure
alpha_level <- 0.05

# ---- Data -------------------------------------------------------------------

clean_dir <- here("Data", "clean")
if (!file.exists(file.path(clean_dir, "polls_analysis.csv"))) {
  source(here("R", "01-clean.R"))
}

cleaning_log <- read_csv(file.path(clean_dir, "cleaning_log.csv"), show_col_types = FALSE)
state_results <- read_csv(file.path(clean_dir, "state_results.csv"), show_col_types = FALSE)
polls_clean <- read_csv(file.path(clean_dir, "polls_analysis.csv"), show_col_types = FALSE)

# Group small organisations and set the factor codings used by the models.
#  - year: treatment coding, 2012 as reference, so "2016" coefficients are
#    differences from 2012.
#  - organisation: deviation (sum-to-zero) coding, so each coefficient is a
#    departure from the average organisation instead of from an arbitrary
#    reference firm.
prepare_polls <- function(data, threshold = org_threshold) {
  large <- data |>
    count(firm) |>
    filter(n >= threshold) |>
    pull(firm)
  out <- data |>
    mutate(
      year = factor(election_year, levels = c(2012, 2016)),
      state_year = factor(paste(state, election_year)),
      org = factor(if_else(firm %in% large, firm, "Other")),
      population = factor(population,
                          levels = c("Likely Voters", "Registered Voters", "Adults")),
      lean10 = rep_lean_prev / 10,
      close5 = closeness_prev / 5,
      wrong = as.integer(wrong_winner),
      # Variance of a poll margin under simple random sampling (percentage
      # points squared); see the benchmark equation in the Method section.
      sampling_var = 100^2 * ((dem_support + rep_support) / 100 -
                                ((dem_support - rep_support) / 100)^2) / sample_size
    )
  contrasts(out$org) <- contr.sum(nlevels(out$org))
  out
}

# One row per state and election: the shared error is estimated by the mean
# error of that state's polls.
summarise_states <- function(data, response = "error") {
  data |>
    group_by(election_year, year, state, state_abb, rep_lean_prev, lean10,
             closeness_prev, actual_margin) |>
    summarise(
      n_polls = n(),
      mean_error = mean(.data[[response]]),
      se_error = sd(.data[[response]]) / sqrt(n_polls),
      mae_single = mean(abs(.data[[response]])),
      .groups = "drop"
    ) |>
    mutate(
      abs_error_average = abs(mean_error),
      ci_low = mean_error - qt(0.975, pmax(n_polls - 1, 1)) * se_error,
      ci_high = mean_error + qt(0.975, pmax(n_polls - 1, 1)) * se_error
    )
}

polls <- prepare_polls(polls_clean)
state_level <- summarise_states(polls)

# States polled in both elections, side by side, for the persistence model.
both_years <- state_level |>
  select(state, election_year, mean_error, n_polls, lean10) |>
  pivot_wider(names_from = election_year,
              values_from = c(mean_error, n_polls, lean10)) |>
  drop_na()

# Polls that named a leader (tied polls cannot be right or wrong).
polls_led <- filter(polls, !is.na(wrong))

# Benchmark: SD a poll margin would have if sampling were the only error.
sampling_sd <- function(data) sqrt(mean(data$sampling_var, na.rm = TRUE))

# ---- Helpers ----------------------------------------------------------------

fmt <- function(x, digits = 1) formatC(x, format = "f", digits = digits, big.mark = ",")
fmt_int <- function(x) formatC(x, format = "d", big.mark = ",")
fmt_p <- function(p) ifelse(p < 0.001, "< 0.001", paste("=", formatC(p, format = "f", digits = 3)))
fmt_ci <- function(low, high, digits = 1) paste0(fmt(low, digits), " to ", fmt(high, digits))

# All house effects under deviation coding, including the last level, whose
# effect is minus the sum of the others and so has no coefficient of its own.
house_effects <- function(model, data) {
  k <- nlevels(data$org)
  idx <- grep("^org", names(coef(model)))
  cmat <- contr.sum(k)
  est <- drop(cmat %*% coef(model)[idx])
  se <- sqrt(diag(cmat %*% vcov(model)[idx, idx] %*% t(cmat)))
  p_raw <- 2 * pt(abs(est / se), df.residual(model), lower.tail = FALSE)
  # Bonferroni-width intervals: simultaneous cover for all k organisations.
  crit <- qt(1 - alpha_level / (2 * k), df.residual(model))
  tibble(org = levels(data$org), estimate = est, std_error = se,
         p_holm = p.adjust(p_raw, method = "holm"),
         low = est - crit * se, high = est + crit * se,
         n_polls = as.integer(table(data$org)))
}

# Regression table: estimate with its 95% confidence interval underneath.
# `terms` maps coefficient names to the labels shown to the reader.
reg_table <- function(models, terms, digits = 2, vcovs = NULL, exponentiate = FALSE) {
  cols <- lapply(seq_along(models), function(i) {
    m <- models[[i]]
    v <- if (is.null(vcovs)) vcov(m) else vcovs[[i]]
    est <- coef(m)
    se <- sqrt(diag(v))
    crit <- if (inherits(m, "glm")) qnorm(0.975) else qt(0.975, df.residual(m))
    low <- est - crit * se
    high <- est + crit * se
    if (exponentiate) {
      est <- exp(est)
      low <- exp(low)
      high <- exp(high)
    }
    hit <- match(names(terms), names(est))
    as.vector(rbind(
      ifelse(is.na(hit), "", fmt(est[hit], digits)),
      ifelse(is.na(hit), "", paste0("[", fmt(low[hit], digits), ", ", fmt(high[hit], digits), "]"))
    ))
  })
  out <- as.data.frame(cols, stringsAsFactors = FALSE)
  names(out) <- names(models)
  cbind(Term = as.vector(rbind(unname(terms), "")), out)
}

# Year is shown by shape and line type as well as colour, and never in red or
# blue, which are reserved for party direction.
year_colours <- c("2012" = "#E69F00", "2016" = "#5D3A9B")
year_shapes <- c("2012" = 16, "2016" = 17)
year_lines <- c("2012" = "solid", "2016" = "longdash")

theme_report <- function(base_size = 10) {
  theme_minimal(base_size = base_size) +
    theme(panel.grid.minor = element_blank(),
          strip.text = element_text(face = "bold"),
          legend.position = "bottom")
}

# Residual plots built by hand so they work for weighted models too.
diagnostic_data <- function(model) {
  tibble(fitted = fitted(model),
         std_resid = rstandard(model),
         cooks = cooks.distance(model),
         index = seq_along(fitted(model)))
}

plot_diagnostics <- function(model) {
  d <- diagnostic_data(model)
  qq <- qqnorm(d$std_resid, plot.it = FALSE)
  d$theoretical <- qq$x
  base <- theme_report(8)
  list(
    ggplot(d, aes(fitted, std_resid)) +
      geom_hline(yintercept = 0, linetype = "dashed") +
      geom_point(alpha = 0.3, size = 0.7) +
      geom_smooth(se = FALSE, colour = "black", linewidth = 0.6, method = "loess",
                  formula = y ~ x) +
      labs(x = "Fitted value", y = "Standardised residual", title = "Residuals vs fitted") +
      base,
    ggplot(d, aes(theoretical, std_resid)) +
      geom_abline(linetype = "dashed") +
      geom_point(alpha = 0.3, size = 0.7) +
      labs(x = "Normal quantile", y = "Standardised residual", title = "Normal Q-Q") +
      base,
    ggplot(d, aes(fitted, sqrt(abs(std_resid)))) +
      geom_point(alpha = 0.3, size = 0.7) +
      geom_smooth(se = FALSE, colour = "black", linewidth = 0.6, method = "loess",
                  formula = y ~ x) +
      labs(x = "Fitted value", y = "Square root of |standardised residual|",
           title = "Scale-location") +
      base,
    ggplot(d, aes(index, cooks)) +
      geom_col(width = 1, fill = "grey30") +
      labs(x = "Observation", y = "Cook's distance", title = "Cook's distance") +
      base
  )
}

# The headline numbers of the report, recomputed on any variation of the data
# or of the organisation-grouping rule. Used for the sensitivity table.
key_numbers <- function(data, threshold = org_threshold, response = "error") {
  d <- prepare_polls(data, threshold)
  d$y <- d[[response]]
  fit_state <- lm(y ~ state_year, data = d)
  fit_org <- lm(y ~ state_year + org, data = d)
  states <- summarise_states(d, response)
  fit_lean <- lm(mean_error ~ lean10 + year, data = states, weights = n_polls)
  fit_wrong <- glm(wrong ~ close5 + year, family = binomial, data = filter(d, !is.na(wrong)))
  averaging <- states |>
    filter(n_polls >= min_polls_average) |>
    group_by(year) |>
    summarise(reduction = 100 * (1 - mean(abs_error_average) / mean(mae_single)))
  tibble(
    n_polls = nrow(d),
    share_state_year = 100 * summary(fit_state)$r.squared,
    share_org = 100 * (summary(fit_org)$r.squared - summary(fit_state)$r.squared),
    resid_sd = sigma(fit_org),
    sampling_sd = sampling_sd(d),
    lean_slope = coef(fit_lean)[["lean10"]],
    shift_2016 = coef(fit_lean)[["year2016"]],
    reduction_2012 = averaging$reduction[averaging$year == "2012"],
    reduction_2016 = averaging$reduction[averaging$year == "2016"],
    odds_ratio_2016 = exp(coef(fit_wrong)[["year2016"]])
  )
}

# Regression table for the report. Uses modelsummary (tinytable backend, which
# renders cleanly to PDF) with readable term names and only the fit statistics
# we discuss. If modelsummary is not installed, the same table is built with
# reg_table() and kableExtra so the report still renders.
model_table <- function(models, terms, gof, vcovs = NULL, exponentiate = FALSE,
                        digits = 2, fallback_fit = NULL) {
  if (requireNamespace("modelsummary", quietly = TRUE)) {
    args <- list(models, coef_map = terms, gof_map = gof, statistic = "conf.int",
                 exponentiate = exponentiate, fmt = digits)
    if (!is.null(vcovs)) args$vcov <- vcovs
    return(do.call(modelsummary::modelsummary, args))
  }
  out <- reg_table(models, terms, digits = digits, vcovs = vcovs, exponentiate = exponentiate)
  if (!is.null(fallback_fit)) out <- rbind(out, fallback_fit)
  out |>
    kableExtra::kbl(booktabs = TRUE, align = paste0("l", strrep("r", length(models))),
                    linesep = "", row.names = FALSE) |>
    kableExtra::kable_styling(font_size = 9) |>
    kableExtra::row_spec(2 * length(terms), hline_after = TRUE)
}
