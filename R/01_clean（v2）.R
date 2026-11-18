if (!dir.exists("data/raw") && dir.exists("../data/raw")) setwd("..")

# ---- Packages ---------------------------------------------------------------
suppressPackageStartupMessages(library(tidyverse))

# ---- Folder paths -----------------------------------------------------------
paths <- list(raw = "data/raw", clean = "data/clean")
dir.create(paths$clean, showWarnings = FALSE, recursive = TRUE)

# ---- Study-design constants -------------------------------------------------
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

# =============================================================================
# Part 1: Cleaning the data
# =============================================================================

log_steps <- list()
log_step <- function(data, step, note) {
  log_steps[[length(log_steps) + 1]] <<- tibble(
    step = step,
    polls_2012 = sum(data$year == 2012),
    polls_2016 = sum(data$year == 2016),
    note = note
  )
  data
}

# ---- 1. Read the two poll files ---------------------------------------------
# Read every column as text, then convert each one on purpose.
read_polls <- function(file, year, dem_col, rep_col) {
  read_csv(file.path(paths$raw, file),
           col_types = cols(.default = col_character()),
           na = c("", "NA")) |>
    transmute(
      year         = year,
      poll_id      = poll_id,
      slug         = poll_info,
      pollster_raw = pollster,
      start_date   = as.Date(start_date),
      end_date     = as.Date(end_date),
      population   = sample_subpopulation,
      sample_size  = suppressWarnings(parse_number(sample_size)),
      mode         = mode,
      partisanship = partisanship,
      dem          = parse_number(.data[[dem_col]]),
      rep          = parse_number(.data[[rep_col]]),
      undecided    = parse_number(Undecided)
    )
}

polls_raw <- bind_rows(
  read_polls("state_polls_2012.csv", 2012, dem_col = "Obama",   rep_col = "Romney"),
  read_polls("state_polls_2016.csv", 2016, dem_col = "Clinton", rep_col = "Trump")
) |>
  log_step("1. Raw poll files", "All rows in the two HuffPost Pollster files")

# ---- 2. State name from the poll's web slug ---------------------------------
polls <- polls_raw |>
  mutate(
    state = str_match(slug, "^\\d{4}-(.*?)-president")[, 2],
    state = str_to_upper(str_replace_all(state, "-", " ")),
    state = case_when(
      state %in% c("WASHINGTON DC", "WASHINGTON D C") ~ "DISTRICT OF COLUMBIA",
      TRUE ~ state
    )
  )

# ---- 3. Keep the analysis window --------------------------------------------
polls <- polls |>
  mutate(days_before = as.numeric(election_day[as.character(year)] - end_date)) |>
  filter(days_before >= 0, days_before <= window_days) |>
  log_step("2. 180-day window", "Polls ending 0-180 days before Election Day")

# ---- 4. Fix impossible values -----------------------------------------------
n_bad_n <- sum(polls$sample_size <= 0, na.rm = TRUE)
polls <- polls |>
  mutate(sample_size = if_else(sample_size <= 0, NA_real_, sample_size)) |>
  log_step("3. Impossible sample sizes", paste(n_bad_n, "sample sizes <= 0 set to missing (poll kept)"))

# ---- 5. Polling organisation ------------------------------------------------
# Map pollster text to the organisation that ran the poll; first match wins.
firm_rules <- tribble(
  ~pattern,                 ~firm,
  "^PPP",                   "Public Policy Polling",
  "Ipsos",                  "Ipsos",
  "SurveyMonkey",           "SurveyMonkey",
  "Pulse Opinion",          "Pulse Opinion Research",
  "Rasmussen",              "Rasmussen Reports",
  "CVOTER",                 "CVoter",
  "Quinnipiac",             "Quinnipiac University",
  "YouGov",                 "YouGov",
  "Marist",                 "Marist College",
  "SurveyUSA",              "SurveyUSA",
  "Gravis",                 "Gravis Marketing",
  "We Ask America",         "We Ask America",
  "Monmouth",               "Monmouth University",
  "Marquette",              "Marquette Law School",
  "^ARG$",                  "American Research Group",
  "Purple Strategies",      "Purple Strategies",
  "^CNN",                   "CNN/ORC",
  "Remington",              "Remington Research Group",
  "Suffolk",                "Suffolk University",
  "Mason-Dixon",            "Mason-Dixon",
  "Siena",                  "Siena College",
  "UNH",                    "University of New Hampshire",
  "Lucid",                  "Lucid",
  "Roanoke",                "Roanoke College",
  "Opinion Savvy",          "Opinion Savvy",
  "^FOX|^Fox News",         "Fox News",
  "Emerson",                "Emerson College",
  "Selzer",                 "Selzer & Co.",
  "Glengariff",             "Glengariff Group",
  "EPIC-MRA",               "EPIC-MRA",
  "Muhlenberg",             "Muhlenberg College",
  "Morning Consult",        "Morning Consult",
  "Grove Insight",          "Grove Insight",
  "GQR",                    "Greenberg Quinlan Rosner",
  "Franklin and Marshall",  "Franklin & Marshall College"
)

map_firm <- function(x) {
  out <- rep(NA_character_, length(x))
  for (i in seq_len(nrow(firm_rules))) {
    hit <- is.na(out) & str_detect(x, firm_rules$pattern[i])
    out[hit] <- firm_rules$firm[i]
  }
  fallback <- str_trim(str_remove(str_remove(x, "/.*$"), "\\s*\\(.*$"))
  coalesce(out, fallback)
}

polls <- polls |> mutate(pollster_firm = map_firm(pollster_raw))

# Organisations with fewer than 10 polls are grouped as "Other".
firm_counts <- count(polls, pollster_firm, name = "n_polls_firm")
polls <- polls |>
  left_join(firm_counts, by = "pollster_firm") |>
  mutate(pollster_group = if_else(n_polls_firm >= min_polls_pollster,
                                  pollster_firm, "Other"))

# ---- 6. Surveys published for several states --------------------------------
polls <- polls |>
  group_by(year, poll_id) |>
  mutate(multi_state_release = n() > 1) |>
  ungroup()

# ---- 7. Certified results ---------------------------------------------------
results_raw <- read_csv(
  file.path(paths$raw, "1976-2024-president.csv"),
  col_types = cols(
    .default = col_character(),
    year = col_double(),
    candidatevotes = col_double(),
    totalvotes = col_double(),
    writein = col_logical()
  )
)

# Sum each nominee's votes over all ballot lines (fusion voting in New York).
nominee_votes <- results_raw |>
  filter(year %in% nominees$year) |>
  inner_join(nominees, by = "year", relationship = "many-to-many") |>
  filter(str_detect(candidate, pattern)) |>
  group_by(year, state, state_po, party) |>
  summarise(votes = sum(candidatevotes), .groups = "drop") |>
  pivot_wider(names_from = party, values_from = votes, names_prefix = "votes_")

state_totals <- results_raw |>
  filter(year %in% nominees$year) |>
  distinct(year, state, totalvotes)

state_results <- nominee_votes |>
  left_join(state_totals, by = c("year", "state")) |>
  mutate(
    dem_share_total = 100 * votes_dem / totalvotes,
    rep_share_total = 100 * votes_rep / totalvotes,
    margin_total    = dem_share_total - rep_share_total,
    margin_2p       = 100 * (votes_dem - votes_rep) / (votes_dem + votes_rep),
    winner          = if_else(votes_dem > votes_rep, "Democrat", "Republican")
  )
stopifnot(all(count(state_results, year)$n == 51))

# ---- 8. Join polls to the current and the previous result -------------------
prev_results <- state_results |>
  transmute(year = year + 4, state, margin_2p_prev = margin_2p)

polls <- polls |>
  left_join(select(state_results, year, state, state_po, margin_total, margin_2p, winner),
            by = c("year", "state")) |>
  left_join(prev_results, by = c("year", "state"))
stopifnot(!anyNA(polls$margin_2p), !anyNA(polls$margin_2p_prev))

# ---- 9. Derived variables ---------------------------------------------------
polls <- polls |>
  mutate(
    # Main outcome: two-party error, > 0 = poll too favourable to the Democrat.
    poll_margin_2p = 100 * (dem - rep) / (dem + rep),
    error_2p       = poll_margin_2p - margin_2p,
    abs_error_2p   = abs(error_2p),
    error_raw      = (dem - rep) - margin_total,
    # Lean uses the PREVIOUS election to avoid a built-in correlation.
    rep_lean_prev  = -margin_2p_prev,
    closeness_prev = abs(margin_2p_prev),
    wrong_winner   = case_when(dem == rep ~ NA_real_,
                               (dem > rep) != (winner == "Democrat") ~ 1,
                               TRUE ~ 0),
    n_two_party    = sample_size * (dem + rep) / 100,
    sampling_sd    = 100 / sqrt(n_two_party),
    state_year     = paste(state, year, sep = "_")
  ) |>
  log_step("4. Joined to results", "Every poll matched to a certified state result and the previous result")

# ---- 10. Save the cleaned files ---------------------------------------------
polls_clean <- polls |>
  select(year, state, state_po, state_year, poll_id, pollster_raw, pollster_firm,
         pollster_group, start_date, end_date, days_before, population, mode,
         partisanship, sample_size, n_two_party, dem, rep, undecided,
         poll_margin_2p, margin_2p, margin_total, error_2p, abs_error_2p,
         error_raw, margin_2p_prev, rep_lean_prev, closeness_prev,
         wrong_winner, sampling_sd, multi_state_release) |>
  arrange(year, state, end_date)
write_csv(polls_clean, file.path(paths$clean, "polls_clean.csv"))
write_csv(state_results, file.path(paths$clean, "state_results.csv"))

state_year_summary <- polls_clean |>
  group_by(year, state, state_po, state_year) |>
  summarise(
    n_polls          = n(),
    mean_error_2p    = mean(error_2p),
    mae_single       = mean(abs_error_2p),
    abs_error_of_avg = abs(mean(error_2p)),
    n_wrong          = sum(wrong_winner, na.rm = TRUE),
    n_called         = sum(!is.na(wrong_winner)),
    rep_lean_prev    = first(rep_lean_prev),
    closeness_prev   = first(closeness_prev),
    margin_2p        = first(margin_2p),
    .groups = "drop"
  )
write_csv(state_year_summary, file.path(paths$clean, "state_year_summary.csv"))

coverage_counts <- state_results |>
  filter(year %in% c(2012, 2016)) |>
  select(year, state, state_po, margin_2p) |>
  left_join(prev_results, by = c("year", "state")) |>
  left_join(count(polls_clean, year, state, name = "n_polls"), by = c("year", "state")) |>
  mutate(n_polls = replace_na(n_polls, 0L), closeness_prev = abs(margin_2p_prev))
write_csv(coverage_counts, file.path(paths$clean, "coverage_counts.csv"))

pollster_lookup <- polls_clean |>
  count(pollster_raw, pollster_firm, pollster_group, name = "n_polls") |>
  arrange(pollster_group, desc(n_polls))
write_csv(pollster_lookup, file.path(paths$clean, "pollster_lookup.csv"))

cleaning_log <- bind_rows(log_steps)
write_csv(cleaning_log, file.path(paths$clean, "cleaning_log.csv"))

message("Cleaning finished: ", nrow(polls_clean), " polls, ",
        n_distinct(polls_clean$state_year), " state-years, ",
        n_distinct(polls_clean$pollster_group), " pollster groups.")
