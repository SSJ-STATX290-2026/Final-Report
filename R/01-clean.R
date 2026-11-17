# 01-clean.R
# Turns the three untouched files in Data/raw/ into the analysis files in
# Data/clean/. Run from the project root: source("R/01-clean.R").
#
# Guiding rule (carried over from the exploratory report): flag, do not
# silently repair. Every exclusion is counted in the cleaning log so
# the report can state how many rows each decision removed.

library(dplyr)
library(readr)
library(stringr)
library(tidyr)
library(lubridate)
library(here)

raw_dir <- here("Data", "raw")
clean_dir <- here("Data", "clean")
dir.create(clean_dir, showWarnings = FALSE, recursive = TRUE)

election_day <- c("2012" = as.Date("2012-11-06"), "2016" = as.Date("2016-11-08"))
window_days <- 180 # analysis window, as in the exploratory report

# ---- 1. Certified results ---------------------------------------------------

president_raw <- read_csv(
  file.path(raw_dir, "1976-2024-president.csv"),
  col_types = cols(.default = col_character(),
                   year = col_integer(),
                   candidatevotes = col_double(),
                   totalvotes = col_double())
)

# Nominees are identified by NAME, not by party label. New York (fusion voting)
# lists one nominee on several party lines and the party column labels only the
# main line, so filtering on party drops 2-4 points of each nominee's vote.
nominees <- tribble(
  ~year, ~party, ~candidate,
  2008L, "dem", "OBAMA, BARACK H.",
  2008L, "rep", "MCCAIN, JOHN",
  2012L, "dem", "OBAMA, BARACK H.",
  2012L, "rep", "ROMNEY, MITT",
  2016L, "dem", "CLINTON, HILLARY",
  2016L, "rep", "TRUMP, DONALD J."
)

state_results <- president_raw |>
  inner_join(nominees, by = c("year", "candidate")) |>
  group_by(year, state_upper = state, state_abb = state_po, party) |>
  summarise(votes = sum(candidatevotes),
            total_votes = first(totalvotes),
            .groups = "drop") |>
  pivot_wider(names_from = party, values_from = votes, names_glue = "{party}_votes") |>
  mutate(
    # Margin on all ballots cast: the same quantity a poll topline estimates.
    actual_margin = 100 * (dem_votes - rep_votes) / total_votes,
    # Two-party versions, used for partisan lean and a sensitivity analysis.
    actual_margin_two_party = 100 * (dem_votes - rep_votes) / (dem_votes + rep_votes)
  )

stopifnot(
  nrow(state_results) == 51 * 3,
  !anyNA(state_results$actual_margin),
  all(state_results$dem_votes + state_results$rep_votes <= state_results$total_votes)
)

# One 51-row lookup: full name, postal code and the slug used in the poll files.
state_lookup <- state_results |>
  distinct(state_upper, state_abb) |>
  mutate(
    state = str_to_title(state_upper),
    state = if_else(state_abb == "DC", "District of Columbia", state),
    state_slug = str_replace_all(str_to_lower(state_upper), " ", "-")
  ) |>
  select(state, state_abb, state_slug, state_upper)

# Partisan lean = Republican two-party margin at the PREVIOUS election. Using
# the current result would put the outcome on both sides of the regression.
results_long <- state_results |>
  left_join(select(state_lookup, state, state_abb), by = "state_abb") |>
  select(year, state, state_abb, dem_votes, rep_votes, total_votes,
         actual_margin, actual_margin_two_party)

previous <- results_long |>
  transmute(election_year = year + 4L, state_abb,
            rep_lean_prev = -actual_margin_two_party)

results_final <- results_long |>
  filter(year %in% c(2012L, 2016L)) |>
  rename(election_year = year) |>
  left_join(previous, by = c("election_year", "state_abb"))

stopifnot(nrow(results_final) == 102, !anyNA(results_final$rep_lean_prev))

# ---- 2. Polls ---------------------------------------------------------------

read_polls <- function(file, year, dem, rep) {
  read_csv(file.path(raw_dir, file),
           col_types = cols(.default = col_character())) |>
    transmute(
      election_year = year,
      poll_info, poll_id,
      pollster_raw = pollster,
      dem_support = as.numeric(.data[[dem]]),
      rep_support = as.numeric(.data[[rep]]),
      undecided = as.numeric(Undecided), # blank = not reported, kept as NA
      start_date = ymd(start_date),
      end_date = ymd(end_date),
      population = sample_subpopulation,
      sample_size = as.numeric(sample_size),
      mode, partisanship, partisan_affiliation
    )
}

polls_raw <- bind_rows(
  read_polls("state_polls_2012.csv", 2012L, "Obama", "Romney"),
  read_polls("state_polls_2016.csv", 2016L, "Clinton", "Trump")
)
n_raw <- nrow(polls_raw)

# Polling organisation: the firm that ran the poll, without sponsors or
# partisan tags. Rules are applied in order; the first match wins, so a firm
# that did the fieldwork is listed before the media partners it worked with.
firm_rules <- tribble(
  ~pattern, ~firm,
  "SurveyMonkey", "SurveyMonkey",
  "YouGov", "YouGov",
  "Marist", "Marist College",
  "Quinnipiac", "Quinnipiac University",
  "SurveyUSA", "SurveyUSA",
  "PPP", "Public Policy Polling",
  "Ipsos", "Ipsos",
  "CVOTER", "CVoter",
  "Rasmussen", "Rasmussen Reports",
  "Pulse", "Pulse Opinion Research",
  "Selzer", "Selzer & Co.",
  "Mason-Dixon", "Mason-Dixon",
  "Siena", "Siena College",
  "UNH", "University of New Hampshire",
  "Gravis", "Gravis Marketing",
  "Monmouth", "Monmouth University",
  "Suffolk", "Suffolk University",
  "Marquette", "Marquette Law School",
  "Mitchell", "Mitchell Research",
  "EPIC-MRA", "EPIC-MRA",
  "Glengariff", "Glengariff Group",
  "Dan Jones", "Dan Jones & Associates",
  "DHM", "DHM Research",
  "Landmark", "Landmark Communications",
  "GQR", "Greenberg Quinlan Rosner",
  "Garin-Hart-Yang|^Hart", "Garin-Hart-Yang",
  "McLaughlin", "McLaughlin & Associates",
  "DFM", "DFM Research",
  "Susquehanna", "Susquehanna Polling",
  "Opinion Savvy", "Opinion Savvy",
  "High Point", "High Point University",
  "Muhlenberg", "Muhlenberg College",
  "^Field", "Field Poll",
  "^FOX$|Fox News", "Fox News",
  "^CNN", "CNN/ORC",
  "Washington Post", "Washington Post",
  "Christopher Newport", "Christopher Newport University",
  "Castleton", "Castleton University",
  "Franklin and Marshall", "Franklin and Marshall College",
  "Hendrix", "Hendrix College",
  "Fort Hays", "Fort Hays State University",
  "WNEU", "Western New England University",
  "UMass Lowell", "UMass Lowell",
  "MassINC", "MassINC",
  "St Norbert", "St Norbert College",
  "JMC", "JMC Analytics",
  "JZ Analytics|Zogby", "Zogby",
  "Keating|OnSight", "Keating Research",
  "University of Cincinnati", "University of Cincinnati",
  "USC", "University of Southern California",
  "Albuquerque Journal", "Research & Polling",
  "OpinionWorks", "OpinionWorks",
  "Grove", "Grove Insight",
  "Mellman", "Mellman Group",
  "Lake Research", "Lake Research",
  "Anzalone", "Anzalone Liszt",
  "Magellan", "Magellan Strategies",
  "Remington", "Remington Research Group",
  "Emerson", "Emerson College",
  "Elway", "Elway Research",
  "InsiderAdvantage", "InsiderAdvantage",
  "Fairleigh Dickinson", "Fairleigh Dickinson University",
  "Dixie", "Dixie Strategies",
  "RABA", "RABA Research",
  "Civitas", "Civitas Institute",
  "^POS|Public Opinion Strategies", "Public Opinion Strategies",
  "Wenzel", "Wenzel Strategies",
  "Strategies 360", "Strategies 360",
  "Moore", "Moore Information",
  "NMB", "North Star Opinion Research",
  "Tarrance", "Tarrance Group",
  "Southern Illinois", "Southern Illinois University",
  "Texas Tribune", "University of Texas",
  "Morrison", "Morrison Institute",
  "Project New America", "Project New America"
)

standardise_firm <- function(x) {
  stripped <- str_squish(str_remove_all(x, "\\([^)]*\\)"))
  # Fallback: the first name before a slash (sponsors are listed after it).
  out <- str_squish(str_extract(stripped, "^[^/]+"))
  matched <- rep(FALSE, length(x))
  for (i in seq_len(nrow(firm_rules))) {
    hit <- !matched & str_detect(stripped, firm_rules$pattern[i])
    out[hit] <- firm_rules$firm[i]
    matched <- matched | hit
  }
  out
}

polls_all <- polls_raw |>
  mutate(
    state_slug = str_match(poll_info, "^\\d{4}-(.*)-president")[, 2],
    # The District of Columbia is spelled differently in each year's file.
    state_slug = if_else(str_detect(state_slug, "^washington-d"),
                         "district-of-columbia", state_slug),
    firm = standardise_firm(pollster_raw),
    # -1 is a "not reported" code that passes a casual range check.
    sample_size = if_else(sample_size <= 0, NA_real_, sample_size),
    days_before = as.integer(election_day[as.character(election_year)] - end_date)
  ) |>
  left_join(select(state_lookup, state, state_abb, state_slug), by = "state_slug")

stopifnot(!anyNA(polls_all$state), !anyNA(polls_all$end_date),
          !anyNA(polls_all$dem_support), !anyNA(polls_all$rep_support))

# A survey published separately for several states shares one poll_id. The
# state releases are kept (they are different estimates) but flagged, because
# they share a questionnaire, weighting scheme and field period.
polls_all <- polls_all |>
  group_by(election_year, poll_id) |>
  mutate(multi_state = n_distinct(state) > 1) |>
  ungroup()

polls_window <- polls_all |>
  filter(days_before >= 1, days_before <= window_days)
n_window <- nrow(polls_window)

polls_analysis <- polls_window |>
  inner_join(select(results_final, election_year, state_abb, actual_margin,
                    actual_margin_two_party, rep_lean_prev),
             by = c("election_year", "state_abb")) |>
  mutate(
    poll_margin = dem_support - rep_support,
    # Positive = poll too favourable to the Democrat.
    error = poll_margin - actual_margin,
    abs_error = abs(error),
    error_two_party = 100 * (dem_support - rep_support) /
      (dem_support + rep_support) - actual_margin_two_party,
    closeness_prev = abs(rep_lean_prev),
    # A tied poll names no leader, so it can be neither right nor wrong.
    wrong_winner = case_when(
      poll_margin == 0 ~ NA,
      TRUE ~ sign(poll_margin) != sign(actual_margin)
    ),
    poll_uid = paste(election_year, poll_id, state_abb, sep = "_")
  ) |>
  select(poll_uid, election_year, state, state_abb, firm, pollster_raw,
         start_date, end_date, days_before, sample_size, population, mode,
         partisanship, multi_state, dem_support, rep_support, undecided,
         poll_margin, actual_margin, error, abs_error, error_two_party,
         rep_lean_prev, closeness_prev, wrong_winner)

# poll_uid must be a key: one record per survey and state.
stopifnot(nrow(polls_analysis) == n_window,
          !anyDuplicated(polls_analysis$poll_uid),
          !anyNA(polls_analysis$error))

cleaning_log <- tribble(
  ~step, ~rows,
  "Raw poll records (both files)", n_raw,
  "Raw records in 2012 file", sum(polls_raw$election_year == 2012L),
  "Raw records in 2016 file", sum(polls_raw$election_year == 2016L),
  "Ended 1-180 days before Election Day", n_window,
  "Matched to a certified result (analysis sample)", nrow(polls_analysis)
)

write_csv(polls_analysis, file.path(clean_dir, "polls_analysis.csv"))
write_csv(results_final, file.path(clean_dir, "state_results.csv"))
write_csv(select(state_lookup, state, state_abb), file.path(clean_dir, "state_lookup.csv"))
write_csv(cleaning_log, file.path(clean_dir, "cleaning_log.csv"))
