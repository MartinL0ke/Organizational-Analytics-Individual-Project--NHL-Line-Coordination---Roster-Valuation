# =============================================================================
# 01_data_ingestion.R  —  pull fastRhockey data + verify salary join keys
# Purpose: verify availability, keys, missingness and join match rates.
# No modelling here: this only checks that the data can support the project.
#
# Outputs (data/processed/):
#   audit_summary.csv          numbers quoted in the proposal / methods
#   shift_changes_long_<S>.rds one row per player per line change (input to 02)
#   skater_season_<S>.rds      regular-season skater totals (input to 03)
#   salary_unmatched.csv       salary rows with no NHL id (only if salary CSV exists)
#
# Data structure notes (fastRhockey 1.0.0):
#   * load_nhl_shifts() is NOT one row per player shift. It is one row per line
#     CHANGE: ids_on / ids_off are comma-separated player-id strings ("0" = none),
#     event_team is the full team name (spelling is inconsistent, e.g. Montréal).
#   * pbp contains the same CHANGE rows, but with game_id = NA.
#   * rosters is one row per player per GAME (not per season).
# =============================================================================

# ---- 0. Setup ---------------------------------------------------------------
pkgs <- c("fastRhockey", "dplyr", "tidyr", "stringi", "janitor", "readr", "here")
for (p in pkgs) if (!requireNamespace(p, quietly = TRUE)) install.packages(p)

library(fastRhockey)
library(dplyr)
library(tidyr)
library(stringi)
library(janitor)
library(readr)
library(here)     # paths relative to nhl-org-analytics.Rproj

cat("fastRhockey version:", as.character(packageVersion("fastRhockey")), "\n")  # cite in methods
SEASON      <- 2025                     # fastRhockey uses the END year: 2025 = 2024-25
SALARY_FILE <- "nhl_salaries_2024.csv"  # in data/raw/; must be the 2024-25 season
LEAGUE_MIN  <- 775000                   # 2024-25 league minimum salary

RAW  <- here("data", "raw")
PROC <- here("data", "processed")
dir.create(RAW,  recursive = TRUE, showWarnings = FALSE)
dir.create(PROC, recursive = TRUE, showWarnings = FALSE)

# Raw downloads are cached in data/raw/ so re-running / knitting does not re-download
cache <- function(name, expr) {
  f <- file.path(RAW, paste0("fastrhockey_", name, "_", SEASON, ".rds"))
  if (file.exists(f)) return(readRDS(f))
  x <- expr
  saveRDS(x, f)
  x
}

# NHL game_id digits 5-6: 02 = regular season, 03 = playoffs
game_type_of <- function(game_id) substr(as.character(game_id), 5, 6)

# "13:11" -> 791 seconds
mmss_to_sec <- function(x) {
  p <- stri_split_fixed(x, ":", simplify = TRUE)
  as.numeric(p[, 1]) * 60 + as.numeric(p[, 2])
}

# ---- 1. Load ------------------------------------------------------------------
pbp      <- cache("pbp",      load_nhl_pbp(seasons = SEASON))
shifts   <- cache("shifts",   load_nhl_shifts(seasons = SEASON))
skaters  <- cache("skaters",  load_nhl_skater_box(seasons = SEASON))
rosters  <- cache("rosters",  load_nhl_rosters(seasons = SEASON))
schedule <- cache("schedule", load_nhl_schedule(seasons = SEASON))

# Drop the CHANGE rows from pbp: they duplicate `shifts` and have no game_id
pbp <- pbp |> filter(!is.na(game_id))

# Salary table you exported yourself (optional until it exists)
salary_path <- file.path(RAW, SALARY_FILE)
HAVE_SALARY <- file.exists(salary_path)
if (HAVE_SALARY) {
  salary <- read_csv(salary_path, show_col_types = FALSE) |> clean_names()
} else {
  message("No salary file at ", salary_path, " -> salary checks (step 10) skipped.")
  salary <- NULL
}

# ---- 2. Schema -----------------------------------------------------------------
for (nm in c("pbp", "shifts", "skaters", "rosters", "schedule", if (HAVE_SALARY) "salary")) {
  d <- get(nm)
  cat("\n==", nm, ":", nrow(d), "rows x", ncol(d), "cols\n")
  print(names(d))
}

# ---- 3. Coverage ---------------------------------------------------------------
games <- tibble(
  source = c("schedule", "pbp", "shifts", "skater_box"),
  games  = c(n_distinct(schedule$game_id), n_distinct(pbp$game_id),
             n_distinct(shifts$game_id),   n_distinct(skaters$game_id))
)
print(games)   # expect 1,398 = 1,312 regular season + 86 playoff

cat("Schedule games missing from pbp:   ", length(setdiff(schedule$game_id, pbp$game_id)), "\n")
cat("Schedule games missing from shifts:", length(setdiff(schedule$game_id, shifts$game_id)), "\n")

# Regular season vs playoffs: game_id digits vs the season_type column should agree
pbp |> distinct(game_id, season_type) |>
  count(season_type, gtype = game_type_of(game_id)) |> print()

# Regular-season games per team (should be 82 each)
reg_games <- schedule |> filter(game_type == "R")
team_gp <- bind_rows(
  reg_games |> select(game_id, team = home_team_abbr),
  reg_games |> select(game_id, team = away_team_abbr)
) |> count(team, name = "gp")
cat("Teams:", nrow(team_gp), "| teams without 82 GP:", sum(team_gp$gp != 82), "\n")

# ---- 4. Line changes -> one row per player per change ----------------------------
# Long format: game, period, time, player, direction (on/off)
split_ids <- function(d, col, dir) {
  d |>
    select(game_id, game_date, period, period_seconds, game_seconds, ids = all_of(col)) |>
    mutate(change_idx = row_number()) |>
    filter(!is.na(ids), ids != "0", ids != "") |>
    separate_longer_delim(ids, delim = ",") |>
    mutate(player_id = as.integer(trimws(ids)), direction = dir) |>
    select(-ids)
}
shifts <- shifts |> mutate(change_idx = row_number())
shift_long <- bind_rows(
  split_ids(shifts, "ids_on",  "on"),
  split_ids(shifts, "ids_off", "off")
)

# num_on should equal the number of ids in ids_on
n_on_check <- shift_long |> filter(direction == "on") |> count(change_idx, name = "n_parsed") |>
  right_join(shifts |> select(change_idx, num_on), by = "change_idx") |>
  mutate(n_parsed = coalesce(n_parsed, 0L))
cat("Changes where num_on != parsed ids:",
    sum(n_on_check$n_parsed != n_on_check$num_on, na.rm = TRUE),
    "| changes with num_on = NA:", sum(is.na(n_on_check$num_on)), "\n")

# Team of each player in each game: rosters are per game_date (a team plays once a day).
# Done via ids because event_team spelling is unreliable.
ros_game <- rosters |> distinct(player_id, game_date, team_abbr, position_code)
shift_long <- shift_long |>
  left_join(ros_game, by = c("player_id", "game_date"), relationship = "many-to-one")
cat("Player-change rows:", nrow(shift_long),
    "| without a roster team:", sum(is.na(shift_long$team_abbr)), "\n")

# Every line change should involve players of exactly one team
shift_long |> distinct(change_idx, team_abbr) |> count(change_idx) |>
  filter(n > 1) |> nrow() |> (\(n) cat("Changes mixing two teams:", n, "\n"))()

# Players seen in shifts (skaters + goalies), regular season only
played_ids <- shift_long |> filter(game_type_of(game_id) == "02") |>
  filter(position_code != "G" | is.na(position_code)) |> distinct(player_id) |> pull()
cat("Regular-season skaters in shift data:", length(played_ids), "\n")

# On-ice strength is NOT in the shift table; take it from pbp (home v away skaters).
# Even-strength edges (5v5) for the network need to be derived from this in 02.
pbp |> count(strength_state, sort = TRUE) |> print(n = 10)

# ---- 5. Key integrity -------------------------------------------------------------
# Unique players per source
sapply(list(shifts  = shift_long$player_id,
            skaters = skaters$player_id,
            rosters = rosters$player_id),
       \(x) n_distinct(x, na.rm = TRUE)) |> print()

# Skater box: one row per player per game?
cat("Duplicate player-game rows in skater box:",
    skaters |> count(game_id, player_id) |> filter(n > 1) |> nrow(), "\n")

# Dressed skaters per team-game (18 normal; fewer = possible missing player)
skaters |> count(game_id, team_abbrev) |> count(n, name = "team_games") |> print()

# Shift ids that never appear in rosters
cat("Shift player ids not in rosters:",
    length(setdiff(unique(shift_long$player_id), rosters$player_id)), "\n")

# ---- 6. Traded players ---------------------------------------------------------
teams_per_player <- rosters |>
  filter(position_code != "G") |>
  distinct(player_id, team_abbr) |>
  count(player_id, name = "n_teams")
count(teams_per_player, n_teams, name = "skaters") |> print()   # n_teams >= 2 = traded / waived

# ---- 7. Missingness --------------------------------------------------------------
miss_tbl <- function(d) {
  d |>
    summarise(across(everything(), \(x) mean(is.na(x)))) |>
    pivot_longer(everything(), names_to = "col", values_to = "pct_na") |>
    filter(pct_na > 0) |>
    arrange(desc(pct_na))
}
miss_tbl(skaters) |> print()
if (HAVE_SALARY) miss_tbl(salary) |> print()

# xG only exists for unblocked shot attempts
pbp |> filter(event_type %in% c("SHOT", "MISSED_SHOT", "GOAL")) |>
  group_by(event_type) |> summarise(pct_na_xg = mean(is.na(xg)), n = n()) |> print()

# On-ice ids on shot events (needed for on-ice xG share)
cat("Shots with missing home_on_1_id:",
    round(mean(is.na(pbp$home_on_1_id[pbp$event_type == "SHOT"])), 4), "\n")

# ---- 8. Skater-season table ---------------------------------------------------------
skater_season <- skaters |>
  filter(game_type_of(game_id) == "02") |>
  mutate(toi_sec = mmss_to_sec(toi)) |>
  group_by(player_id) |>
  summarise(
    player_name = last(player_name),
    position    = last(position),
    teams       = paste(unique(team_abbrev), collapse = "/"),
    gp          = n(),
    toi_min     = sum(toi_sec, na.rm = TRUE) / 60,
    goals       = sum(goals), assists = sum(assists), points = sum(points),
    .groups = "drop"
  ) |>
  mutate(toi_per_gp = toi_min / gp,
         pts_per_60 = if_else(toi_min > 0, points / toi_min * 60, NA_real_))
cat("Regular-season skaters (box):", nrow(skater_season),
    "| with >= 20 GP:", sum(skater_season$gp >= 20), "\n")
# Note: rosters have no birth date -> age must come from the salary source.

# ---- 9. Name normalisation for the salary join -----------------------------------
norm_name <- function(x) {
  x |>
    stri_trans_general("Latin-ASCII") |>   # Stützle -> Stutzle
    tolower() |>
    gsub("[^a-z ]", " ", x = _) |>          # drop . - '
    gsub("\\s+", " ", x = _) |>
    trimws()
}
# Salary sources often store "Last, First": flip it if so
flip_last_first <- function(x) ifelse(grepl(",", x), sub("^(.*),\\s*(.*)$", "\\2 \\1", x), x)

ros_keys <- rosters |>
  distinct(player_id, full_name, position_code) |>
  mutate(key_name = norm_name(full_name)) |>
  distinct(player_id, key_name, position_code)

# Same normalised name, different NHL ids (2024-25: Elias Pettersson, Matt Murray).
# These need a manual id in the salary CSV or a position/team tie-break.
collisions <- ros_keys |> distinct(player_id, key_name) |> count(key_name) |> filter(n > 1)
print(collisions)

# ---- 10. Salary join + cap-hit sanity (only if the CSV exists) ----------------------
NAME_SAL <- "player"    # salary name column (after clean_names)
CAP      <- "cap_hit"   # salary cap-hit column

match_rate <- NA_real_; n_unmatched_skaters <- NA_integer_

if (HAVE_SALARY) {
  stopifnot(NAME_SAL %in% names(salary), CAP %in% names(salary))
  salary <- salary |>
    mutate(key_name = norm_name(flip_last_first(.data[[NAME_SAL]])),
           cap_num  = parse_number(as.character(.data[[CAP]])))

  matched <- salary |>
    left_join(ros_keys |> distinct(player_id, key_name), by = "key_name",
              relationship = "many-to-many")

  match_rate <- round(mean(!is.na(matched$player_id[!duplicated(matched$key_name)])), 3)
  cat("Salary rows:                ", nrow(salary), "\n")
  cat("Match rate (salary -> NHL): ", match_rate, "\n")
  cat("Salary names matching >1 id:", sum(salary$key_name %in% collisions$key_name), "\n")

  # Who failed to match? Read this list by eye and fix spellings in the CSV.
  unmatched <- anti_join(salary, ros_keys, by = "key_name")
  print(select(unmatched, any_of(c(NAME_SAL, "team", "pos", CAP))), n = 50)
  write_csv(unmatched, file.path(PROC, "salary_unmatched.csv"))

  # Reverse direction: skaters who played but have no cap-hit row
  ids_with_salary <- unique(na.omit(matched$player_id))
  n_unmatched_skaters <- sum(!played_ids %in% ids_with_salary)
  cat("Skaters with shifts but no salary match:", n_unmatched_skaters,
      "of", length(played_ids), "\n")

  # Cap-hit sanity
  print(summary(salary$cap_num))
  cat("Zero cap hits:        ", sum(salary$cap_num == 0, na.rm = TRUE), "\n")
  cat("Below league minimum: ", sum(salary$cap_num < LEAGUE_MIN, na.rm = TRUE), "\n")
  salary |> count(key_name) |> filter(n > 1) |> print()   # listed twice (trade / retained / buyout)
}

# ---- 11. Save -----------------------------------------------------------------------
saveRDS(shift_long,    file.path(PROC, paste0("shift_changes_long_", SEASON, ".rds")))
saveRDS(skater_season, file.path(PROC, paste0("skater_season_", SEASON, ".rds")))

audit <- tibble(
  item  = c("games_schedule", "games_pbp", "games_shifts", "games_regular_season",
            "skaters_shifts_regular", "skaters_box_regular", "skaters_20plus_gp",
            "skaters_multi_team", "roster_name_collisions",
            "salary_rows", "salary_match_rate", "skaters_without_salary"),
  value = c(n_distinct(schedule$game_id), n_distinct(pbp$game_id),
            n_distinct(shifts$game_id), nrow(reg_games),
            length(played_ids), nrow(skater_season), sum(skater_season$gp >= 20),
            sum(teams_per_player$n_teams > 1), nrow(collisions),
            if (HAVE_SALARY) nrow(salary) else NA, match_rate, n_unmatched_skaters)
)
write_csv(audit, file.path(PROC, "audit_summary.csv"))
print(audit, n = Inf)

# -----------------------------------------------------------------------------
# NOTES
# * Salary CSV: one row per player-season with at least player, team, position,
#   cap_hit, and birth date (age is not in fastRhockey). Record source + pull date
#   in data/raw/README.md.
# * If any load_nhl_* call errors, try nhl_game_shifts(game_id) / nhl_game_pbp(game_id)
#   on a few games and check help(package = "fastRhockey").
# -----------------------------------------------------------------------------
