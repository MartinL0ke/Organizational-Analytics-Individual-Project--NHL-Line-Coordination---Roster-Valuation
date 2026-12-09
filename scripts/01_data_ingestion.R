# =============================================================================
# 01_data_ingestion.R  —  pull fastRhockey + nhl-contracts data, verify join keys
# Purpose: verify availability, keys, missingness and join match rates.
# No modelling here: this only checks that the data can support the project.
#
# Outputs (data/processed/):
#   audit_summary.csv          numbers quoted in the proposal / methods
#   shift_changes_long_<S>.rds one row per player per line change (input to 02)
#   skater_season_<S>.rds      regular-season skater totals (input to 03)
#   cap_hits_<S>.csv           one row per matched player: 2024-25 cap hit, contract
#                              type, signing date, birth date (input to 03)
#   cap_unmatched_skaters.csv  regular-season skaters with no 2024-25 cap hit
#
# Contract data: nhl-contracts (https://github.com/ehlersio/nhl-contracts), CC0 1.0.
#   contracts.csv          one row per contract (player id, signing date, type, term)
#   contract_seasons.csv   one row per contract x season (cap hit, AAV, clause)
#   player_seasons.jsonl   NHL stats API player list with birth dates (repo data/raw)
#
# Data structure notes (fastRhockey 1.0.0):
#   * load_nhl_shifts() is NOT one row per player shift. It is one row per line
#     CHANGE: ids_on / ids_off are comma-separated player-id strings ("0" = none),
#     event_team is the full team name (spelling is inconsistent, e.g. Montréal).
#   * pbp contains the same CHANGE rows, but with game_id = NA.
#   * rosters is one row per player per GAME (not per season).
# =============================================================================

# ---- 0. Setup ---------------------------------------------------------------
pkgs <- c("fastRhockey", "dplyr", "tidyr", "stringi", "janitor", "readr", "here", "jsonlite")
for (p in pkgs) if (!requireNamespace(p, quietly = TRUE)) install.packages(p)

library(fastRhockey)
library(dplyr)
library(tidyr)
library(stringi)
library(janitor)
library(readr)
library(here)     # paths relative to nhl-org-analytics.Rproj
library(jsonlite)

cat("fastRhockey version:", as.character(packageVersion("fastRhockey")), "\n")  # cite in methods
SEASON       <- 2025                    # fastRhockey uses the END year: 2025 = 2024-25
SEASON_LABEL <- "2024-25"               # nhl-contracts writes seasons like "2024-25"
LEAGUE_MIN   <- 775000                  # 2024-25 league minimum salary
LEAGUE_MAX   <- 17600000                # 2024-25 max contract (20% of the $88M cap)
AGE_REF_DATE <- as.Date("2025-02-01")   # date age is measured at; state it in the methods
MIN_GP_FILL  <- 20                      # unmatched skaters with >= this many GP go on the fill list

# nhl-contracts: rolling GitHub release (tables) + repo raw folder (birth dates)
CONTRACTS_RELEASE <- "https://github.com/ehlersio/nhl-contracts/releases/download/contracts"
CONTRACTS_RAW     <- "https://raw.githubusercontent.com/ehlersio/nhl-contracts/main/data/raw"
REFRESH_CONTRACTS <- FALSE              # TRUE re-downloads; FALSE keeps the cached copy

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

# Download one nhl-contracts file into data/raw/ once (prefix nhlcontracts_)
get_contracts_file <- function(name, base = CONTRACTS_RELEASE) {
  f <- file.path(RAW, paste0("nhlcontracts_", name))
  if (REFRESH_CONTRACTS || !file.exists(f)) {
    download.file(paste0(base, "/", name), f, mode = "wb", quiet = TRUE)
  }
  f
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

# Contracts and cap hits (nhl-contracts release, cached in data/raw/)
contracts_raw  <- read_csv(get_contracts_file("contracts.csv"),        show_col_types = FALSE, guess_max = 10000)
seasons_raw    <- read_csv(get_contracts_file("contract_seasons.csv"), show_col_types = FALSE, guess_max = 10000)
contracts_meta <- fromJSON(get_contracts_file("timestamp.json"))
cat("nhl-contracts release updated_at:", contracts_meta$updated_at, "\n")   # cite in methods

# Birth dates: fastRhockey has none, nhl-contracts keeps the NHL stats API player list
player_bio <- stream_in(file(get_contracts_file("player_seasons.jsonl", base = CONTRACTS_RAW)),
                        verbose = FALSE) |>
  as_tibble() |>
  filter(!is.na(birth_date)) |>
  distinct(player_id, birth_date) |>
  distinct(player_id, .keep_all = TRUE) |>             # one birth date per player (all seasons)
  mutate(player_id = as.integer(player_id), birth_date = as.Date(birth_date))

# ---- 2. Schema -----------------------------------------------------------------
for (nm in c("pbp", "shifts", "skaters", "rosters", "schedule", "contracts_raw", "seasons_raw", "player_bio")) {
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
miss_tbl(filter(seasons_raw, season == SEASON_LABEL)) |> print()   # cap hit NA = no source or a conflict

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
# Note: rosters have no birth date -> age comes from player_bio (step 10).

# ---- 9. Name normalisation (fallback join for rows without an NHL id) -------------
norm_name <- function(x) {
  x |>
    stri_trans_general("Latin-ASCII") |>   # Stützle -> Stutzle
    tolower() |>
    gsub("[^a-z ]", " ", x = _) |>          # drop . - '
    gsub("\\s+", " ", x = _) |>
    trimws()
}

ros_keys <- rosters |>
  distinct(player_id, full_name, position_code) |>
  mutate(key_name = norm_name(full_name)) |>
  distinct(player_id, key_name, position_code)

# Same normalised name, different NHL ids (2024-25: Elias Pettersson, Matt Murray).
# Names in this list are never matched by name, only by id.
collisions <- ros_keys |> distinct(player_id, key_name) |> count(key_name) |> filter(n > 1)
print(collisions)

# ---- 10. Cap hits: build, join, sanity ---------------------------------------------
# contract_seasons has the cap hit per season; contracts has id, name, signing date, type.
season_start <- function(x) suppressWarnings(as.integer(substr(x, 1, 4)))
target_start <- season_start(SEASON_LABEL)

contract_info <- contracts_raw |>
  select(contract_key, nhl_id = player_id, contract_name = player_name,
         signing_team = team, signed_at, signing_date_stated, contract_type,
         term_years, start_season, end_season, expiry_status, best_tier, flags,
         contract_cap_hit = cap_hit_usd, contract_aav = aav_usd)

# (a) contracts with a per-season row for SEASON_LABEL
from_seasons <- seasons_raw |>
  filter(season == SEASON_LABEL) |>
  select(contract_key, season_cap_hit = cap_hit_usd, aav_usd, one_way, clause,
         season_conflicts = conflicts) |>
  left_join(contract_info, by = "contract_key")

# (b) contracts that cover SEASON_LABEL but have no per-season row
#     (mostly deals signed from July 2024 on, where sources gave only cap hit / AAV)
from_contracts <- contract_info |>
  filter(season_start(start_season) <= target_start,
         season_start(end_season)   >= target_start,
         !contract_key %in% from_seasons$contract_key) |>
  mutate(season_cap_hit = NA_real_, aav_usd = contract_aav)

# Cap hit used in the analysis: season row first, then the contract-level cap hit,
# then the contract-level AAV. cap_source records which one was used.
cap_all <- bind_rows(from_seasons, from_contracts) |>
  mutate(cap_hit_usd = coalesce(season_cap_hit, contract_cap_hit, contract_aav),
         cap_source  = case_when(!is.na(season_cap_hit)   ~ "season_row",
                                 !is.na(contract_cap_hit) ~ "contract_cap_hit",
                                 !is.na(contract_aav)     ~ "contract_aav",
                                 TRUE                     ~ NA_character_),
         nhl_id    = as.integer(nhl_id),
         signed_at = as.Date(signed_at),
         key_name  = norm_name(contract_name))

count(cap_all, cap_source) |> print()

cat("Contract-season rows for", SEASON_LABEL, ":", nrow(cap_all),
    "| with cap hit:", sum(!is.na(cap_all$cap_hit_usd)),
    "| with NHL id:", sum(!is.na(cap_all$nhl_id)),
    "| cap hit blank because sources conflict:",
    sum(is.na(cap_all$season_cap_hit) & !is.na(cap_all$season_conflicts)), "\n")

# A: rows that carry an NHL id join on it.
# B: rows without an id join on a normalised name that is unique in the rosters.
by_id <- cap_all |>
  filter(!is.na(nhl_id), nhl_id %in% ros_keys$player_id) |>
  mutate(player_id = nhl_id, match_method = "player_id")
by_name <- cap_all |>
  filter(is.na(nhl_id), !key_name %in% collisions$key_name) |>
  inner_join(ros_keys |> distinct(player_id, key_name), by = "key_name") |>
  filter(!player_id %in% by_id$player_id) |>
  mutate(match_method = "name")

# A player can hold 2+ contract rows for one season: mostly the same signing reported
# by two sources on different dates (different contract_key), sometimes an old voided
# deal. Print them, then keep: a known cap hit > a per-season row > most recently signed.
bind_rows(by_id, by_name) |> add_count(player_id) |> filter(n > 1) |>
  arrange(player_id, signed_at) |>
  select(player_id, contract_name, signing_team, signed_at, contract_type, cap_hit_usd) |>
  print(n = 40)

cap_hits <- bind_rows(by_id, by_name) |>
  arrange(player_id, is.na(cap_hit_usd), cap_source != "season_row", desc(signed_at)) |>
  distinct(player_id, .keep_all = TRUE) |>
  left_join(player_bio, by = "player_id") |>
  mutate(age = as.numeric(AGE_REF_DATE - birth_date) / 365.25)

# Manual overrides: data/raw/cap_overrides.csv, filled by hand, one row per player with
# a cap hit and the URL it came from. Only fills players the dataset left without a cap
# hit; a player who already has one is reported, not overwritten.
cap_hits$source_url <- NA_character_
OVERRIDES_FILE <- file.path(RAW, "cap_overrides.csv")
n_manual <- 0L
if (file.exists(OVERRIDES_FILE)) {
  overrides <- read_csv(OVERRIDES_FILE, show_col_types = FALSE,
                        col_types = cols(player_id = col_integer(), cap_hit_usd = col_double(),
                                         .default = col_character())) |>
    filter(!is.na(cap_hit_usd))
  if (any(is.na(overrides$source_url) | overrides$source_url == ""))
    stop("Every filled row in cap_overrides.csv needs a source_url.")
  has_cap <- cap_hits |> filter(!is.na(cap_hit_usd)) |> pull(player_id)
  clash <- overrides |> filter(player_id %in% has_cap)
  if (nrow(clash)) {
    message(nrow(clash), " override(s) ignored: the dataset already has a cap hit for them")
    print(clash |> select(player_id, player_name, cap_hit_usd))
  }
  manual <- overrides |>
    filter(!player_id %in% has_cap) |>
    transmute(player_id, contract_name = player_name, cap_hit_usd,
              contract_type, source_url, cap_source = "manual", match_method = "manual")
  n_manual <- nrow(manual)
  cap_hits <- cap_hits |>
    filter(!player_id %in% manual$player_id) |>
    bind_rows(manual) |>
    select(-any_of(c("birth_date", "age"))) |>
    left_join(player_bio, by = "player_id") |>
    mutate(age = as.numeric(AGE_REF_DATE - birth_date) / 365.25)
}
cat("Cap hits filled by hand:", n_manual, "\n")

count(cap_hits, match_method) |> print()
count(cap_hits, cap_source) |> print()        # how many cap hits came from each fallback
cat("Matched players without a birth date:", sum(is.na(cap_hits$birth_date)), "\n")

# Coverage from the skater side: who played but has no cap hit?
ids_with_cap <- cap_hits$player_id[!is.na(cap_hits$cap_hit_usd)]
n_unmatched_skaters <- sum(!played_ids %in% ids_with_cap)
match_rate <- round(mean(played_ids %in% ids_with_cap), 3)
cat("Regular-season skaters with a cap hit:", length(played_ids) - n_unmatched_skaters,
    "of", length(played_ids), "(", match_rate, ")\n")

# Read this list by eye: likely signings after July 2024 that no public source
# described (compare with gaps.csv in the nhl-contracts release), or conflicts.
cap_unmatched <- skater_season |> filter(player_id %in% played_ids, !player_id %in% ids_with_cap) |>
  arrange(desc(toi_min))
print(select(cap_unmatched, player_id, player_name, teams, gp, toi_min), n = 50)
write_csv(cap_unmatched, file.path(PROC, "cap_unmatched_skaters.csv"))

# Fill list: unmatched skaters with enough games to enter the analysis sample.
# Look these up and add them to data/raw/cap_overrides.csv with a source_url.
cap_to_fill <- cap_unmatched |> filter(gp >= MIN_GP_FILL)
cat("Unmatched skaters with >=", MIN_GP_FILL, "GP (to fill by hand):", nrow(cap_to_fill), "\n")
write_csv(cap_to_fill |> select(player_id, player_name, teams, gp, toi_min),
          file.path(PROC, "cap_to_fill.csv"))

# Cap-hit sanity
print(summary(cap_hits$cap_hit_usd))
cat("Zero cap hits:        ", sum(cap_hits$cap_hit_usd == 0, na.rm = TRUE), "\n")
cat("Below league minimum: ", sum(cap_hits$cap_hit_usd < LEAGUE_MIN, na.rm = TRUE), "\n")
cat("Above max contract:   ", sum(cap_hits$cap_hit_usd > LEAGUE_MAX, na.rm = TRUE), "\n")
count(cap_hits, contract_type) |> print()   # ELC / standard / extension
count(cap_hits, best_tier) |> print()       # source confidence tier (A best, E archive)

# ---- 11. Save -----------------------------------------------------------------------
saveRDS(shift_long,    file.path(PROC, paste0("shift_changes_long_", SEASON, ".rds")))
saveRDS(skater_season, file.path(PROC, paste0("skater_season_", SEASON, ".rds")))
write_csv(cap_hits |>
            select(player_id, contract_name, cap_hit_usd, aav_usd, contract_type, term_years,
                   signed_at, signing_date_stated, signing_team, cap_source, source_url, start_season, end_season,
                   expiry_status, one_way, clause, birth_date, age, best_tier,
                   match_method, contract_key, flags),
          file.path(PROC, paste0("cap_hits_", SEASON, ".csv")))

audit <- tibble(
  item  = c("games_schedule", "games_pbp", "games_shifts", "games_regular_season",
            "skaters_shifts_regular", "skaters_box_regular", "skaters_20plus_gp",
            "skaters_multi_team", "roster_name_collisions",
            "contract_seasons_2425", "cap_rows_matched", "cap_matched_by_name",
            "skater_cap_match_rate", "skaters_without_cap", "cap_filled_manually",
            "skaters_without_cap_min_gp", "contracts_release_updated_at"),
  value = c(n_distinct(schedule$game_id), n_distinct(pbp$game_id),
            n_distinct(shifts$game_id), nrow(reg_games),
            length(played_ids), nrow(skater_season), sum(skater_season$gp >= 20),
            sum(teams_per_player$n_teams > 1), nrow(collisions),
            nrow(cap_all), nrow(cap_hits), sum(cap_hits$match_method == "name"),
            match_rate, n_unmatched_skaters, n_manual,
            nrow(cap_to_fill), contracts_meta$updated_at)
)
write_csv(audit, file.path(PROC, "audit_summary.csv"))
print(audit, n = Inf)

# -----------------------------------------------------------------------------
# NOTES
# * nhl-contracts: cite with the release's updated_at (printed above, in the audit).
#   2024-25 cap hits come mostly from archived CapFriendly pages (contracts active in
#   July 2024); later deals appear only if a club release, NHL.com, ESPN, PuckPedia's
#   Bluesky posts or r/hockey described them. Fields sources disagree on are blank and
#   named in `conflicts` (the per-source values are in the release's claims tables).
# * Cached files in data/raw/ keep runs reproducible; set REFRESH_CONTRACTS <- TRUE
#   only when you deliberately want a newer release.
# * If any load_nhl_* call errors, try nhl_game_shifts(game_id) / nhl_game_pbp(game_id)
#   on a few games and check help(package = "fastRhockey").
# -----------------------------------------------------------------------------
