# =============================================================================
# 02_network_metrics.R  —  5v5 co-ice networks per team + node centrality
# NHL Line Coordination & Roster Valuation (Organizational Analytics, ESMT)
#
# Input  (data/processed/, written by 01_data_ingestion.R):
#   shift_changes_long_<S>.rds  one row per player per line change (on / off)
#
# Outputs (data/processed/):
#   onice_intervals_<S>.rds     one row per player shift (on -> off), regular season
#   edges_5v5_<S>.csv           team, player_1, player_2, shared 5v5 minutes
#   nodes_team_5v5_<S>.csv      one row per player x team: 5v5 TOI + centrality
#   nodes_player_5v5_<S>.csv    one row per player (traded players combined)
#   audit_network_<S>.csv       coverage checks
#
# Definition used: 5v5 = both teams have exactly 5 skaters and 1 goalie on the
# ice (so power plays, penalty kills, empty-net and 3v3 OT time are excluded).
# Two skaters are tied by the seconds they shared on the ice at 5v5 for the
# same team. Regular season only (game_id digits 5-6 == "02").
# =============================================================================

# ---- 0. Setup ---------------------------------------------------------------
pkgs <- c("data.table", "dplyr", "tidyr", "readr", "igraph", "here")
for (p in pkgs) if (!requireNamespace(p, quietly = TRUE)) install.packages(p)

library(data.table)
library(dplyr)
library(tidyr)
library(readr)
library(igraph)
library(here)

SEASON   <- 2025
PROC     <- here("data", "processed")
MIN_EDGE <- 20     # minutes of shared 5v5 ice for a "regular partner" tie (degree_regular)

game_type_of <- function(game_id) substr(as.character(game_id), 5, 6)

# ---- 1. Load ------------------------------------------------------------------
chg <- readRDS(file.path(PROC, paste0("shift_changes_long_", SEASON, ".rds")))
setDT(chg)
chg <- chg[game_type_of(game_id) == "02"]          # regular season only
cat("Regular-season player-change rows:", nrow(chg), "\n")
cat("Rows without a roster team / position:",
    chg[is.na(team_abbr) | is.na(position_code), .N], "\n")
chg <- chg[!is.na(team_abbr) & !is.na(position_code)]

# ---- 2. Line changes -> on-ice intervals per player -----------------------------
# The k-th "on" of a player in a game is paired with his k-th "off".
setorder(chg, game_id, player_id, game_seconds, change_idx)
ons  <- chg[direction == "on"][,  k := seq_len(.N), by = .(game_id, player_id)]
offs <- chg[direction == "off"][, k := seq_len(.N), by = .(game_id, player_id)]

iv <- merge(
  ons[,  .(game_id, player_id, k, team_abbr, position_code, t_on = game_seconds)],
  offs[, .(game_id, player_id, k, t_off = game_seconds)],
  by = c("game_id", "player_id", "k"), all = TRUE
)
cat("Unpaired on/off events:", iv[is.na(t_on) | is.na(t_off), .N],
    "| negative-length shifts:", iv[t_off < t_on, .N], "\n")
iv <- iv[!is.na(t_on) & !is.na(t_off) & t_off > t_on]
iv[, is_goalie := position_code == "G"]
saveRDS(iv, file.path(PROC, paste0("onice_intervals_", SEASON, ".rds")))

# ---- 3. Split each game into segments with a constant set of players -----------
# Segment boundaries are every time anyone goes on or off.
seg <- unique(rbind(iv[, .(game_id, t = t_on)], iv[, .(game_id, t = t_off)]))
setorder(seg, game_id, t)
seg[, t_end := shift(t, type = "lead"), by = game_id]
seg <- seg[!is.na(t_end) & t_end > t]
seg[, `:=`(seg_id = .I, dur = t_end - t)]
setnames(seg, "t", "t_start")

# Who is on the ice in each segment: segment lies within the player's interval
setkey(seg, game_id, t_start, t_end)
iv2 <- iv[, .(game_id, player_id, team_abbr, is_goalie, t_start = t_on, t_end = t_off)]
setkey(iv2, game_id, t_start, t_end)
onice <- foverlaps(seg, iv2, type = "within", nomatch = NULL)[
  , .(seg_id, game_id, dur, player_id, team_abbr, is_goalie)]

# ---- 4. Keep 5v5 segments --------------------------------------------------------
state <- onice[, .(skaters = sum(!is_goalie), goalies = sum(is_goalie)),
               by = .(seg_id, game_id, team_abbr)]
teams_per_game <- iv[, .(n_teams = uniqueN(team_abbr)), by = game_id]
cat("Games where shift data shows != 2 teams:", teams_per_game[n_teams != 2, .N], "\n")

seg_5v5 <- state[, .(n_teams = .N, ok = all(skaters == 5 & goalies == 1)), by = seg_id][
  n_teams == 2 & ok == TRUE, seg_id]
seg[, is_5v5 := seg_id %in% seg_5v5]

tot_min <- seg[, sum(dur)] / 60
cat("5v5 share of all regular-season game time:",
    round(seg[is_5v5 == TRUE, sum(dur)] / 60 / tot_min, 3), "\n")   # typically ~0.75-0.80

sk <- onice[seg_id %in% seg_5v5 & is_goalie == FALSE]   # skaters on ice at 5v5

# ---- 5. Edges: shared 5v5 seconds per teammate pair ----------------------------
pairs <- merge(sk[, .(seg_id, team_abbr, dur, p1 = player_id)],
               sk[, .(seg_id, team_abbr, p2 = player_id)],
               by = c("seg_id", "team_abbr"), allow.cartesian = TRUE)[p1 < p2]
edges <- pairs[, .(shared_min = sum(dur) / 60), by = .(team_abbr, p1, p2)]
setnames(edges, c("p1", "p2"), c("player_1", "player_2"))
cat("Team-pair edges:", nrow(edges), "\n")

# 5v5 time on ice per player and team (node attribute; same seconds as above)
toi <- sk[, .(toi_5v5_min = sum(dur) / 60, gp_5v5 = uniqueN(game_id)),
          by = .(player_id, team_abbr)]

# ---- 6. Centrality, one network per team -----------------------------------------
# NOTE on the measures (read before choosing one for the model):
#   strength        = sum of shared minutes with all teammates. At 5v5 every second
#                     on ice is shared with exactly 4 teammates, so strength is
#                     ~4 x toi_5v5_min by construction: it cannot be separated from
#                     an ice-time control.
#   degree_any      = number of distinct teammates ever on ice with at 5v5.
#   degree_regular  = teammates with >= MIN_EDGE shared minutes.
#   betweenness     = how often the player lies on the shortest path between two
#                     teammates; edge length = 1 / shared minutes (more time =
#                     closer). Normalised within team (0-1).
#   eigenvector     = weighted eigenvector centrality (0-1 within team).
#   partner_hhi     = concentration of a player's shared time across partners
#                     (sum of squared shares; high = stable, fixed linemates).
team_metrics <- function(tm) {
  e <- edges[team_abbr == tm]
  v <- toi[team_abbr == tm]
  g <- graph_from_data_frame(
    e[, .(from = as.character(player_1), to = as.character(player_2), weight = shared_min)],
    directed = FALSE,
    vertices = data.frame(name = as.character(v$player_id))
  )
  w <- E(g)$weight
  hhi <- sapply(V(g), function(x) {
    s <- incident(g, x)$weight
    if (length(s) == 0) return(NA_real_)
    sum((s / sum(s))^2)
  })
  tibble(
    player_id      = as.integer(V(g)$name),
    team_abbr      = tm,
    strength       = strength(g, weights = w),
    degree_any     = degree(g),
    degree_regular = sapply(V(g), function(x) sum(incident(g, x)$weight >= MIN_EDGE)),
    betweenness    = betweenness(g, weights = 1 / w, normalized = TRUE),
    eigenvector    = eigen_centrality(g, weights = w)$vector,
    partner_hhi    = unname(hhi)
  )
}

nodes_team <- bind_rows(lapply(sort(unique(edges$team_abbr)), team_metrics)) |>
  left_join(as_tibble(toi), by = c("player_id", "team_abbr")) |>
  relocate(player_id, team_abbr, toi_5v5_min, gp_5v5)

# Sanity check: strength should be ~4 x 5v5 TOI (see note above)
cat("Median strength / 5v5 TOI:",
    round(median(nodes_team$strength / nodes_team$toi_5v5_min, na.rm = TRUE), 3), "\n")

# ---- 7. One row per player ----------------------------------------------------------
# Traded players have one row per team. Here they are combined as a 5v5-TOI-weighted
# mean of their team-level values (counts summed). n_teams flags them so the model
# can drop or keep them by choice.
nodes_player <- nodes_team |>
  group_by(player_id) |>
  summarise(
    n_teams        = n(),
    teams          = paste(team_abbr, collapse = "/"),
    across(c(betweenness, eigenvector, partner_hhi),
           ~ weighted.mean(.x, toi_5v5_min, na.rm = TRUE)),
    degree_any     = sum(degree_any),
    degree_regular = sum(degree_regular),
    strength       = sum(strength),
    gp_5v5         = sum(gp_5v5),
    toi_5v5_min    = sum(toi_5v5_min),
    .groups = "drop"
  ) |>
  mutate(toi_5v5_per_gp = toi_5v5_min / gp_5v5)

# ---- 8. Save + audit ---------------------------------------------------------------
write_csv(as_tibble(edges), file.path(PROC, paste0("edges_5v5_", SEASON, ".csv")))
write_csv(nodes_team,       file.path(PROC, paste0("nodes_team_5v5_", SEASON, ".csv")))
write_csv(nodes_player,     file.path(PROC, paste0("nodes_player_5v5_", SEASON, ".csv")))

audit_net <- tibble(
  item  = c("games", "segments", "segments_5v5", "share_time_5v5", "teams",
            "edges", "skaters_5v5", "skaters_multi_team", "min_edge_minutes"),
  value = c(uniqueN(seg$game_id), nrow(seg), length(seg_5v5),
            round(seg[is_5v5 == TRUE, sum(dur)] / 60 / tot_min, 3),
            uniqueN(edges$team_abbr), nrow(edges), nrow(nodes_player),
            sum(nodes_player$n_teams > 1), MIN_EDGE)
)
write_csv(audit_net, file.path(PROC, paste0("audit_network_", SEASON, ".csv")))
print(audit_net, n = Inf)
