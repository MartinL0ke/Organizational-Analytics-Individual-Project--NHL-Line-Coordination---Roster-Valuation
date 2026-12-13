# =============================================================================
# 03_models_and_plots.R  —  analysis sample, cap-hit models, poster figures
# NHL Line Coordination & Roster Valuation (Organizational Analytics, ESMT)
#
# Inputs:
#   data/processed/  nodes_team_5v5_<S>.csv, nodes_player_5v5_<S>.csv (02),
#                    skater_season_<S>.rds, cap_hits_<S>.csv (01)
#   data/raw/        fastrhockey_pbp_<S>.rds (on-ice expected goals)
# Outputs:
#   data/processed/  analysis_sample_<S>.csv
#   output/tables/   models_<S>.csv (coefficients, robust SEs), model_fit_<S>.csv,
#                    descriptives_<S>.csv, player_brokerage_top12_<S>.csv,
#                    team_summary_<S>.csv
#   output/figures/  fig1_cap_vs_betweenness.png, fig2_coefficients.png,
#                    fig3_network_<TEAM>.png, fig4_betweenness_by_position.png,
#                    fig5_player_brokerage_<S>.png, fig6_team_summary_<S>.png
#
# Design (as in the proposal):
#   outcome    log(cap hit)
#   predictor  betweenness centrality in the team's 5v5 network, as a percentile
#              rank within the team (0 = lowest on the team, 1 = highest)
#   controls   points per 60, on-ice 5v5 expected-goals share, defenceman,
#              age, 5v5 ice time per game, contract type, traded (multi-team)
#   sample     skaters with >= MIN_GP regular-season games
#   models     M0 controls only | M1 + betweenness | M2 partner concentration
#              instead of betweenness | M3 M1 without entry-level contracts
#   SEs        heteroskedasticity-robust (HC1)
# =============================================================================

# ---- 0. Setup ---------------------------------------------------------------
pkgs <- c("dplyr", "tidyr", "readr", "ggplot2", "sandwich", "igraph", "here")
for (p in pkgs) if (!requireNamespace(p, quietly = TRUE)) install.packages(p)

library(dplyr)
library(tidyr)
library(readr)
library(ggplot2)
library(sandwich)
library(igraph)
library(here)

SEASON       <- 2025
MIN_GP       <- 20       # sample: regular-season games played
MIN_EDGE     <- 20       # minutes of shared 5v5 ice to draw an edge in the network figure
TEAM_EXAMPLE <- "CAR"    # team shown in the network figure

RAW  <- here("data", "raw")
PROC <- here("data", "processed")
TAB  <- here("output", "tables")
FIG  <- here("output", "figures")
dir.create(TAB, recursive = TRUE, showWarnings = FALSE)
dir.create(FIG, recursive = TRUE, showWarnings = FALSE)

game_type_of <- function(game_id) substr(as.character(game_id), 5, 6)

# ---- 1. Load -------------------------------------------------------------------
nodes_team    <- read_csv(file.path(PROC, paste0("nodes_team_5v5_", SEASON, ".csv")), show_col_types = FALSE)
nodes_player  <- read_csv(file.path(PROC, paste0("nodes_player_5v5_", SEASON, ".csv")), show_col_types = FALSE)
skater_season <- readRDS(file.path(PROC, paste0("skater_season_", SEASON, ".rds")))
cap_hits      <- read_csv(file.path(PROC, paste0("cap_hits_", SEASON, ".csv")), show_col_types = FALSE)
edges         <- read_csv(file.path(PROC, paste0("edges_5v5_", SEASON, ".csv")), show_col_types = FALSE)
pbp           <- readRDS(file.path(RAW, paste0("fastrhockey_pbp_", SEASON, ".rds")))

# ---- 2. On-ice 5v5 expected-goals share ------------------------------------------
# For every unblocked shot attempt at 5v5, each player on the ice for the shooting
# team gets the xG as "for", each player on the other team gets it as "against".
shots <- pbp |>
  filter(!is.na(game_id), game_type_of(game_id) == "02",
         event_type %in% c("SHOT", "MISSED_SHOT", "GOAL"),
         strength_state == "5v5", !is.na(xg)) |>
  select(game_id, event_team_abbr, home_abbr, away_abbr, xg,
         matches("^(home|away)_on_[1-7]_id$"))

xg_onice <- shots |>
  mutate(shot_id = row_number()) |>
  pivot_longer(matches("^(home|away)_on_[1-7]_id$"),
               names_to = "slot", values_to = "player_id", values_drop_na = TRUE) |>
  mutate(side      = sub("_on_.*", "", slot),
         side_abbr = if_else(side == "home", home_abbr, away_abbr),
         xgf       = if_else(event_team_abbr == side_abbr, xg, 0),
         xga       = if_else(event_team_abbr == side_abbr, 0, xg)) |>
  group_by(player_id) |>
  summarise(xgf_5v5 = sum(xgf), xga_5v5 = sum(xga), .groups = "drop") |>
  mutate(player_id = as.integer(player_id),
         xg_share_5v5 = xgf_5v5 / (xgf_5v5 + xga_5v5))

# ---- 3. Analysis sample -----------------------------------------------------------
sample_ids <- skater_season |> filter(gp >= MIN_GP) |> pull(player_id)

# Within-team percentile ranks among sample skaters; traded players get the
# 5v5-TOI-weighted mean of their team ranks.
ranks <- nodes_team |>
  filter(player_id %in% sample_ids) |>
  group_by(team_abbr) |>
  mutate(btw_rank = percent_rank(betweenness),
         hhi_rank = percent_rank(partner_hhi)) |>
  group_by(player_id) |>
  summarise(btw_rank = weighted.mean(btw_rank, toi_5v5_min),
            hhi_rank = weighted.mean(hhi_rank, toi_5v5_min), .groups = "drop")

df <- skater_season |>
  filter(player_id %in% sample_ids) |>
  select(player_id, player_name, position, teams, gp, points, pts_per_60) |>
  inner_join(nodes_player |> select(player_id, n_teams, betweenness, partner_hhi,
                                    toi_5v5_min, toi_5v5_per_gp), by = "player_id") |>
  inner_join(ranks, by = "player_id") |>
  inner_join(cap_hits |> select(player_id, cap_hit_usd, contract_type, age, cap_source),
             by = "player_id") |>
  left_join(xg_onice, by = "player_id") |>
  mutate(log_cap       = log(cap_hit_usd),
         defenceman    = as.integer(position == "D"),
         multi_team    = as.integer(n_teams > 1),
         contract_type = relevel(factor(contract_type), ref = "standard"))

cat("Skaters with >=", MIN_GP, "GP:", length(sample_ids),
    "| in analysis sample:", nrow(df),
    "| complete cases:", sum(complete.cases(df |> select(log_cap, btw_rank, pts_per_60,
                                                          xg_share_5v5, age, toi_5v5_per_gp))), "\n")
write_csv(df, file.path(PROC, paste0("analysis_sample_", SEASON, ".csv")))

# Descriptives by position
desc <- df |>
  group_by(group = if_else(defenceman == 1, "Defence", "Forwards")) |>
  summarise(n = n(),
            across(c(cap_hit_usd, betweenness, partner_hhi, pts_per_60,
                     xg_share_5v5, toi_5v5_per_gp, age),
                   list(mean = ~ mean(.x, na.rm = TRUE), sd = ~ sd(.x, na.rm = TRUE))),
            share_elc = mean(contract_type == "ELC"), .groups = "drop")
write_csv(desc, file.path(TAB, paste0("descriptives_", SEASON, ".csv")))

# Named player examples: the six highest-centrality skaters in each position group.
top_players <- df |>
  mutate(position_group = if_else(position == "D", "Defence", "Forwards")) |>
  group_by(position_group) |>
  arrange(desc(betweenness), desc(btw_rank), .by_group = TRUE) |>
  slice_head(n = 6) |>
  ungroup() |>
  select(player_name, teams, position, position_group, gp, points, cap_hit_usd,
         betweenness, btw_rank, partner_hhi)
write_csv(top_players, file.path(TAB, paste0("player_brokerage_top12_", SEASON, ".csv")))

# Use skaters with >= MIN_GP who played for one team to avoid attributing a
# traded player's full-season cap hit to multiple teams.
team_players <- nodes_team |>
  filter(player_id %in% sample_ids) |>
  group_by(team_abbr) |>
  mutate(btw_rank = percent_rank(betweenness)) |>
  ungroup() |>
  inner_join(df |> select(player_id, n_teams, cap_hit_usd), by = "player_id") |>
  filter(n_teams == 1)

team_summary <- team_players |>
  group_by(team_abbr) |>
  summarise(
    n_skaters = n_distinct(player_id),
    mean_player_cap_hit_usd = mean(cap_hit_usd, na.rm = TRUE),
    mean_betweenness_toi_weighted = weighted.mean(betweenness, toi_5v5_min, na.rm = TRUE),
    mean_btw_rank_toi_weighted = weighted.mean(btw_rank, toi_5v5_min, na.rm = TRUE),
    .groups = "drop"
  ) |>
  arrange(desc(mean_betweenness_toi_weighted))
write_csv(team_summary, file.path(TAB, paste0("team_summary_", SEASON, ".csv")))

# ---- 4. Models ----------------------------------------------------------------------
controls <- "pts_per_60 + xg_share_5v5 + defenceman + age + toi_5v5_per_gp + contract_type + multi_team"
f0 <- as.formula(paste("log_cap ~", controls))
f1 <- as.formula(paste("log_cap ~ btw_rank +", controls))
f2 <- as.formula(paste("log_cap ~ hhi_rank +", controls))

models <- list(
  M0_controls      = lm(f0, data = df),
  M1_betweenness   = lm(f1, data = df),
  M2_concentration = lm(f2, data = df),
  M3_no_ELC        = lm(f1, data = df |> filter(contract_type != "ELC") |> droplevels()),
  # Contract timing: contracts signed on or after 1 July 2023 (hand-filled cap hits have no date)
  M4_signed_2023   = lm(f1, data = df |>
                          inner_join(distinct(cap_hits, player_id, signed_at), by = "player_id") |>
                          filter(!is.na(signed_at), signed_at >= as.Date("2023-07-01")) |>
                          droplevels())
)

robust_tidy <- function(m, name) {
  V  <- vcovHC(m, type = "HC1")
  se <- sqrt(diag(V))
  tibble(model = name, term = names(coef(m)), estimate = coef(m), std_error = se,
         t = coef(m) / se, p_value = 2 * pt(abs(coef(m) / se), df.residual(m), lower.tail = FALSE),
         ci_low = coef(m) - qt(0.975, df.residual(m)) * se,
         ci_high = coef(m) + qt(0.975, df.residual(m)) * se)
}
coefs <- bind_rows(Map(robust_tidy, models, names(models)))
fit <- tibble(model = names(models),
              n = sapply(models, nobs),
              r2 = sapply(models, \(m) summary(m)$r.squared),
              adj_r2 = sapply(models, \(m) summary(m)$adj.r.squared))
write_csv(coefs, file.path(TAB, paste0("models_", SEASON, ".csv")))
write_csv(fit,   file.path(TAB, paste0("model_fit_", SEASON, ".csv")))

print(fit)
coefs |> filter(term %in% c("btw_rank", "hhi_rank")) |>
  mutate(pct_effect = 100 * (exp(estimate) - 1)) |> print()
# Reading: btw_rank runs 0-1 within a team, so exp(estimate) - 1 is the % cap-hit
# difference between a team's least and most "between" skater, all else equal.

# ---- 5. Figures ----------------------------------------------------------------------
theme_set(theme_minimal(base_size = 14))
pos_cols <- c(Forwards = "#1f77b4", Defence = "#d95f02")
df <- df |> mutate(group = if_else(defenceman == 1, "Defence", "Forwards"))

# Fig 1: cap hit vs within-team betweenness rank
p1 <- ggplot(df, aes(btw_rank, cap_hit_usd / 1e6, colour = group)) +
  geom_point(alpha = 0.5, size = 1.8) +
  geom_smooth(method = "lm", se = TRUE, formula = y ~ x) +
  scale_y_log10(labels = function(x) paste0("$", x, "M")) +
  scale_colour_manual(values = pos_cols) +
  labs(x = "Betweenness, percentile rank within team (5v5)",
       y = "2024-25 cap hit (log scale)", colour = NULL,
       title = "Cap hit vs. network brokerage") +
  theme(legend.position = "top")
ggsave(file.path(FIG, "fig1_cap_vs_betweenness.png"), p1, width = 8, height = 6, dpi = 300)

# Fig 2: network coefficients across models (robust 95% CIs)
p2 <- coefs |>
  filter(term %in% c("btw_rank", "hhi_rank")) |>
  mutate(label = paste0(model, "\n(", if_else(term == "btw_rank", "betweenness", "concentration"), ")")) |>
  ggplot(aes(estimate, label)) +
  geom_vline(xintercept = 0, linetype = "dashed", colour = "grey50") +
  geom_errorbarh(aes(xmin = ci_low, xmax = ci_high), height = 0.2) +
  geom_point(size = 3) +
  labs(x = "Effect on log cap hit (lowest -> highest rank on team), 95% CI",
       y = NULL, title = "Network position and pay")
ggsave(file.path(FIG, "fig2_coefficients.png"), p2, width = 8, height = 5, dpi = 300)

# Fig 4: betweenness by position (shows why position is controlled)
p4 <- ggplot(df, aes(group, betweenness, fill = group)) +
  geom_boxplot(outlier.alpha = 0.3, show.legend = FALSE) +
  scale_fill_manual(values = pos_cols) +
  labs(x = NULL, y = "Betweenness (normalised, within team)",
       title = "Defencemen sit between more lines")
ggsave(file.path(FIG, "fig4_betweenness_by_position.png"), p4, width = 6, height = 5, dpi = 300)

# Fig 5: individually named skaters with the highest normalized betweenness
player_plot_data <- top_players |>
  mutate(group = position_group,
         player_label = paste0(player_name, " (", teams, ")"))
p5 <- ggplot(player_plot_data,
             aes(betweenness, reorder(player_label, betweenness))) +
  geom_point(aes(size = cap_hit_usd / 1e6, colour = group), alpha = 0.85) +
  scale_colour_manual(values = pos_cols, name = NULL) +
  scale_size_continuous(name = "Cap hit ($M)", range = c(3, 8)) +
  labs(x = "Betweenness (normalized within team)", y = NULL,
       title = "Network-central player examples",
       subtitle = "Top six per position group; point size shows cap hit") +
  theme(legend.position = "bottom")
ggsave(file.path(FIG, paste0("fig5_player_brokerage_", SEASON, ".png")),
       p5, width = 8, height = 5, dpi = 300)

# Fig 6: descriptive team comparison; label the extreme team averages to keep
# the 32-team chart readable. No team-level regression is estimated.
team_label_codes <- c(
  team_summary |> slice_max(mean_betweenness_toi_weighted, n = 1, with_ties = FALSE) |> pull(team_abbr),
  team_summary |> slice_min(mean_betweenness_toi_weighted, n = 1, with_ties = FALSE) |> pull(team_abbr),
  team_summary |> slice_max(mean_player_cap_hit_usd, n = 1, with_ties = FALSE) |> pull(team_abbr),
  team_summary |> slice_min(mean_player_cap_hit_usd, n = 1, with_ties = FALSE) |> pull(team_abbr)
)
team_labels <- team_summary |>
  filter(team_abbr %in% unique(team_label_codes)) |>
  mutate(label_x = mean_betweenness_toi_weighted +
           if_else(mean_betweenness_toi_weighted == min(mean_betweenness_toi_weighted), 0.003, 0))
p6 <- ggplot(team_summary,
             aes(mean_betweenness_toi_weighted, mean_player_cap_hit_usd / 1e6)) +
  geom_point(aes(size = n_skaters), colour = "#1f77b4", alpha = 0.8) +
  geom_text(data = team_labels, aes(x = label_x, label = team_abbr),
            nudge_y = 0.08, size = 3) +
  scale_size_continuous(name = "Skaters (>=20 GP)", range = c(2, 7)) +
  labs(x = "TOI-weighted mean team betweenness",
       y = "Mean player cap hit ($M)",
       title = "Team-level network position and roster valuation",
       subtitle = "All teams; labels mark extreme averages; descriptive only") +
  theme(legend.position = "bottom")
ggsave(file.path(FIG, paste0("fig6_team_summary_", SEASON, ".png")),
       p6, width = 8, height = 5, dpi = 300)

# Fig 3: one team's 5v5 network (edges >= MIN_EDGE shared minutes)
e_tm <- edges |> filter(team_abbr == TEAM_EXAMPLE, shared_min >= MIN_EDGE)
v_tm <- nodes_team |> filter(team_abbr == TEAM_EXAMPLE, player_id %in% c(e_tm$player_1, e_tm$player_2)) |>
  left_join(skater_season |> select(player_id, player_name, position), by = "player_id")
g <- graph_from_data_frame(
  e_tm |> transmute(from = as.character(player_1), to = as.character(player_2), weight = shared_min),
  directed = FALSE,
  vertices = v_tm |> transmute(name = as.character(player_id), player_name, position,
                               toi_5v5_min, betweenness))
set.seed(42)
png(file.path(FIG, paste0("fig3_network_", TEAM_EXAMPLE, ".png")), width = 2400, height = 2400, res = 300)
plot(g,
     layout       = layout_with_fr(g, weights = E(g)$weight),
     vertex.size  = 6 + 30 * V(g)$betweenness / max(V(g)$betweenness, 1e-9),
     vertex.color = ifelse(V(g)$position == "D", pos_cols["Defence"], pos_cols["Forwards"]),
     vertex.label = V(g)$player_name, vertex.label.cex = 0.6, vertex.label.color = "black",
     edge.width   = 0.5 + 4 * E(g)$weight / max(E(g)$weight),
     edge.color   = adjustcolor("grey40", 0.5),
     main = paste0(TEAM_EXAMPLE, " 2024-25: 5v5 co-ice network (node size = betweenness)"))
legend("bottomleft", legend = c("Forward", "Defenceman"), pt.bg = pos_cols, pch = 21,
       pt.cex = 2, bty = "n")
dev.off()

cat("Figures written to", FIG, "\n")
