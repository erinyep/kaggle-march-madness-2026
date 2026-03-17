############################################################
# Compare seeds+rankings vs game statistics (hoopR team_box)
# 2025 tournament outcomes; data BEFORE RankingDayNum 128
# Standalone script - no bracket.R integration
############################################################

library(tidyverse)
library(janitor)
if (requireNamespace("pROC", quietly = TRUE)) library(pROC)

data_dir <- "data_mens"
if (!dir.exists(data_dir)) data_dir <- file.path("kaggle-march-madness-2026", "data_mens")
season <- 2025

############################################################
# 1. Load Kaggle data: seeds, rankings (before day 128), tournament
############################################################

seeds <- read_csv(file.path(data_dir, "MNCAATourneySeeds.csv"), show_col_types = FALSE) %>%
  filter(Season == season) %>%
  mutate(seed_numeric = as.numeric(substr(Seed, 2, 3)))

ordinals_raw <- read_csv(file.path(data_dir, "MMasseyOrdinals.csv"), show_col_types = FALSE)
available_days <- ordinals_raw %>% filter(Season == season) %>% pull(RankingDayNum) %>% unique()
days_before_128 <- available_days[available_days < 128]
ranking_day <- if (length(days_before_128) > 0) max(days_before_128) else min(available_days)
cat("Kaggle rankings: using day", ranking_day, "(latest before 128)\n")

ordinals <- ordinals_raw %>%
  filter(Season == season, RankingDayNum == ranking_day) %>%
  select(SystemName, TeamID, OrdinalRank)
rankings_wide <- ordinals %>%
  pivot_wider(names_from = SystemName, values_from = OrdinalRank, names_prefix = "rank_")

tourney <- read_csv(file.path(data_dir, "MNCAATourneyCompactResults.csv"), show_col_types = FALSE) %>%
  filter(Season == season) %>%
  mutate(game_id = row_number())

teams_kaggle <- read_csv(file.path(data_dir, "MTeams.csv"), show_col_types = FALSE)
spellings <- read_csv(file.path(data_dir, "MTeamSpellings.csv"), show_col_types = FALSE) %>%
  mutate(TeamNameSpelling = tolower(TeamNameSpelling))

############################################################
# 2. Load hoopR 2025 and build team_averages (replicate bracket.R exactly)
############################################################

games <- hoopR::load_mbb_schedule(seasons = season)
team_box <- hoopR::load_mbb_team_box(seasons = season)

# Same col_names_to_keep and flow as bracket.R (bracket does select then clean_names)
col_names_to_keep <- c(
  "game_id",
  "team_id",
  "points_in_paint",
  "defensive_rebounds",
  "assists",
  "steals",
  "blocks",
  "total_turnovers",
  "field_goals_made",
  "field_goals_attempted",
  "field_goal_pct",
  "three_point_field_goal_pct",
  "lead_changes"
)
team_box_clean <- team_box %>%
  select(any_of(col_names_to_keep)) %>%
  janitor::clean_names() %>%
  mutate(team_id = as.character(team_id))

# Replicate bracket.R: games_clean -> games_model -> games_team_centric -> team_averages
games_clean <- games %>%
  filter(status_type_completed == TRUE) %>%
  select(game_id, game_date, season, home_id, home_name, home_score, away_id, away_name, away_score) %>%
  janitor::clean_names() %>%
  mutate(
    home_id = as.character(home_id),
    away_id = as.character(away_id),
    home_win = ifelse(home_score > away_score, 1, 0)
  )

games_model <- games_clean %>%
  left_join(
    team_box_clean %>% rename_with(~paste0("home_", .), .cols = -c(game_id, team_id)),
    by = c("game_id" = "game_id", "home_id" = "team_id")
  ) %>%
  left_join(
    team_box_clean %>% rename_with(~paste0("away_", .), .cols = -c(game_id, team_id)),
    by = c("game_id" = "game_id", "away_id" = "team_id")
  ) %>%
  mutate(
    fg_pct_diff = coalesce(home_field_goal_pct, 0) - coalesce(away_field_goal_pct, 0),
    reb_diff = coalesce(home_defensive_rebounds, 0) - coalesce(away_defensive_rebounds, 0),
    ast_diff = coalesce(home_assists, 0) - coalesce(away_assists, 0)
  )

stat_suffixes <- c("field_goal_pct", "defensive_rebounds", "assists", "steals", "blocks",
                   "total_turnovers", "field_goals_made", "field_goals_attempted",
                   "three_point_field_goal_pct", "lead_changes", "points_in_paint")
add_team_opponent_stats <- function(.data, team_prefix, opponent_prefix) {
  for (s in stat_suffixes) {
    team_src <- paste0(team_prefix, s)
    opp_src <- paste0(opponent_prefix, s)
    if (team_src %in% names(.data) && opp_src %in% names(.data)) {
      .data[[paste0("team_", s)]] <- .data[[team_src]]
      .data[[paste0("opponent_", s)]] <- .data[[opp_src]]
    }
  }
  .data
}

games_home <- games_model %>%
  mutate(team_id = home_id, team_name = home_name, opponent_id = away_id, team_win = home_win) %>%
  add_team_opponent_stats("home_", "away_")
games_away <- games_model %>%
  mutate(team_id = away_id, team_name = away_name, opponent_id = home_id, team_win = 1L - home_win,
         fg_pct_diff = -fg_pct_diff, reb_diff = -reb_diff, ast_diff = -ast_diff) %>%
  add_team_opponent_stats("away_", "home_")

games_team_centric <- bind_rows(games_home, games_away) %>%
  select(game_id, team_id, team_name, team_win, fg_pct_diff, reb_diff, ast_diff,
         any_of(paste0("team_", stat_suffixes)),
         any_of(paste0("opponent_", stat_suffixes)))

team_averages <- games_team_centric %>%
  group_by(team_id, team_name) %>%
  summarise(
    avg_fg_pct = mean(as.numeric(team_field_goal_pct), na.rm = TRUE),
    avg_reb = mean(as.numeric(team_defensive_rebounds), na.rm = TRUE),
    avg_ast = mean(as.numeric(team_assists), na.rm = TRUE),
    .groups = "drop"
  ) %>%
  mutate(across(starts_with("avg_"), ~replace(., is.nan(.), NA)))

# Team lookup for Kaggle->hoopR mapping
team_lookup_hoopr <- bind_rows(
  games %>% distinct(home_id, home_name, home_display_name) %>%
    rename(team_id = home_id, team_name = home_name, display_name = home_display_name),
  games %>% distinct(away_id, away_name, away_display_name) %>%
    rename(team_id = away_id, team_name = away_name, display_name = away_display_name)
) %>%
  mutate(team_id = as.character(team_id)) %>%
  distinct(team_id, .keep_all = TRUE)


############################################################
# 3. Map Kaggle TeamID -> hoopR team_id (by name matching)
############################################################

kaggle_to_hoopr <- function(kaggle_id) {
  team_name <- teams_kaggle$TeamName[teams_kaggle$TeamID == kaggle_id][1]
  spell <- spellings %>% filter(TeamID == kaggle_id) %>% pull(TeamNameSpelling)
  candidates <- c(tolower(team_name), spell)
  candidates <- unique(na.omit(candidates[nchar(candidates) >= 2]))
  for (cand in candidates) {
    esc <- gsub("\\\\", "\\\\\\\\", cand, fixed = TRUE)
    esc <- gsub("([.^$*+?()[\\]|-])", "\\\\\\1", esc)
    pat <- paste0("\\b", esc, "\\b")
    idx <- which(
      grepl(pat, team_lookup_hoopr$team_name, ignore.case = TRUE) |
      grepl(pat, team_lookup_hoopr$display_name, ignore.case = TRUE)
    )[1]
    if (!is.na(idx)) return(team_lookup_hoopr$team_id[idx])
  }
  NA_character_
}

tourney_team_ids <- unique(c(tourney$WTeamID, tourney$LTeamID))
kaggle_hoopr_map <- tibble(
  kaggle_id = tourney_team_ids,
  hoopr_id = map_chr(kaggle_id, kaggle_to_hoopr)
)
n_mapped <- sum(!is.na(kaggle_hoopr_map$hoopr_id))
cat("Mapped", n_mapped, "/", nrow(kaggle_hoopr_map), "tournament teams to hoopR\n")

############################################################
# 4. Build matchup dataset: seeds+rankings AND game stats
############################################################

rank_cols <- intersect(paste0("rank_", c("POM", "SAG", "MAS", "RPI")), names(rankings_wide))
if (length(rank_cols) == 0) rank_cols <- names(rankings_wide)[grepl("^rank_", names(rankings_wide))]

# Winner rows
winner_rows <- tourney %>%
  left_join(seeds %>% select(TeamID, seed_numeric), by = c("WTeamID" = "TeamID")) %>% rename(WSeed = seed_numeric) %>%
  left_join(seeds %>% select(TeamID, seed_numeric), by = c("LTeamID" = "TeamID")) %>% rename(LSeed = seed_numeric) %>%
  transmute(game_id, team_id = WTeamID, opp_id = LTeamID, team_won = 1L, seed_diff = LSeed - WSeed)

loser_rows <- tourney %>%
  left_join(seeds %>% select(TeamID, seed_numeric), by = c("WTeamID" = "TeamID")) %>% rename(WSeed = seed_numeric) %>%
  left_join(seeds %>% select(TeamID, seed_numeric), by = c("LTeamID" = "TeamID")) %>% rename(LSeed = seed_numeric) %>%
  transmute(game_id, team_id = LTeamID, opp_id = WTeamID, team_won = 0L, seed_diff = WSeed - LSeed)

matchups <- bind_rows(winner_rows, loser_rows) %>%
  left_join(rankings_wide %>% select(TeamID, any_of(rank_cols)), by = c("team_id" = "TeamID")) %>%
  left_join(rankings_wide %>% select(TeamID, any_of(rank_cols)), by = c("opp_id" = "TeamID"), suffix = c("", "_opp"))

for (r in rank_cols) {
  if (paste0(r, "_opp") %in% names(matchups))
    matchups[[paste0(r, "_diff")]] <- matchups[[paste0(r, "_opp")]] - matchups[[r]]
}

# Add game stats: need hoopR team_id for both team and opp
team_avg_opp <- team_averages %>%
  rename(avg_fg_pct_opp = avg_fg_pct, avg_reb_opp = avg_reb, avg_ast_opp = avg_ast)
matchups <- matchups %>%
  left_join(kaggle_hoopr_map, by = c("team_id" = "kaggle_id")) %>%
  left_join(kaggle_hoopr_map, by = c("opp_id" = "kaggle_id"), suffix = c("", "_opp")) %>%
  left_join(team_averages, by = c("hoopr_id" = "team_id")) %>%
  left_join(team_avg_opp, by = c("hoopr_id_opp" = "team_id"))

matchups <- matchups %>%
  mutate(
    fg_pct_diff = coalesce(avg_fg_pct, 0) - coalesce(avg_fg_pct_opp, 0),
    reb_diff = coalesce(avg_reb, 0) - coalesce(avg_reb_opp, 0),
    ast_diff = coalesce(avg_ast, 0) - coalesce(avg_ast_opp, 0)
  )

# Complete cases: seeds+rankings
rank_diff_cols <- names(matchups)[grepl("rank_.*_diff$", names(matchups))]
matchups_seed_rank <- matchups %>%
  filter(complete.cases(select(., team_won, seed_diff, any_of(rank_diff_cols))))

# Complete cases: game stats (both teams must have hoopR data)
matchups_game_stats <- matchups %>%
  filter(!is.na(hoopr_id), !is.na(hoopr_id_opp),
         complete.cases(select(., team_won, fg_pct_diff, reb_diff, ast_diff)))

# Overlap: both models can predict
matchups_both <- matchups %>%
  filter(complete.cases(select(., team_won, seed_diff, any_of(rank_diff_cols))),
         !is.na(hoopr_id), !is.na(hoopr_id_opp),
         complete.cases(select(., fg_pct_diff, reb_diff, ast_diff)))

cat("\nMatchup rows: seeds+rankings", nrow(matchups_seed_rank),
    "| game stats", nrow(matchups_game_stats),
    "| both", nrow(matchups_both), "\n")

############################################################
# 5. Compare predictive power (AUC)
############################################################

get_auc <- function(actual, pred) {
  if (requireNamespace("pROC", quietly = TRUE))
    return(as.numeric(pROC::auc(actual, pred)))
  n1 <- sum(actual == 1); n0 <- sum(actual == 0)
  if (n1 == 0 || n0 == 0) return(NA_real_)
  r <- rank(pred)
  (sum(r[actual == 1]) - n1 * (n1 + 1) / 2) / (n1 * n0)
}

results <- tibble(model = character(), auc = numeric(), n = integer())

# Seeds + all rankings (on matchups_seed_rank)
if (length(rank_diff_cols) >= 2) {
  m_sr <- glm(as.formula(paste("team_won ~ seed_diff +", paste(rank_diff_cols, collapse = " + "))),
              data = matchups_seed_rank, family = binomial)
  pred_sr <- predict(m_sr, type = "response")
  results <- results %>% add_row(model = "seeds + all rankings", auc = get_auc(matchups_seed_rank$team_won, pred_sr), n = nrow(matchups_seed_rank))
}

# Game stats (fg_pct_diff, reb_diff, ast_diff) - on matchups_game_stats
m_gs <- glm(team_won ~ fg_pct_diff + reb_diff + ast_diff, data = matchups_game_stats, family = binomial)
pred_gs <- predict(m_gs, type = "response")
results <- results %>% add_row(model = "game stats (fg%, reb, ast)", auc = get_auc(matchups_game_stats$team_won, pred_gs), n = nrow(matchups_game_stats))

# Head-to-head on same matchups (both models have data)
if (nrow(matchups_both) >= 20) {
  m_sr2 <- glm(as.formula(paste("team_won ~ seed_diff +", paste(rank_diff_cols, collapse = " + "))),
               data = matchups_both, family = binomial)
  m_gs2 <- glm(team_won ~ fg_pct_diff + reb_diff + ast_diff, data = matchups_both, family = binomial)
  m_seed_gs <- glm(team_won ~ seed_diff + fg_pct_diff + reb_diff + ast_diff, data = matchups_both, family = binomial)
  m_combined <- glm(as.formula(paste("team_won ~ seed_diff +", paste(rank_diff_cols, collapse = " + "),
                                 "+ fg_pct_diff + reb_diff + ast_diff")),
                    data = matchups_both, family = binomial)
  pred_sr2 <- predict(m_sr2, type = "response")
  pred_gs2 <- predict(m_gs2, type = "response")
  pred_seed_gs <- predict(m_seed_gs, type = "response")
  pred_combined <- predict(m_combined, type = "response")
  results <- results %>% add_row(model = "seeds+rankings (on overlap)", auc = get_auc(matchups_both$team_won, pred_sr2), n = nrow(matchups_both))
  results <- results %>% add_row(model = "game stats (on overlap)", auc = get_auc(matchups_both$team_won, pred_gs2), n = nrow(matchups_both))
  results <- results %>% add_row(model = "seed + game stats", auc = get_auc(matchups_both$team_won, pred_seed_gs), n = nrow(matchups_both))
  results <- results %>% add_row(model = "seed + all rankings + game stats", auc = get_auc(matchups_both$team_won, pred_combined), n = nrow(matchups_both))
}

############################################################
# 6. Report
############################################################

cat("\n=== 2025: Seeds+Rankings vs Game Stats (data before day 128) ===\n\n")
print(results)

best <- results %>% filter(!is.na(auc)) %>% slice_max(auc, n = 1)
if (nrow(best) > 0)
  cat("\nBest predictor:", best$model[1], "AUC =", round(best$auc[1], 3), "\n")
