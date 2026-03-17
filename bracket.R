############################################################
# March Madness ML Starter Script
# Data sources:
#   hoopR
#   lbenz730/NCAA_Hoops
#   kaggleNCAA
############################################################

# Install packages if needed
packages <- c(
  "tidyverse",
  "hoopR",
  "devtools",
  "remotes",
  "janitor",
  "lubridate"
)

install_if_missing <- function(p){
  if(!require(p, character.only = TRUE)){
    install.packages(p)
    library(p, character.only = TRUE)
  }
}

lapply(packages, install_if_missing)

# GitHub packages (not on CRAN)
if(!require(kaggleNCAA, quietly = TRUE)){
  devtools::install_github("zachmayer/kaggleNCAA")
  library(kaggleNCAA)
}
if(!require(ncaahoopR)){
  remotes::install_github("lbenz730/ncaahoopR")
  library(ncaahoopR)
}

############################################################
# Define season
############################################################

season <- 2026   # 2025-26 season

############################################################
# 1. Pull game results using hoopR
############################################################

games <- hoopR::load_mbb_schedule(seasons = season)

glimpse(games)

# Team lookup: mascot + display name + location (for matchup search by "Duke", "Michigan St", etc.)
team_lookup <- bind_rows(
  games %>% distinct(home_id, home_name, home_display_name, home_location, home_short_display_name) %>%
    rename(team_id = home_id, team_name = home_name, display_name = home_display_name, location = home_location, short_name = home_short_display_name),
  games %>% distinct(away_id, away_name, away_display_name, away_location, away_short_display_name) %>%
    rename(team_id = away_id, team_name = away_name, display_name = away_display_name, location = away_location, short_name = away_short_display_name)
) %>%
  mutate(team_id = as.character(team_id)) %>%
  distinct(team_id, .keep_all = TRUE)

# Keep completed games only
games_clean <- games %>%
  filter(status_type_completed == TRUE) %>%
  select(
    game_id,
    game_date,
    groups_short_name,
    season,
    home_id,
    home_name,
    home_score,
    away_id,
    away_name,
    away_score,
    neutral_site
  ) %>%
  janitor::clean_names()

## Add team_box data for points, rebounds, assists, etc.

team_box <- hoopR::load_mbb_team_box(seasons = season)

glimpse(team_box)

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
  select(all_of(col_names_to_keep)) %>%
  janitor::clean_names()

## Add player_box data for points, rebounds, assists, etc.

player_box <- hoopR::load_mbb_player_box(seasons = season)

############################################################
# 2. Create win/loss variables
############################################################

games_clean <- games_clean %>%
  mutate(
    home_win = ifelse(home_score > away_score, 1, 0),
    score_diff = home_score - away_score
  )

############################################################
# 3. Join team_box to games (home and away stats)
############################################################

# Ensure matching types for join (schedule may use character, team_box uses integer)
games_clean <- games_clean %>%
  mutate(
    home_id = as.character(home_id),
    away_id = as.character(away_id)
  )
team_box_clean <- team_box_clean %>%
  mutate(team_id = as.character(team_id))

games_model <- games_clean %>%
  left_join(
    team_box_clean %>%
      rename_with(~paste0("home_", .), .cols = -c(game_id, team_id)),
    by = c("game_id" = "game_id", "home_id" = "team_id")
  ) %>%
  left_join(
    team_box_clean %>%
      rename_with(~paste0("away_", .), .cols = -c(game_id, team_id)),
    by = c("game_id" = "game_id", "away_id" = "team_id")
  )

############################################################
# 4. Feature engineering
############################################################

# Example: differences in team box stats (adjust columns to match your team_box_clean)
games_model <- games_model %>%
  mutate(
    fg_pct_diff = coalesce(home_field_goal_pct, 0) - coalesce(away_field_goal_pct, 0),
    reb_diff = coalesce(home_defensive_rebounds, 0) - coalesce(away_defensive_rebounds, 0),
    ast_diff = coalesce(home_assists, 0) - coalesce(away_assists, 0)
  )

############################################################
# 6. Convert to Kaggle matchup format
############################################################

kaggle_games <- games_model %>%
  mutate(
    Team1 = home_name,
    Team2 = away_name,
    Team1Score = home_score,
    Team2Score = away_score
  )

############################################################
# 7. Team-centric data: all games (home + away) per team
############################################################

# Reshape to one row per team-game: outcome = did THIS team win?
# Add team_* and opponent_* raw stats (from team's perspective)
# Home perspective: team = home, opponent = away
# Away perspective: team = away, opponent = home
stat_suffixes <- c("field_goal_pct", "defensive_rebounds", "assists", "steals", "blocks",
                   "total_turnovers", "field_goals_made", "field_goals_attempted",
                   "three_point_field_goal_pct", "lead_changes", "points_in_paint")

# Helper: add team_* and opponent_* from home_* and away_* (for home-perspective rows)
add_team_opponent_stats <- function(.data, team_prefix, opponent_prefix) {
  for (s in stat_suffixes) {
    team_src <- paste0(team_prefix, s)
    opp_src <- paste0(opponent_prefix, s)
    if (team_src %in% names(.data) && opp_src %in% names(.data)) {
      .data[[paste0("team_", s)]] <- .data[[team_src]]
      .data[[paste0("opponent_", s)]] <- .data[[opp_src]]
    }
  }
  return(.data)
}

games_home <- games_model %>%
  mutate(
    team_id = home_id,
    team_name = home_name,
    opponent_id = away_id,
    opponent_name = away_name,
    team_win = home_win
  ) %>%
  add_team_opponent_stats("home_", "away_")

games_away <- games_model %>%
  mutate(
    team_id = away_id,
    team_name = away_name,
    opponent_id = home_id,
    opponent_name = home_name,
    team_win = 1L - home_win,
    fg_pct_diff = -fg_pct_diff,
    reb_diff = -reb_diff,
    ast_diff = -ast_diff
  ) %>%
  add_team_opponent_stats("away_", "home_")

# Stack: each game appears twice (once per team), outcome = that team's win
games_team_centric <- bind_rows(games_home, games_away) %>%
  select(game_id, game_date, season, team_id, team_name, opponent_id, opponent_name,
         team_win, fg_pct_diff, reb_diff, ast_diff,
         any_of(paste0("team_", stat_suffixes)),
         any_of(paste0("opponent_", stat_suffixes)))

############################################################
# 8. Per-team win models: per-team feature selection and fit
############################################################

# Candidate features: diffs and/or raw team/opponent stats
candidate_vars <- c(
  "fg_pct_diff", "reb_diff", "ast_diff",
  "team_field_goal_pct", "opponent_field_goal_pct",
  "team_defensive_rebounds", "opponent_defensive_rebounds",
  "team_assists", "opponent_assists",
  "team_total_turnovers", "opponent_total_turnovers"
)
candidate_vars <- intersect(candidate_vars, names(games_team_centric))

# Per-team feature selection: correlate each candidate with team_win using that team's games only
get_top_features <- function(.data) {
  if (nrow(.data) < 10) return(character(0))
  y <- .data$team_win
  imp <- .data %>%
    select(any_of(candidate_vars)) %>%
    mutate(across(everything(), as.numeric)) %>%
    map_dbl(~abs(cor(.x, y, use = "pairwise.complete.obs"))) %>%
    { replace(., is.na(.), 0) }
  names(sort(imp, decreasing = TRUE))[1:min(2, length(imp))]
}

# Fit per-team model: each team gets its own top 2 features and model
fit_team_glm <- function(.data, top_feats) {
  if (nrow(.data) < 10) return(NULL)
  if (sum(.data$team_win) == 0 || sum(.data$team_win) == nrow(.data)) return(NULL)  # no variation
  if (length(top_feats) == 0) top_feats <- "fg_pct_diff"  # fallback
  formula_win <- as.formula(paste("team_win ~", paste(top_feats, collapse = " + ")))
  fit <- suppressWarnings(
    tryCatch(glm(formula_win, data = .data, family = binomial), error = function(e) NULL)
  )
  if (is.null(fit) || !fit$converged) {
    f1 <- as.formula(paste("team_win ~", top_feats[1]))
    fit <- suppressWarnings(
      tryCatch(glm(f1, data = .data, family = binomial), error = function(e) NULL)
    )
  }
  if (!is.null(fit) && !fit$converged) return(NULL)
  fit
}

team_ids <- games_team_centric %>% distinct(team_id, team_name)

team_models <- team_ids %>%
  mutate(
    data = map(team_id, ~filter(games_team_centric, team_id == .x)),
    n_games = map_int(data, nrow),
    top_features = map(data, get_top_features),
    model = map2(data, top_features, fit_team_glm)
  )

# Inspect: show variety of per-team top features
top_feats_sample <- team_models %>% filter(!map_lgl(model, is.null)) %>% slice(1:5)
print("Per-team top features (sample):")
for (i in seq_len(nrow(top_feats_sample))) {
  print(paste(" ", top_feats_sample$team_name[i], ":", paste(top_feats_sample$top_features[[i]], collapse = ", ")))
}

# Diagnostic: teams with vs without fitted models
team_models <- team_models %>%
  mutate(has_model = !map_lgl(model, is.null))
print(paste("Teams with model:", sum(team_models$has_model), "/", nrow(team_models)))

# Show a team that has a model (Duke may be "Duke Blue Devils" or have <10 games)
sample_team <- team_models %>% filter(has_model) %>% slice(1)
# To inspect Duke specifically: team_models %>% filter(grepl("Duke", team_name))
if (nrow(sample_team) > 0) {
  print(paste("Sample model for:", sample_team$team_name, "(", sample_team$n_games, "games)"))
  sample_team %>% pull(model) %>% pluck(1) %>% summary()
}

# Named list for lookup (by team_id) - only teams with fitted models
model_list <- team_models %>%
  filter(has_model) %>%
  { set_names(pull(., model), pull(., team_id)) }

############################################################
# 9. Fallback: global model + team win rate (for teams without per-team model)
############################################################

# Global model: top 2 features across all data, for fallback when no per-team model
global_imp <- games_team_centric %>%
  select(any_of(candidate_vars)) %>%
  mutate(across(everything(), as.numeric)) %>%
  map_dbl(~abs(cor(.x, games_team_centric$team_win, use = "pairwise.complete.obs"))) %>%
  { replace(., is.na(.), 0) }
global_top <- names(sort(global_imp, decreasing = TRUE))[1:min(2, length(global_imp))]
if (length(global_top) == 0) global_top <- "fg_pct_diff"
global_formula <- as.formula(paste("team_win ~", paste(global_top, collapse = " + ")))
global_model <- glm(global_formula, data = games_team_centric, family = binomial)

# Win rate per team (for fallback when no per-team model)
team_win_rates <- games_team_centric %>%
  group_by(team_id, team_name) %>%
  summarise(win_rate = mean(team_win, na.rm = TRUE), n_games = n(), .groups = "drop")

# Add win_rate to team_models for easy lookup
team_models <- team_models %>%
  left_join(select(team_win_rates, team_id, win_rate), by = "team_id")

# Predict win probability: team model if available, else blend of global + win rate
# new_data must have all candidate_vars (each team's model uses its own subset)
# blend: (1 - alpha) * global_pred + alpha * win_rate (alpha = weight on historical win rate)
predict_team_win_prob <- function(team_id, new_data, alpha = 0.3) {
  global_pred <- predict(global_model, newdata = new_data, type = "response")
  team_mod <- model_list[[team_id]]
  if (!is.null(team_mod)) {
    return(predict(team_mod, newdata = new_data, type = "response"))
  }
  wr <- team_win_rates$win_rate[team_win_rates$team_id == team_id]
  if (length(wr) == 0) wr <- 0.5  # unknown team
  (1 - alpha) * global_pred + alpha * wr
}

############################################################
# 10. Matchup predictions: who would win?
############################################################

# Team season averages (for features in matchup prediction; need all candidate vars)
team_averages <- games_team_centric %>%
  group_by(team_id, team_name) %>%
  summarise(
    avg_fg_pct = mean(as.numeric(team_field_goal_pct), na.rm = TRUE),
    avg_reb = mean(as.numeric(team_defensive_rebounds), na.rm = TRUE),
    avg_ast = mean(as.numeric(team_assists), na.rm = TRUE),
    avg_turnovers = mean(as.numeric(team_total_turnovers), na.rm = TRUE),
    .groups = "drop"
  ) %>%
  mutate(across(starts_with("avg_"), ~replace(., is.nan(.), NA)))

# Predict matchup: Team A vs Team B (returns P(Team A wins))
# team_a, team_b can be team_id, mascot, or school name (e.g. "Duke", "Michigan St", "North Carolina")
predict_matchup <- function(team_a, team_b, alpha = 0.3) {
  lookup_id <- function(x) {
    if (as.character(x) %in% team_averages$team_id) return(as.character(x))
    x <- as.character(x)
    # Use word boundaries so "Kansas" doesn't match "Arkansas"
    x_esc <- gsub("\\\\", "\\\\\\\\", x, fixed = TRUE)
    x_esc <- gsub("([.^$*+?()[\\]|-])", "\\\\\\1", x_esc)
    pat <- paste0("\\b", x_esc, "\\b")
    idx <- which(
      grepl(pat, team_lookup$team_name, ignore.case = TRUE) |
      grepl(pat, team_lookup$display_name, ignore.case = TRUE) |
      grepl(pat, team_lookup$location, ignore.case = TRUE) |
      grepl(pat, team_lookup$short_name, ignore.case = TRUE)
    )[1]
    if (is.na(idx)) return(NA_character_) else team_lookup$team_id[idx]
  }
  id_a <- lookup_id(team_a)
  id_b <- lookup_id(team_b)
  if (is.na(id_a) || is.na(id_b)) return(NULL)
  avg_a <- team_averages %>% filter(team_id == id_a) %>% slice(1)
  avg_b <- team_averages %>% filter(team_id == id_b) %>% slice(1)
  if (nrow(avg_a) == 0 || nrow(avg_b) == 0) return(NULL)
  # Build new_data with all candidate vars (team = A, opponent = B)
  new_data <- data.frame(
    fg_pct_diff = coalesce(avg_a$avg_fg_pct, 0) - coalesce(avg_b$avg_fg_pct, 0),
    reb_diff = coalesce(avg_a$avg_reb, 0) - coalesce(avg_b$avg_reb, 0),
    ast_diff = coalesce(avg_a$avg_ast, 0) - coalesce(avg_b$avg_ast, 0),
    team_field_goal_pct = coalesce(avg_a$avg_fg_pct, 0),
    opponent_field_goal_pct = coalesce(avg_b$avg_fg_pct, 0),
    team_defensive_rebounds = coalesce(avg_a$avg_reb, 0),
    opponent_defensive_rebounds = coalesce(avg_b$avg_reb, 0),
    team_assists = coalesce(avg_a$avg_ast, 0),
    opponent_assists = coalesce(avg_b$avg_ast, 0),
    team_total_turnovers = coalesce(avg_a$avg_turnovers, 0),
    opponent_total_turnovers = coalesce(avg_b$avg_turnovers, 0)
  )
  prob_a_wins <- predict_team_win_prob(id_a, new_data, alpha = alpha)
  disp_a <- team_lookup$display_name[team_lookup$team_id == id_a][1]
  disp_b <- team_lookup$display_name[team_lookup$team_id == id_b][1]
  tibble(
    team_a = coalesce(disp_a, avg_a$team_name),
    team_b = coalesce(disp_b, avg_b$team_name),
    prob_team_a_wins = as.numeric(prob_a_wins),
    prob_team_b_wins = 1 - as.numeric(prob_a_wins),
    predicted_winner = ifelse(prob_a_wins >= 0.5, coalesce(disp_a, avg_a$team_name), coalesce(disp_b, avg_b$team_name))
  )
}

# Example: run a few matchups
matchups <- list(
  c("Duke", "North Carolina"),
  c("St John's", "Northern Iowa")
)
for (m in matchups) {
  res <- predict_matchup(m[1], m[2])
  if (!is.null(res)) print(res) else message("Matchup not found: ", m[1], " vs ", m[2])
}

############################################################
# 11. Quick exploratory checks
############################################################

summary(games_model)

ggplot(games_model, aes(score_diff)) +
  geom_histogram(bins = 40)

############################################################
# 12. 2026 Combined Model: seed + all rankings + game stats
#     Trained on 2026 regular season (tournament teams only); 10k bracket simulations
#     Uses glmnet ridge (alpha=0) to handle multicollinearity and separation
############################################################

library(readr)
if (!require("glmnet", quietly = TRUE)) {
  install.packages("glmnet")
  library(glmnet)
}

data_dir <- "data_mens"
if (!dir.exists(data_dir)) data_dir <- file.path("kaggle-march-madness-2026", "data_mens")

teams_kaggle <- read_csv(file.path(data_dir, "MTeams.csv"), show_col_types = FALSE)
spellings <- read_csv(file.path(data_dir, "MTeamSpellings.csv"), show_col_types = FALSE) %>%
  mutate(TeamNameSpelling = tolower(TeamNameSpelling))

kaggle_to_hoopr <- function(kid, lookup) {
  nm <- teams_kaggle$TeamName[teams_kaggle$TeamID == kid][1]
  sp <- spellings %>% filter(TeamID == kid) %>% pull(TeamNameSpelling)
  for (cand in unique(c(tolower(nm), sp))) {
    if (is.na(cand) || nchar(cand) < 2) next
    esc <- gsub("\\\\", "\\\\\\\\", cand, fixed = TRUE)
    esc <- gsub("([.^$*+?()[\\]|-])", "\\\\\\1", esc)
    idx <- which(grepl(paste0("\\b", esc, "\\b"), lookup$team_name, ignore.case = TRUE) |
                 grepl(paste0("\\b", esc, "\\b"), lookup$display_name, ignore.case = TRUE))[1]
    if (!is.na(idx)) return(lookup$team_id[idx])
  }
  NA_character_
}

# Load 2026 seeds and rankings
seeds_2026 <- read_csv(file.path(data_dir, "MNCAATourneySeeds.csv"), show_col_types = FALSE) %>%
  filter(Season == 2026) %>% mutate(seed_numeric = as.numeric(substr(Seed, 2, 3)))
days_2026 <- read_csv(file.path(data_dir, "MMasseyOrdinals.csv"), show_col_types = FALSE) %>%
  filter(Season == 2026) %>% pull(RankingDayNum) %>% unique()
rank_day_2026 <- if (length(days_2026[days_2026 < 128]) > 0) max(days_2026[days_2026 < 128]) else min(days_2026)
rankings_2026 <- read_csv(file.path(data_dir, "MMasseyOrdinals.csv"), show_col_types = FALSE) %>%
  filter(Season == 2026, RankingDayNum == rank_day_2026) %>%
  select(SystemName, TeamID, OrdinalRank) %>%
  pivot_wider(names_from = SystemName, values_from = OrdinalRank, names_prefix = "rank_")

rank_cols <- names(rankings_2026)[grepl("^rank_", names(rankings_2026))]
rank_diff_cols_shared <- paste0(rank_cols, "_diff")

# Kaggle <-> hoopR mapping for 2026 tournament teams
kaggle_hoopr_2026 <- tibble(kaggle_id = seeds_2026$TeamID,
                            hoopr_id = map_chr(kaggle_id, ~kaggle_to_hoopr(.x, team_lookup)))
hoopr_to_kaggle <- kaggle_hoopr_2026 %>% filter(!is.na(hoopr_id)) %>% distinct(hoopr_id, .keep_all = TRUE) %>% select(hoopr_id, kaggle_id)

# Build training matchups from 2026 regular season games (tournament teams only)
tourney_hoopr_ids <- na.omit(kaggle_hoopr_2026$hoopr_id)
matchups_2026 <- games_team_centric %>%
  filter(team_id %in% tourney_hoopr_ids, opponent_id %in% tourney_hoopr_ids) %>%
  mutate(team_won = team_win) %>%
  left_join(hoopr_to_kaggle, by = c("team_id" = "hoopr_id")) %>%
  left_join(hoopr_to_kaggle, by = c("opponent_id" = "hoopr_id"), suffix = c("", "_opp")) %>%
  left_join(seeds_2026 %>% select(TeamID, seed_numeric), by = c("kaggle_id" = "TeamID")) %>%
  left_join(seeds_2026 %>% select(TeamID, seed_numeric), by = c("kaggle_id_opp" = "TeamID"), suffix = c("", "_opp")) %>%
  mutate(seed_diff = seed_numeric_opp - seed_numeric) %>%
  left_join(rankings_2026, by = c("kaggle_id" = "TeamID")) %>%
  left_join(rankings_2026, by = c("kaggle_id_opp" = "TeamID"), suffix = c("", "_opp"))
for (r in rank_cols) {
  if (paste0(r, "_opp") %in% names(matchups_2026))
    matchups_2026[[paste0(r, "_diff")]] <- matchups_2026[[paste0(r, "_opp")]] - matchups_2026[[r]]
}

matchups_2026_complete <- matchups_2026 %>%
  filter(complete.cases(select(., team_won, seed_diff, any_of(rank_diff_cols_shared), fg_pct_diff, reb_diff, ast_diff)))

rank_diff_cols_shared <- rank_diff_cols_shared[rank_diff_cols_shared %in% names(matchups_2026_complete)]
f_combined <- as.formula(paste("team_won ~ seed_diff +", paste(rank_diff_cols_shared, collapse = " + "),
                         "+ fg_pct_diff + reb_diff + ast_diff"))
X_combined <- model.matrix(f_combined, data = matchups_2026_complete)[, -1]
y_combined <- matchups_2026_complete$team_won
model_combined <- cv.glmnet(X_combined, y_combined, family = "binomial", alpha = 0, nfolds = 5)
combined_pred_names <- colnames(X_combined)
cat("Combined model (seed+rankings+game stats) trained on 2026 regular season, n =", nrow(matchups_2026_complete), "(glmnet ridge)\n")

# 2026 features: seeds, rankings, game stats (team_averages from bracket.R)
team_features_2026 <- seeds_2026 %>%
  left_join(rankings_2026, by = "TeamID") %>%
  left_join(kaggle_hoopr_2026, by = c("TeamID" = "kaggle_id")) %>%
  left_join(team_averages %>% select(team_id, avg_fg_pct, avg_reb, avg_ast), by = c("hoopr_id" = "team_id"))

# predict_matchup_combined: P(team_a wins) for Kaggle TeamIDs
predict_matchup_combined <- function(kaggle_id_a, kaggle_id_b) {
  fa <- team_features_2026 %>% filter(TeamID == kaggle_id_a) %>% slice(1)
  fb <- team_features_2026 %>% filter(TeamID == kaggle_id_b) %>% slice(1)
  if (nrow(fa) == 0 || nrow(fb) == 0) return(NA)
  seed_diff <- fb$seed_numeric - fa$seed_numeric
  newd <- data.frame(seed_diff = seed_diff)
  for (r in rank_cols) {
    rd <- paste0(r, "_diff")
    newd[[rd]] <- (if (r %in% names(fb)) coalesce(fb[[r]], 0) else 0) - (if (r %in% names(fa)) coalesce(fa[[r]], 0) else 0)
  }
  newd$fg_pct_diff <- coalesce(fa$avg_fg_pct, 0) - coalesce(fb$avg_fg_pct, 0)
  newd$reb_diff <- coalesce(fa$avg_reb, 0) - coalesce(fb$avg_reb, 0)
  newd$ast_diff <- coalesce(fa$avg_ast, 0) - coalesce(fb$avg_ast, 0)
  for (col in combined_pred_names) {
    if (!col %in% names(newd)) newd[[col]] <- 0
  }
  newx <- as.matrix(newd[, combined_pred_names, drop = FALSE])
  pred <- predict(model_combined, newx = newx, type = "response", s = "lambda.1se")
  as.numeric(pred)
}

# Precompute P(team_a wins) for all tournament team pairs (avoids 670k predict calls)
all_team_ids <- unique(seeds_2026$TeamID)
prob_matrix <- matrix(NA_real_, length(all_team_ids), length(all_team_ids),
                      dimnames = list(all_team_ids, all_team_ids))
for (i in seq_along(all_team_ids)) {
  for (j in seq_along(all_team_ids)) {
    if (i >= j) next
    p <- predict_matchup_combined(all_team_ids[i], all_team_ids[j])
    prob_matrix[i, j] <- if (is.na(p)) 0.5 else p
    prob_matrix[j, i] <- 1 - prob_matrix[i, j]
  }
}
cat("Precomputed", sum(!is.na(prob_matrix)) / 2, "matchup probabilities\n")

############################################################
# 13. Bracket simulation: 10k runs
############################################################

# Parse seed: W01 -> 1, W16a -> 16, extract region
seeds_2026 <- seeds_2026 %>%
  mutate(region = substr(Seed, 1, 1),
         seed_slot = as.numeric(gsub("[^0-9]", "", substr(Seed, 2, 4))))

# Play-in pairs: (region, seed_slot) -> list of 2 TeamIDs
playin_pairs <- seeds_2026 %>%
  filter(grepl("a$|b$", Seed)) %>%
  mutate(seed_slot = ifelse(grepl("16", Seed), 16, 11)) %>%
  group_by(region, seed_slot) %>%
  filter(n() == 2) %>%
  summarise(teams = list(TeamID), .groups = "drop")

# NCAA bracket order for R64: 1v16, 8v9, 4v13, 5v12, 2v15, 7v10, 3v14, 6v11
# (teams ordered by seed 1..16 must be reordered to this bracket order)
bracket_order_r64 <- c(1, 16, 8, 9, 4, 13, 5, 12, 2, 15, 7, 10, 3, 14, 6, 11)

simulate_game <- function(team_a, team_b) {
  p <- prob_matrix[as.character(team_a), as.character(team_b)]
  if (is.na(p)) p <- 0.5
  if (runif(1) < p) team_a else team_b
}

# Run one full bracket simulation; returns list(champion, games)
run_one_simulation <- function() {
  regions <- c("W", "X", "Y", "Z")
  games <- list()
  g <- 1
  # Resolve all play-ins first
  playin_winners <- list()
  for (i in seq_len(nrow(playin_pairs))) {
    teams <- playin_pairs$teams[[i]]
    w <- simulate_game(teams[1], teams[2])
    playin_winners[[paste0(playin_pairs$region[i], "_", playin_pairs$seed_slot[i])]] <- w
    games[[g]] <- tibble(round = "PlayIn", region = playin_pairs$region[i], slot = playin_pairs$seed_slot[i],
                        team_a = teams[1], team_b = teams[2], winner = w)
    g <- g + 1
  }
  # Get 16 teams per region
  region_16 <- list()
  for (reg in regions) {
    reg_all <- seeds_2026 %>% filter(region == reg)
    direct <- reg_all %>% filter(!grepl("a$|b$", Seed)) %>% select(seed_slot, TeamID)
    playin_reg <- playin_pairs %>% filter(region == reg)
    for (j in seq_len(nrow(playin_reg))) {
      slot <- playin_reg$seed_slot[j]
      w <- playin_winners[[paste0(reg, "_", slot)]]
      if (slot %in% direct$seed_slot)
        direct <- direct %>% mutate(TeamID = if_else(seed_slot == slot, w, TeamID))
      else
        direct <- bind_rows(direct, tibble(seed_slot = slot, TeamID = w))
    }
    teams_by_seed <- direct %>% arrange(seed_slot) %>% pull(TeamID)
    region_16[[reg]] <- teams_by_seed[bracket_order_r64]
  }
  # Simulate each region (8 -> 4 -> 2 -> 1)
  final_four <- c()
  for (reg in regions) {
    teams <- region_16[[reg]]
    rd <- 1
    while (length(teams) > 1) {
      next_teams <- c()
      for (i in seq(1, length(teams), 2)) {
        w <- simulate_game(teams[i], teams[i+1])
        next_teams <- c(next_teams, w)
        game_slot <- (i + 1) / 2
        games[[g]] <- tibble(round = c("R64","R32","S16","E8")[rd], region = reg, slot = game_slot,
                             team_a = teams[i], team_b = teams[i+1], winner = w)
        g <- g + 1
      }
      teams <- next_teams
      rd <- rd + 1
    }
    final_four <- c(final_four, teams[1])
  }
  # Final Four
  s1 <- simulate_game(final_four[1], final_four[2])
  s2 <- simulate_game(final_four[3], final_four[4])
  champion <- simulate_game(s1, s2)
  games[[g]] <- tibble(round = "F4", region = NA_character_, slot = 1L, team_a = final_four[1], team_b = final_four[2], winner = s1)
  games[[g+1]] <- tibble(round = "F4", region = NA_character_, slot = 2L, team_a = final_four[3], team_b = final_four[4], winner = s2)
  games[[g+2]] <- tibble(round = "Final", region = NA_character_, slot = 1L, team_a = s1, team_b = s2, winner = champion)
  list(champion = champion, games = bind_rows(games))
}

# Run simulations (parallel on macOS/Linux for ~4x speedup)
n_sim <- 50000
set.seed(85)
n_cores <- parallel::detectCores() - 1
n_cores <- max(1, min(n_cores, 4))
sim_results <- if (n_cores > 1) {
  parallel::mclapply(seq_len(n_sim), function(i) run_one_simulation(), mc.cores = n_cores)
} else {
  lapply(seq_len(n_sim), function(i) run_one_simulation())
}
champions <- sapply(sim_results, function(x) x$champion)
sim_games <- bind_rows(lapply(sim_results, function(x) x$games), .id = "sim_id")

# Summary
champ_counts <- tibble(TeamID = champions) %>%
  count(TeamID, sort = TRUE) %>%
  left_join(teams_kaggle %>% select(TeamID, TeamName), by = "TeamID") %>%
  mutate(pct = n / n_sim * 100)

# Aggregate simulation data: P(team_a wins) when (round, region, slot, team_a, team_b) occurred
sim_matchup_stats <- sim_games %>%
  mutate(region_key = coalesce(region, "FF")) %>%
  group_by(round, region_key, slot, team_a, team_b) %>%
  summarise(n_occurred = n(), prob_team_a_wins = mean(winner == team_a), .groups = "drop")

cat("\n=== 2026 Bracket Simulation (10k runs) ===\n")
cat("Top 10 championship probabilities:\n")
print(head(champ_counts, 10))

############################################################
# 14. Most-likely bracket using simulation data
#     Uses champ_counts/sim_matchup_stats: picks winner from sim win rate at each slot
#     Adds prob_team_a_wins (from sim or prob_matrix fallback)
############################################################

# Get P(team_a wins) for a matchup: prefer sim data, else prob_matrix
get_prob_a_wins <- function(team_a, team_b, round, region, slot) {
  reg_key <- coalesce(region, "FF")
  sim_row <- sim_matchup_stats %>%
    filter(round == !!round, region_key == reg_key, slot == !!slot,
           team_a == !!team_a, team_b == !!team_b) %>%
    slice(1)
  if (nrow(sim_row) > 0 && sim_row$n_occurred >= 10) {
    return(sim_row$prob_team_a_wins)
  }
  p <- prob_matrix[as.character(team_a), as.character(team_b)]
  if (is.na(p)) 0.5 else p
}

fill_bracket_most_likely <- function() {
  regions <- c("W", "X", "Y", "Z")
  playin_winners <- list()
  for (i in seq_len(nrow(playin_pairs))) {
    teams <- playin_pairs$teams[[i]]
    prob_a <- get_prob_a_wins(teams[1], teams[2], "PlayIn", playin_pairs$region[i], playin_pairs$seed_slot[i])
    w <- if (prob_a >= 0.5) teams[1] else teams[2]
    playin_winners[[paste0(playin_pairs$region[i], "_", playin_pairs$seed_slot[i])]] <- w
  }
  region_16 <- list()
  for (reg in regions) {
    reg_all <- seeds_2026 %>% filter(region == reg)
    direct <- reg_all %>% filter(!grepl("a$|b$", Seed)) %>% select(seed_slot, TeamID)
    playin_reg <- playin_pairs %>% filter(region == reg)
    for (j in seq_len(nrow(playin_reg))) {
      slot <- playin_reg$seed_slot[j]
      w <- playin_winners[[paste0(reg, "_", slot)]]
      if (slot %in% direct$seed_slot)
        direct <- direct %>% mutate(TeamID = if_else(seed_slot == slot, w, TeamID))
      else
        direct <- bind_rows(direct, tibble(seed_slot = slot, TeamID = w))
    }
    teams_by_seed <- direct %>% arrange(seed_slot) %>% pull(TeamID)
    region_16[[reg]] <- teams_by_seed[bracket_order_r64]
  }
  bracket <- list()
  r <- 1
  # Play-in
  for (i in seq_len(nrow(playin_pairs))) {
    teams <- playin_pairs$teams[[i]]
    winner <- playin_winners[[paste0(playin_pairs$region[i], "_", playin_pairs$seed_slot[i])]]
    prob_a <- get_prob_a_wins(teams[1], teams[2], "PlayIn", playin_pairs$region[i], playin_pairs$seed_slot[i])
    bracket[[r]] <- tibble(round = "PlayIn", region = playin_pairs$region[i], seed_slot = playin_pairs$seed_slot[i],
                           team_a = teams[1], team_b = teams[2], winner = winner, prob_team_a_wins = prob_a)
    r <- r + 1
  }
  # Region rounds
  region_champs <- list()
  for (reg in regions) {
    teams <- region_16[[reg]]
    rd <- 1
    while (length(teams) > 1) {
      next_teams <- c()
      for (i in seq(1, length(teams), 2)) {
        game_slot <- (i + 1) / 2
        prob_a <- get_prob_a_wins(teams[i], teams[i+1], c("R64","R32","S16","E8")[rd], reg, game_slot)
        w <- if (prob_a >= 0.5) teams[i] else teams[i+1]
        next_teams <- c(next_teams, w)
        bracket[[r]] <- tibble(round = c("R64","R32","S16","E8")[rd], region = reg, seed_slot = game_slot,
                               team_a = teams[i], team_b = teams[i+1], winner = w, prob_team_a_wins = prob_a)
        r <- r + 1
      }
      teams <- next_teams
      rd <- rd + 1
    }
    region_champs[[reg]] <- teams[1]
  }
  # Final Four
  final_four <- sapply(regions, function(reg) region_champs[[reg]])
  prob_s1 <- get_prob_a_wins(final_four[1], final_four[2], "F4", NA, 1L)
  s1 <- if (prob_s1 >= 0.5) final_four[1] else final_four[2]
  prob_s2 <- get_prob_a_wins(final_four[3], final_four[4], "F4", NA, 2L)
  s2 <- if (prob_s2 >= 0.5) final_four[3] else final_four[4]
  prob_champ <- get_prob_a_wins(s1, s2, "Final", NA, 1L)
  champ <- if (prob_champ >= 0.5) s1 else s2
  bracket[[r]] <- tibble(round = "F4", region = NA_character_, seed_slot = 1L,
                         team_a = final_four[1], team_b = final_four[2], winner = s1, prob_team_a_wins = prob_s1)
  bracket[[r+1]] <- tibble(round = "F4", region = NA_character_, seed_slot = 2L,
                            team_a = final_four[3], team_b = final_four[4], winner = s2, prob_team_a_wins = prob_s2)
  bracket[[r+2]] <- tibble(round = "Final", region = NA_character_, seed_slot = 1L,
                            team_a = s1, team_b = s2, winner = champ, prob_team_a_wins = prob_champ)
  bind_rows(bracket)
}

bracket_ml <- fill_bracket_most_likely() %>%
  left_join(teams_kaggle %>% select(TeamID, TeamName), by = c("team_a" = "TeamID")) %>%
  rename(team_a_name = TeamName) %>%
  left_join(teams_kaggle %>% select(TeamID, TeamName), by = c("team_b" = "TeamID")) %>%
  rename(team_b_name = TeamName) %>%
  left_join(teams_kaggle %>% select(TeamID, TeamName), by = c("winner" = "TeamID")) %>%
  rename(winner_name = TeamName) %>%
  mutate(prob_team_b_wins = 1 - prob_team_a_wins) %>%
  select(round, region, seed_slot, team_a_name, team_b_name, winner_name, prob_team_a_wins, prob_team_b_wins)

bracket_out <- file.path(data_dir, "bracket_most_likely_2026_v3.csv")
write_csv(bracket_ml, bracket_out)
cat("\n=== Most-likely bracket (mRchmadness-style) ===\n")
cat("Saved to:", bracket_out, "\n")
cat("Champion:", bracket_ml %>% filter(round == "Final") %>% pull(winner_name), "\n")
print(bracket_ml)
