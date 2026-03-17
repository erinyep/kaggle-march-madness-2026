############################################################
# Kaggle Seed + Rankings model utilities
# Used by kaggle_seeds_rankings.R, compare_seeds_rankings_vs_game_stats_2025.R
# NOT integrated into bracket.R (2025 data kept separate for validation)
############################################################

library(dplyr)
library(tidyr)
library(readr)

load_kaggle_seed_rankings_model <- function(season, data_dir = "data_mens", target_ranking_day = 128) {
  if (!dir.exists(data_dir)) return(NULL)

  # Seeds
  seeds_file <- file.path(data_dir, "MNCAATourneySeeds.csv")
  if (!file.exists(seeds_file)) return(NULL)
  seeds <- read_csv(seeds_file, show_col_types = FALSE) %>%
    filter(Season == season) %>%
    mutate(seed_numeric = as.numeric(substr(Seed, 2, 3)))

  # Rankings (day 128 or closest)
  ordinals_file <- file.path(data_dir, "MMasseyOrdinals.csv")
  if (!file.exists(ordinals_file)) return(NULL)
  ordinals_raw <- read_csv(ordinals_file, show_col_types = FALSE)
  available_days <- ordinals_raw %>% filter(Season == season) %>% pull(RankingDayNum) %>% unique()
  if (length(available_days) == 0) return(NULL)
  ranking_day <- available_days[which.min(abs(available_days - target_ranking_day))]
  ordinals <- ordinals_raw %>%
    filter(Season == season, RankingDayNum == ranking_day) %>%
    select(SystemName, TeamID, OrdinalRank)
  rankings_wide <- ordinals %>%
    pivot_wider(names_from = SystemName, values_from = OrdinalRank, names_prefix = "rank_")

  # Team spellings for name lookup
  spellings_file <- file.path(data_dir, "MTeamSpellings.csv")
  spellings <- if (file.exists(spellings_file)) {
    read_csv(spellings_file, show_col_types = FALSE) %>% mutate(TeamNameSpelling = tolower(TeamNameSpelling))
  } else NULL

  teams_file <- file.path(data_dir, "MTeams.csv")
  teams <- if (file.exists(teams_file)) read_csv(teams_file, show_col_types = FALSE) else NULL

  # Build team-level features (seed + rankings)
  team_features <- seeds %>%
    select(TeamID, seed_numeric) %>%
    left_join(rankings_wide, by = "TeamID")

  rank_cols <- names(team_features)[grepl("^rank_", names(team_features))]
  if (length(rank_cols) < 2) return(NULL)  # need at least 2 for "all rankings"

  list(
    season = season,
    ranking_day = ranking_day,
    seeds = seeds,
    rankings_wide = rankings_wide,
    team_features = team_features,
    rank_cols = rank_cols,
    spellings = spellings,
    teams = teams,
    model = NULL  # fit when we have tournament data
  )
}

# Build tournament matchups from MNCAATourneyCompactResults (for model fitting)
build_tournament_matchups <- function(kaggle_data, data_dir = "data_mens") {
  tourney_file <- file.path(data_dir, "MNCAATourneyCompactResults.csv")
  if (!file.exists(tourney_file)) return(NULL)
  tourney <- read_csv(tourney_file, show_col_types = FALSE) %>%
    filter(Season == kaggle_data$season) %>%
    mutate(game_id = row_number())
  seeds <- kaggle_data$seeds %>% select(TeamID, seed_numeric)
  rankings <- kaggle_data$rankings_wide
  rank_cols <- kaggle_data$rank_cols
  # Winner rows
  winner_rows <- tourney %>%
    left_join(seeds, by = c("WTeamID" = "TeamID")) %>% rename(WSeed = seed_numeric) %>%
    left_join(seeds, by = c("LTeamID" = "TeamID")) %>% rename(LSeed = seed_numeric) %>%
    transmute(game_id, team_id = WTeamID, opp_id = LTeamID, team_won = 1L,
              seed_diff = LSeed - WSeed)
  loser_rows <- tourney %>%
    left_join(seeds, by = c("WTeamID" = "TeamID")) %>% rename(WSeed = seed_numeric) %>%
    left_join(seeds, by = c("LTeamID" = "TeamID")) %>% rename(LSeed = seed_numeric) %>%
    transmute(game_id, team_id = LTeamID, opp_id = WTeamID, team_won = 0L,
              seed_diff = WSeed - LSeed)
  matchups <- bind_rows(winner_rows, loser_rows) %>%
    left_join(rankings %>% select(TeamID, any_of(rank_cols)), by = c("team_id" = "TeamID")) %>%
    left_join(rankings %>% select(TeamID, any_of(rank_cols)), by = c("opp_id" = "TeamID"), suffix = c("", "_opp"))
  for (r in rank_cols) {
    r_opp <- paste0(r, "_opp")
    if (r_opp %in% names(matchups)) matchups[[paste0(r, "_diff")]] <- matchups[[r_opp]] - matchups[[r]]
  }
  matchups
}

# Fit seed+all rankings model on tournament matchups (needs matchups with team_won, seed_diff, rank_*_diff)
fit_kaggle_model <- function(kaggle_data, matchups_complete) {
  rank_diff_cols <- names(matchups_complete)[grepl("rank_.*_diff$", names(matchups_complete))]
  if (length(rank_diff_cols) < 2) return(kaggle_data)
  f <- as.formula(paste("team_won ~ seed_diff +", paste(rank_diff_cols, collapse = " + ")))
  kaggle_data$model <- glm(f, data = matchups_complete, family = binomial)
  kaggle_data$rank_diff_cols <- rank_diff_cols
  kaggle_data
}

# Map team name (various formats) to Kaggle TeamID
# Try multiple name variants (e.g. "Duke", "Blue Devils", "Duke Blue Devils")
lookup_kaggle_team_id <- function(names, kaggle_data) {
  if (is.null(kaggle_data$spellings)) return(NA)
  for (name in unique(trimws(as.character(names)))) {
    if (is.na(name) || nchar(name) < 2) next
    name <- tolower(name)
    x_esc <- gsub("([.\\\\+*?\\[\\]^$(){}-])", "\\\\\\1", name)
    pat <- paste0("\\b", x_esc, "\\b")
    idx <- which(grepl(pat, kaggle_data$spellings$TeamNameSpelling))[1]
    if (!is.na(idx)) return(kaggle_data$spellings$TeamID[idx])
  }
  NA
}

# Initialize Kaggle predictor: train on train_season tournament, use pred_season features for predictions
# Returns list with model, team_features, spellings, lookup; or NULL if data unavailable
init_kaggle_predictor <- function(train_season = 2025, pred_season = 2026, data_dir = "data_mens") {
  kd <- load_kaggle_seed_rankings_model(train_season, data_dir)
  if (is.null(kd)) return(NULL)
  matchups <- build_tournament_matchups(kd, data_dir)
  if (is.null(matchups)) return(NULL)
  matchups_complete <- matchups %>%
    filter(complete.cases(select(., team_won, seed_diff, any_of(names(matchups)[grepl("_diff$", names(matchups))]))))
  if (nrow(matchups_complete) < 10) return(NULL)
  kd <- fit_kaggle_model(kd, matchups_complete)
  if (is.null(kd$model)) return(NULL)
  # Load prediction-season features (2026 seeds/rankings when available)
  kd_pred <- if (pred_season != train_season) load_kaggle_seed_rankings_model(pred_season, data_dir) else kd
  team_features <- if (!is.null(kd_pred)) kd_pred$team_features else kd$team_features
  list(
    model = kd$model,
    rank_diff_cols = kd$rank_diff_cols,
    rank_cols = kd$rank_cols,
    team_features = team_features,
    spellings = kd$spellings,
    train_season = train_season,
    pred_season = pred_season
  )
}

# Predict P(team_a wins) using seed + rankings model
# kaggle_data from init_kaggle_predictor or load_kaggle_seed_rankings_model + fit_kaggle_model
predict_matchup_kaggle <- function(kaggle_id_a, kaggle_id_b, kaggle_data) {
  if (is.null(kaggle_data$model) || is.null(kaggle_data$team_features)) return(NA)
  feats_a <- kaggle_data$team_features %>% filter(TeamID == kaggle_id_a) %>% slice(1)
  feats_b <- kaggle_data$team_features %>% filter(TeamID == kaggle_id_b) %>% slice(1)
  if (nrow(feats_a) == 0 || nrow(feats_b) == 0) return(NA)
  seed_diff <- feats_b$seed_numeric - feats_a$seed_numeric
  new_data <- data.frame(seed_diff = seed_diff)
  rank_cols <- kaggle_data$rank_cols
  rank_diff_cols <- if (!is.null(kaggle_data$rank_diff_cols)) kaggle_data$rank_diff_cols else paste0(rank_cols, "_diff")
  for (r in rank_cols) {
    diff_col <- paste0(r, "_diff")
    if (!diff_col %in% rank_diff_cols) next
    va <- if (r %in% names(feats_a)) coalesce(feats_a[[r]], 0) else 0
    vb <- if (r %in% names(feats_b)) coalesce(feats_b[[r]], 0) else 0
    new_data[[diff_col]] <- vb - va
  }
  pred <- predict(kaggle_data$model, newdata = new_data, type = "response")
  as.numeric(pred)
}
