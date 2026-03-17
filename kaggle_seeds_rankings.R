############################################################
# Kaggle Seeds + Rankings: Predictive power for matchup wins
# 2025 PRE-CONFERENCE: Uses rankings BEFORE RankingDayNum 128 (latest available < 128)
#   to test whether seed + rankings predict tournament outcomes
# Compares: seed vs KenPom vs Sagarin vs Massey vs etc.
#
# FILES IN data_mens/:
#   MTeams, MTeamSpellings, MNCAATourneySeeds, MMasseyOrdinals, MSeasons
#   ADD: MNCAATourneyCompactResults.csv (2025 tournament game outcomes)
#   MSeasons.csv maps W/X/Y/Z -> RegionW/X/Y/Z (East, West, Midwest, South)
#
# SEED FORMAT (W/X/Y/Z = region, 01-16 = seed, a/b = play-in):
#   W01 = Region W, seed 1 (best). MSeasons.csv maps W->"East" etc.
############################################################
#install.packages("pROC")
library(tidyverse)
library(pROC)

data_dir <- "kaggle-march-madness-2026/data_mens"
season <- 2025

############################################################
# 1. Seed format (from data descriptions)
# Seed = RegionLetter + SeedNumber [+ play-in a/b]
#   W, X, Y, Z = regions (Region W/X/Y/Z per MSeasons.csv)
#   01-16 = seed within region (1=best, 16=worst)
#   a/b = play-in variant (W16a, W16b both have numeric seed 16)
# Extract numeric seed: lower = better team
############################################################

seeds <- read_csv(file.path(data_dir, "MNCAATourneySeeds.csv"), show_col_types = FALSE) %>%
  filter(Season == season) %>%
  mutate(
    seed_numeric = as.numeric(substr(Seed, 2, 3)),  # W01 -> 1, W16a -> 16
    region = substr(Seed, 1, 1)
  )

############################################################
# 2. Rankings: PRE-CONFERENCE = latest RankingDayNum BEFORE 128
# Day 128 = Selection Sunday; we use earlier rankings (e.g. day 121)
# SystemName: SAG=Sagarin, MAS=Massey, POM=KenPom, etc.
############################################################

ordinals_raw <- read_csv(file.path(data_dir, "MMasseyOrdinals.csv"), show_col_types = FALSE)

# Use rankings BEFORE day 128 (pre-Selection Sunday): pick latest available day < 128
target_day <- 127  # want strictly before 128
available_days <- ordinals_raw %>% filter(Season == season) %>% pull(RankingDayNum) %>% unique()
days_before_128 <- available_days[available_days < 128]
ranking_day <- if (length(days_before_128) > 0) max(days_before_128) else min(available_days)
cat("Using RankingDayNum:", ranking_day, "(latest available before 128)\n")

ordinals <- ordinals_raw %>%
  filter(Season == season, RankingDayNum == ranking_day) %>%
  select(Season, SystemName, TeamID, OrdinalRank)

# Pivot to one row per team with columns per system
rankings_wide <- ordinals %>%
  pivot_wider(names_from = SystemName, values_from = OrdinalRank, names_prefix = "rank_")

############################################################
# 3. Tournament results (REQUIRED: add this file from Kaggle)
# MNCAATourneyCompactResults.csv has WTeamID, LTeamID per game
############################################################

tourney_results_file <- file.path(data_dir, "MNCAATourneyCompactResults.csv")
if (!file.exists(tourney_results_file)) {
  stop("Add MNCAATourneyCompactResults.csv to data_mens/ - it has the 2025 tournament game outcomes (WTeamID, LTeamID)")
}

tourney <- read_csv(tourney_results_file, show_col_types = FALSE) %>%
  filter(Season == season) %>%
  select(Season, DayNum, WTeamID, WScore, LTeamID, LScore, WLoc, NumOT)

############################################################
# 4. Region names: MSeasons.csv maps W/X/Y/Z to region names
# RegionW, RegionX, RegionY, RegionZ = East, West, Midwest, South, etc.
############################################################

seasons <- read_csv(file.path(data_dir, "MSeasons.csv"), show_col_types = FALSE) %>%
  filter(Season == season)

# Lookup: W -> "East", X -> "West", etc. (varies by year)
region_lookup <- if (nrow(seasons) > 0) {
  c(W = seasons$RegionW[1], X = seasons$RegionX[1], Y = seasons$RegionY[1], Z = seasons$RegionZ[1])
} else {
  c(W = "W", X = "X", Y = "Y", Z = "Z")  # fallback to letter
}

# Add region_name to seeds
seeds <- seeds %>%
  mutate(region_name = region_lookup[region])

############################################################
# 5. Build matchup dataset: one row per game, team-centric
# Each game -> 2 rows (winner perspective, loser perspective)
# Outcome = 1 if team won, 0 if lost
############################################################

# Join seeds to tournament games
tourney_with_ids <- tourney %>%
  mutate(game_id = row_number()) %>%
  left_join(seeds %>% select(TeamID, seed_numeric, region),
            by = c("WTeamID" = "TeamID")) %>%
  rename(WSeed = seed_numeric, WRegion = region) %>%
  left_join(seeds %>% select(TeamID, seed_numeric, region),
            by = c("LTeamID" = "TeamID")) %>%
  rename(LSeed = seed_numeric, LRegion = region)

# Winner rows (team=winner, seed_diff positive = team had better seed)
winner_rows <- tourney_with_ids %>%
  transmute(Season, DayNum, game_id, team_id = WTeamID, opp_id = LTeamID, team_won = 1L,
            seed_numeric = WSeed, opp_seed_numeric = LSeed, seed_diff = LSeed - WSeed,
            region_name = region_lookup[WRegion], opp_region_name = region_lookup[LRegion])

# Loser rows (team=loser, seed_diff negative = team had worse seed)
loser_rows <- tourney_with_ids %>%
  transmute(Season, DayNum, game_id, team_id = LTeamID, opp_id = WTeamID, team_won = 0L,
            seed_numeric = LSeed, opp_seed_numeric = WSeed, seed_diff = WSeed - LSeed,
            region_name = region_lookup[LRegion], opp_region_name = region_lookup[WRegion])

matchups_seeds <- bind_rows(winner_rows, loser_rows)

# Join rankings (use POM/KenPom, SAG, MAS - adjust to available systems)
rank_cols <- intersect(paste0("rank_", c("POM", "SAG", "MAS", "RPI", "ESPN")), names(rankings_wide))
if (length(rank_cols) == 0) rank_cols <- names(rankings_wide)[grepl("^rank_", names(rankings_wide))]

matchups <- matchups_seeds %>%
  left_join(rankings_wide %>% select(TeamID, any_of(rank_cols)), by = c("team_id" = "TeamID")) %>%
  left_join(rankings_wide %>% select(TeamID, any_of(rank_cols)), by = c("opp_id" = "TeamID"),
            suffix = c("", "_opp"))

# Create rank_diff for each system (lower rank = better; team_rank - opp_rank: negative = team better)
for (r in rank_cols) {
  r_opp <- paste0(r, "_opp")
  if (r_opp %in% names(matchups)) {
    matchups[[paste0(r, "_diff")]] <- matchups[[r_opp]] - matchups[[r]]
  }
}

############################################################
# 6. Compare predictive power: seed vs Massey vs KenPom vs etc.
# Tournament games only; which predictor(s) best predict wins?
############################################################

rank_diff_cols <- names(matchups)[grepl("_diff$", names(matchups))]
rank_diff_cols <- rank_diff_cols[rank_diff_cols != "seed_diff"]  # rank diffs only (POM, SAG, MAS, etc.)

# Drop rows with NA in any predictor for fair comparison
matchups_complete <- matchups %>%
  filter(complete.cases(select(., team_won, seed_diff, any_of(rank_diff_cols))))

cat("\nTournament matchups (team-centric):", nrow(matchups_complete), "rows\n")
cat("Available ranking systems:", paste(gsub("rank_|_diff", "", rank_diff_cols), collapse = ", "), "\n\n")

# Compute AUC (pROC preferred; manual fallback if not installed)
get_auc <- function(actual, pred) {
  if (requireNamespace("pROC", quietly = TRUE)) {
    return(as.numeric(pROC::auc(actual, pred)))
  }
  # Manual AUC: Wilcoxon statistic (probability positive ranked above negative)
  n1 <- sum(actual == 1)
  n0 <- sum(actual == 0)
  if (n1 == 0 || n0 == 0) return(NA_real_)
  r <- rank(pred)
  (sum(r[actual == 1]) - n1 * (n1 + 1) / 2) / (n1 * n0)
}

results <- tibble(model = character(), auc = numeric(), aic = numeric())

# 1. Seed only
m <- glm(team_won ~ seed_diff, data = matchups_complete, family = binomial)
pred <- predict(m, type = "response")
results <- results %>% add_row(model = "seed_diff", auc = get_auc(matchups_complete$team_won, pred), aic = m$aic)

# 2. Each ranking system alone (POM=KenPom, SAG=Sagarin, MAS=Massey)
for (r in rank_diff_cols) {
  f <- as.formula(paste("team_won ~", r))
  m <- glm(f, data = matchups_complete, family = binomial)
  pred <- predict(m, type = "response")
  label <- gsub("rank_|_diff", "", r)
  results <- results %>% add_row(model = label, auc = get_auc(matchups_complete$team_won, pred), aic = m$aic)
}

# 3. Seed + each ranking system
for (r in rank_diff_cols) {
  f <- as.formula(paste("team_won ~ seed_diff +", r))
  m <- glm(f, data = matchups_complete, family = binomial)
  pred <- predict(m, type = "response")
  label <- paste0("seed + ", gsub("rank_|_diff", "", r))
  results <- results %>% add_row(model = label, auc = get_auc(matchups_complete$team_won, pred), aic = m$aic)
}

# 4. Seed + all rankings (if we have 2+)
if (length(rank_diff_cols) >= 2) {
  f <- as.formula(paste("team_won ~ seed_diff +", paste(rank_diff_cols, collapse = " + ")))
  m <- glm(f, data = matchups_complete, family = binomial)
  pred <- predict(m, type = "response")
  results <- results %>% add_row(model = "seed + all rankings", auc = get_auc(matchups_complete$team_won, pred), aic = m$aic)
}

# Sort by AUC (best first); use AIC as tiebreaker when AUC is NA
results <- results %>%
  arrange(desc(coalesce(auc, -Inf)), aic)

cat("=== 2025 PRE-CONFERENCE (RankingDayNum", ranking_day, ", before 128) ===\n")
cat("   Using rankings from before Selection Sunday to predict tournament outcomes.\n\n")
print(results)

best <- results %>% filter(!is.na(auc)) %>% slice(1)
if (nrow(best) > 0) {
  cat("\nBest predictor (by AUC):", best$model[1], "\n")
} else {
  cat("\nBest predictor (by AIC, AUC unavailable):", results$model[1], "\n")
}

############################################################
# 7. Team names and CSV export
############################################################

teams <- read_csv(file.path(data_dir, "MTeams.csv"), show_col_types = FALSE)
matchups_display <- matchups %>%
  left_join(teams %>% select(TeamID, TeamName), by = c("team_id" = "TeamID")) %>%
  left_join(teams %>% select(TeamID, TeamName), by = c("opp_id" = "TeamID"), suffix = c("", "_opp"))

# Export to CSV
write_csv(results, "seeds_rankings_model_results.csv")
write_csv(matchups_display, "seeds_rankings_matchups.csv")
cat("\nExported: seeds_rankings_model_results.csv, seeds_rankings_matchups.csv\n")

glimpse(matchups_display)
