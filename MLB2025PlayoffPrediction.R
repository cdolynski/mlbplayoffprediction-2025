# Installs (comment out if done)
# install.packages(c("tidyverse", "dplyr", "relaimpo", "parallel"))

library(dplyr)
library(tidyverse)
library(relaimpo)
library(parallel)  # For optional speedup

# Set working directory
setwd("~/Desktop/Kin Folders/Masters of Sport Science/KIN8245/R Studio Codes")

# Load data (add Boston Red Sox to CSVs if missing!)
mlb_teams_batting <- read_csv("mlb_batting_Sept29.csv")
mlb_teams_pitching <- read_csv("mlb_pitching_Sept29.csv")
mlb_teams_fielding <- read_csv("mlb_fielding_Sept29.csv")

# Updated playoff teams in seed order (AL1-6, NL1-6) as of Sep 29, 2025
playoff_teams <- c(
  # AL
  "Toronto Blue Jays", "Seattle Mariners", "Cleveland Guardians", "New York Yankees", 
  "Boston Red Sox", "Detroit Tigers",
  # NL
  "Milwaukee Brewers", "Philadelphia Phillies", "Los Angeles Dodgers", "Chicago Cubs", 
  "San Diego Padres", "Cincinnati Reds"
)

# Filter and select batting stats, plus ISO and K/BB
batting_stats_filtered <- mlb_teams_batting %>%
  filter(Tm %in% playoff_teams) %>%
  mutate(
    ISO = SLG - BA,
    K_BB = SO / BB,
    ORPG = R / G, 
    wOBA = ((0.69*BB) + (0.72*HBP) + (0.89*(H - `2B` - `3B` - HR)) + 
              (1.27*`2B`) + (1.62*`3B`) + (2.10*HR)) /
      (AB + BB - IBB + SF + HBP)
  ) %>%
  dplyr::select(Tm, G, PA, AB, R, ORPG, H, `2B`, `3B`, HR, RBI, SB, CS, BB, SO, BA, OBP, SLG, OPS, ISO, K_BB, wOBA)

#Filter and select pitching stats, added runs against per game
pitching_stats_filtered <- mlb_teams_pitching %>%
  filter(Tm %in% playoff_teams) %>%
  mutate(
    FIP_ERA_diff = FIP - ERA,
    RA_per_G = R / G
  ) %>%
  dplyr::select(Tm, W, L, ERA, WHIP, SO, BB, H, HR9, FIP, FIP_ERA_diff, IP, SV, RA_per_G)

#Filter for fielding stats, have to rename Fld% first

mlb_teams_fielding <- mlb_teams_fielding %>%
  rename(FldPct = 'Fld%')

fielding_stats_filtered <- mlb_teams_fielding %>%
  filter(Tm %in% playoff_teams) %>%
  dplyr::select(Tm, DefEff, FldPct, Ch, Rdrs)

#Combine all stats into 'team_stats' using left_join function

team_stats <- batting_stats_filtered %>%
  left_join(pitching_stats_filtered, by = "Tm") %>%
  left_join(fielding_stats_filtered, by = "Tm") %>%
  rename(SO_p = SO.y, HRnine = HR9)

# Warn if teams missing data
missing_teams <- setdiff(playoff_teams, team_stats$Tm)
if (length(missing_teams) > 0) {
  warning(paste("Missing data for:", paste(missing_teams, collapse = ", "), ". Add to CSVs!"))
}

print(team_stats)

#Created dataset for the boys
write_csv(team_stats, "playoff_teams_2025_stats.csv")

# Regressions

#Offensive Regression
batstats <- lm(W ~ OPS + K_BB + ORPG + HR + OPS * ORPG * K_BB, data = team_stats)
summary(batstats)
#92% Multiple R squared, 78% adjusted R^2

batstats_simple <- lm(W ~ ORPG + K_BB + OPS + HR, data = team_stats) 
summary(batstats_simple)
calc.relimp(batstats_simple, type = "lmg", rela = TRUE)

#Defensive Regression (Pitching + Fielding)
def_stats <- lm(W ~ RA_per_G + ERA + WHIP + SO_p + HRnine + DefEff + Rdrs + FldPct, data = team_stats)
summary(def_stats)
#78% multiple R^2,19% adjusted R^2

calc.relimp(def_stats, type = "lmg", rela = TRUE)

# Used the team stats to understands overall strength of team (using predicted W offense and defense)
team_stats <- team_stats %>%
  mutate(
    pred_W_off = predict(batstats, newdata = .),
    pred_W_def = predict(def_stats, newdata = .),
    strength = (pred_W_off + pred_W_def) / 2
  )

#Combined Model to understand variance of combined predictability
combined_model <- lm(W ~ pred_W_off + pred_W_def, data = team_stats)
summary(combined_model)
#Multiple r^2 = 95%, Adjusted r^2 = 94%

# Print strengths
team_stats %>% 
  dplyr::select(Tm, pred_W_off, pred_W_def, strength) %>% 
  arrange(desc(strength))
## A tibble: 12 × 4
#Tm                    pred_W_off     pred_W_def  strength
#<chr>                      <dbl>      <dbl>    <dbl>
#1 Milwaukee Brewers           96.5       97.8      97.2
#2 Philadelphia Phillies       96.4       96.2      96.3
#3 New York Yankees            93.9       93.5      93.7
#4 Los Angeles Dodgers         93.7       92.9      93.3
#5 Toronto Blue Jays           93.2       92.3      92.8
#6 Chicago Cubs                92.6       90.5      91.5
#7 Seattle Mariners            89.5       88.7      89.1
#8 San Diego Padres            89.7       88.4      89.0
#9 Cleveland Guardians         87.6       89.7      88.7
#10 Boston Red Sox             89.5       86.7      88.1
#11 Detroit Tigers             85.2       90.0      87.6
#12 Cincinnati Reds            85.2       86.3      85.8


# simulate_series function
#includes home advantage and 3,5,5,7 format
#10,000 sims to generate statistical context
simulate_playoff_series <- function(team1, team2, team_stats,
                                    wins_needed = 4, max_games = 7,
                                    home_advantage = 0.04, n_sims = 10000) {
  # Extract team strengths
  s1 <- team_stats %>% filter(Tm == team1) %>% pull(strength)
  s2 <- team_stats %>% filter(Tm == team2) %>% pull(strength)
  
  # Define home game structure
  if (max_games == 3) { home_games <- c(1, 2, 3) }
  else if (max_games == 5) { home_games <- c(1, 2, 5) }
  else if (max_games == 7) { home_games <- c(1, 2, 6, 7) }
  else { stop("Unsupported max_games; use 3, 5, or 7") }
  
  # Storage for results
  results <- replicate(n_sims, {
    team1_wins_local <- 0
    team2_wins_local <- 0
    
    for (i in 1:max_games) {
      prob_team1 <- s1 / (s1 + s2)
      if (i %in% home_games) prob_team1 <- prob_team1 + home_advantage
      else prob_team1 <- prob_team1 - home_advantage
      prob_team1 <- min(max(prob_team1, 0.01), 0.99)
      
      game_result <- rbinom(1, 1, prob_team1)
      if (game_result == 1) team1_wins_local <- team1_wins_local + 1
      else team2_wins_local <- team2_wins_local + 1
      
      # Stop the series if a team has reached the required wins
      if (team1_wins_local >= wins_needed || team2_wins_local >= wins_needed) break
    }
    
    c(team1_wins = team1_wins_local,
      team2_wins = team2_wins_local,
      team1_wins_series = as.integer(team1_wins_local >= wins_needed))
  }, simplify = TRUE)
  
  # Convert to dataframe
  results_df <- as.data.frame(t(results))
  
  # Calculate probabilities
  prob_team1 <- mean(results_df$team1_wins_series)
  prob_team2 <- 1 - prob_team1
  
  # Most likely series score (valid)
  series_table <- table(paste(results_df$team1_wins, results_df$team2_wins, sep="-"))
  most_likely_series <- names(series_table[which.max(series_table)])
  
  # Predicted winner
  predicted_winner <- ifelse(prob_team1 > prob_team2, team1, team2)
  
  return(list(
    matchup = paste(team1, "vs", team2),
    predicted_winner = predicted_winner,
    prob_team1_win_series = prob_team1,
    prob_team2_win_series = prob_team2,
    predicted_series_score = most_likely_series
  ))
}


#Using this call function- 
set.seed(42)
simulate_playoff_series("Milwaukee Brewers","Toronto Blue Jays", team_stats,
                        wins_needed = 5, max_games = 7, n_sims = 10000)

#$matchup
#[1] "Milwaukee Brewers vs Toronto Blue Jays"

#$predicted_winner
#[1] "Toronto Blue Jays"

#$prob_team1_win_series
#[1] 0.2577

#$prob_team2_win_series
#[1] 0.7423

#$predicted_series_score
#[1] "4-3"



