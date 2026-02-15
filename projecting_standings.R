library(tidyverse)
library(janitor)
library(RJSONIO)
library(jsonlite)

# code below is to scrape site
# change season_id in url variable as necessary
# url is pulled from network tab using browser
url <- "https://lscluster.hockeytech.com/feed/?feed=modulekit&view=schedule&key=2976319eb44abe94&fmt=json&client_code=ohl&lang=en&season_id=83&team_id=&league_code=&fmt=json"

# get json
pull <- jsonlite::fromJSON(url, simplifyDataFrame = TRUE)

# all games dataframe
allGames_df <- tibble(
  game_id = as.numeric(pull[["SiteKit"]][["Schedule"]][["game_id"]]),
  season = as.numeric(pull[["SiteKit"]][["Parameters"]][["season_id"]]),
  date_played = as.Date(pull[["SiteKit"]][["Schedule"]][["date_played"]]),
  home_team_id = as.numeric(pull[["SiteKit"]][["Schedule"]][["home_team"]]),
  visiting_team_id = as.numeric(pull[["SiteKit"]][["Schedule"]][["visiting_team"]]),
  home_score = as.numeric(pull[["SiteKit"]][["Schedule"]][["home_goal_count"]]),
  home = pull[["SiteKit"]][["Schedule"]][["home_team_code"]],
  away_score = as.numeric(pull[["SiteKit"]][["Schedule"]][["visiting_goal_count"]]),
  away = pull[["SiteKit"]][["Schedule"]][["visiting_team_code"]],
  game_status = pull[["SiteKit"]][["Schedule"]][["game_status"]],
  attendance = as.numeric(pull[["SiteKit"]][["Schedule"]][["attendance"]]),
  started = as.numeric(pull[["SiteKit"]][["Schedule"]][["started"]])
)

allGames_25_df <- allGames_df


# ============================================================================
# OHL SEASON PREDICTOR
# ============================================================================

# 1. CALCULATE CURRENT STANDINGS
# ============================================================================
calculate_standings <- function(games_df) {
  
  # Process completed games only
  completed_games <- games_df %>%
    filter(started == 1, game_status != "Postponed")
  
  # Home team results
  home_results <- completed_games %>%
    mutate(
      team = home,
      gp = 1,
      wins = case_when(
        home_score > away_score ~ 1,
        TRUE ~ 0
      ),
      losses = case_when(
        home_score < away_score & game_status == "Final" ~ 1,
        TRUE ~ 0
      ),
      otl = case_when(
        home_score < away_score & game_status == "Final OT" ~ 1,
        TRUE ~ 0
      ),
      sol = case_when(
        home_score < away_score & game_status == "Final SO" ~ 1,
        TRUE ~ 0
      ),
      points = case_when(
        home_score > away_score ~ 2,
        home_score < away_score & game_status %in% c("Final OT", "Final SO") ~ 1,
        TRUE ~ 0
      ),
      gf = home_score,
      ga = away_score
    ) %>%
    select(team, gp, wins, losses, otl, sol, points, gf, ga)
  
  # Away team results
  away_results <- completed_games %>%
    mutate(
      team = away,
      gp = 1,
      wins = case_when(
        away_score > home_score ~ 1,
        TRUE ~ 0
      ),
      losses = case_when(
        away_score < home_score & game_status == "Final" ~ 1,
        TRUE ~ 0
      ),
      otl = case_when(
        away_score < home_score & game_status == "Final OT" ~ 1,
        TRUE ~ 0
      ),
      sol = case_when(
        away_score < home_score & game_status == "Final SO" ~ 1,
        TRUE ~ 0
      ),
      points = case_when(
        away_score > home_score ~ 2,
        away_score < home_score & game_status %in% c("Final OT", "Final SO") ~ 1,
        TRUE ~ 0
      ),
      gf = away_score,
      ga = home_score
    ) %>%
    select(team, gp, wins, losses, otl, sol, points, gf, ga)
  
  # Combine and aggregate
  standings <- bind_rows(home_results, away_results) %>%
    group_by(team) %>%
    summarise(
      gp = sum(gp),
      wins = sum(wins),
      losses = sum(losses),
      otl = sum(otl),
      sol = sum(sol),
      points = sum(points),
      gf = sum(gf),
      ga = sum(ga),
      .groups = "drop"
    ) %>%
    mutate(
      diff = gf - ga,
      points_pct = points / (gp * 2)  # Points percentage (points / possible points)
    ) %>%
    arrange(desc(points), desc(wins), desc(diff))
  
  return(standings)
}


# 2. CALCULATE HOME/AWAY PERFORMANCE
# ============================================================================
calculate_home_away_performance <- function(games_df) {
  
  completed_games <- games_df %>%
    filter(started == 1, game_status != "Postponed")
  
  # Home performance
  home_perf <- completed_games %>%
    group_by(team = home) %>%
    summarise(
      home_gp = n(),
      home_wins = sum(home_score > away_score),
      home_win_pct = home_wins / home_gp,
      home_goals_for = mean(home_score),
      home_goals_against = mean(away_score),
      .groups = "drop"
    )
  
  # Away performance
  away_perf <- completed_games %>%
    group_by(team = away) %>%
    summarise(
      away_gp = n(),
      away_wins = sum(away_score > home_score),
      away_win_pct = away_wins / away_gp,
      away_goals_for = mean(away_score),
      away_goals_against = mean(home_score),
      .groups = "drop"
    )
  
  # Combine
  performance <- full_join(home_perf, away_perf, by = "team") %>%
    replace_na(list(
      home_gp = 0, home_wins = 0, home_win_pct = 0,
      away_gp = 0, away_wins = 0, away_win_pct = 0,
      home_goals_for = 0, home_goals_against = 0,
      away_goals_for = 0, away_goals_against = 0
    ))
  
  return(performance)
}


# 3. BUILD ELO RATING SYSTEM
# ============================================================================
calculate_elo_ratings <- function(games_df, k_factor = 20, home_advantage = 50) {
  
  completed_games <- games_df %>%
    filter(started == 1, game_status != "Postponed") %>%
    arrange(date_played, game_id)
  
  # Get all teams
  all_teams <- unique(c(completed_games$home, completed_games$away))
  
  # Initialize Elo ratings (start at 1500)
  elo_ratings <- setNames(rep(1500, length(all_teams)), all_teams)
  
  # Track rating history
  elo_history <- list()
  
  for (i in 1:nrow(completed_games)) {
    game <- completed_games[i, ]
    
    home_team <- game$home
    away_team <- game$away
    
    # Get current ratings
    home_elo <- elo_ratings[home_team]
    away_elo <- elo_ratings[away_team]
    
    # Expected score (with home advantage)
    expected_home <- 1 / (1 + 10^((away_elo - (home_elo + home_advantage)) / 400))
    
    # Actual score
    if (game$home_score > game$away_score) {
      actual_home <- 1
    } else if (game$home_score < game$away_score) {
      actual_home <- 0
    } else {
      actual_home <- 0.5
    }
    
    # Update ratings
    elo_ratings[home_team] <- home_elo + k_factor * (actual_home - expected_home)
    elo_ratings[away_team] <- away_elo + k_factor * ((1 - actual_home) - (1 - expected_home))
    
    # Store history
    elo_history[[i]] <- tibble(
      game_id = game$game_id,
      date = game$date_played,
      home = home_team,
      away = away_team,
      home_elo = elo_ratings[home_team],
      away_elo = elo_ratings[away_team]
    )
  }
  
  # Convert to tibble
  elo_df <- tibble(
    team = names(elo_ratings),
    elo_rating = as.numeric(elo_ratings)
  ) %>%
    arrange(desc(elo_rating))
  
  return(list(ratings = elo_df, history = bind_rows(elo_history)))
}


# 4. PREDICT GAME OUTCOME USING ELO
# ============================================================================
predict_game_elo <- function(home_team, away_team, elo_ratings, home_advantage = 50) {
  
  home_elo <- elo_ratings$elo_rating[elo_ratings$team == home_team]
  away_elo <- elo_ratings$elo_rating[elo_ratings$team == away_team]
  
  if (length(home_elo) == 0) home_elo <- 1500
  if (length(away_elo) == 0) away_elo <- 1500
  
  # Probability home team wins
  prob_home_win <- 1 / (1 + 10^((away_elo - (home_elo + home_advantage)) / 400))
  
  return(prob_home_win)
}


# 5. SIMULATE REMAINING SEASON (MONTE CARLO)
# ============================================================================
simulate_season <- function(games_df, elo_ratings, n_simulations = 10000) {
  
  # Get current standings
  current_standings <- calculate_standings(games_df)
  
  # Get remaining games
  remaining_games <- games_df %>%
    filter(started == 0, game_status != "Postponed")
  
  if (nrow(remaining_games) == 0) {
    message("No remaining games to simulate")
    return(current_standings)
  }
  
  # Storage for simulations
  all_simulations <- vector("list", n_simulations)
  
  for (sim in 1:n_simulations) {
    
    # Start with current points
    sim_points <- current_standings %>%
      select(team, points)
    
    # Simulate each remaining game
    for (i in 1:nrow(remaining_games)) {
      game <- remaining_games[i, ]
      
      # Get win probability
      prob_home_win <- predict_game_elo(
        game$home, 
        game$away, 
        elo_ratings
      )
      
      # Simulate outcome
      rand <- runif(1)
      
      if (rand < prob_home_win) {
        # Home win
        sim_points$points[sim_points$team == game$home] <- 
          sim_points$points[sim_points$team == game$home] + 2
      } else if (rand < prob_home_win + (1 - prob_home_win) * 0.15) {
        # Home OT/SO loss (15% of away wins go to OT/SO)
        sim_points$points[sim_points$team == game$home] <- 
          sim_points$points[sim_points$team == game$home] + 1
        sim_points$points[sim_points$team == game$away] <- 
          sim_points$points[sim_points$team == game$away] + 2
      } else {
        # Away win in regulation
        sim_points$points[sim_points$team == game$away] <- 
          sim_points$points[sim_points$team == game$away] + 2
      }
    }
    
    all_simulations[[sim]] <- sim_points
  }
  
  # Aggregate simulation results
  simulation_summary <- bind_rows(all_simulations, .id = "sim") %>%
    group_by(team) %>%
    summarise(
      projected_points_mean = mean(points),
      projected_points_median = median(points),
      projected_points_sd = sd(points),
      projected_points_min = min(points),
      projected_points_max = max(points),
      .groups = "drop"
    ) %>%
    arrange(desc(projected_points_mean))
  
  # Merge with current standings
  final_projection <- current_standings %>%
    left_join(simulation_summary, by = "team") %>%
    mutate(
      games_remaining = 68 - gp,
      projected_total_gp = 68
    ) %>%
    arrange(desc(projected_points_mean))
  
  return(final_projection)
}


# 6. MAIN EXECUTION FUNCTION
# ============================================================================
run_ohl_prediction <- function(allGames_df, n_simulations = 10000) {
  
  cat("=== OHL SEASON PREDICTOR ===\n\n")
  
  # Current standings
  cat("1. Calculating current standings...\n")
  standings <- calculate_standings(allGames_df)
  print(standings)
  
  cat("\n2. Calculating home/away performance...\n")
  performance <- calculate_home_away_performance(allGames_df)
  print(performance)
  
  cat("\n3. Building Elo ratings...\n")
  elo_results <- calculate_elo_ratings(allGames_df)
  print(elo_results$ratings)
  
  cat("\n4. Running Monte Carlo simulation (", n_simulations, " iterations)...\n", sep = "")
  projections <- simulate_season(allGames_df, elo_results$ratings, n_simulations)
  
  cat("\n=== FINAL PROJECTED STANDINGS ===\n")
  print(projections)
  
  return(list(
    standings = standings,
    performance = performance,
    elo_ratings = elo_results$ratings,
    elo_history = elo_results$history,
    projections = projections
  ))
}

# USAGE:
results <- run_ohl_prediction(allGames_df, n_simulations = 10000)
final_projections <- results$projections %>% 
  select(team:points_pct, projected_points_median, projected_points_min, projected_points_max) %>% 
  rename(pct = 'points_pct',
         pts_proj = 'projected_points_median',
         pts_proj_min = 'projected_points_min',
         pts_proj_max = 'projected_points_max')

write_csv(final_projections, file = "projected_finish_feb15.csv")
# 
# # Access components:
# results$standings          # Current standings
# results$performance        # Home/away splits
# results$elo_ratings        # Current Elo ratings
# results$projections        # Final season projections


# backtest
# 7. BACKTEST FUNCTION
# ============================================================================
backtest_predictions <- function(historical_games_df, cutoff_date, n_simulations = 10000) {
  
  cat("=== BACKTESTING OHL PREDICTIONS ===\n")
  cat("Cutoff Date:", as.character(cutoff_date), "\n\n")
  
  # Split data at cutoff date
  games_before_cutoff <- historical_games_df %>%
    mutate(
      # Treat games after cutoff as "not started" for prediction purposes
      started = ifelse(date_played < cutoff_date & started == 1, 1, 0)
    )
  
  # Run predictions using only games before cutoff
  cat("Running predictions based on games before", as.character(cutoff_date), "...\n\n")
  predictions <- run_ohl_prediction(games_before_cutoff, n_simulations)
  
  # Get actual final results using ALL games
  cat("\n=== ACTUAL FINAL STANDINGS ===\n")
  actual_final <- calculate_standings(historical_games_df)
  print(actual_final)
  
  # Compare predictions to actual
  cat("\n=== PREDICTION ACCURACY ===\n")
  comparison <- predictions$projections %>%
    select(team, current_points = points, projected_points_mean, 
           projected_points_min, projected_points_max) %>%
    left_join(
      actual_final %>% select(team, actual_final_points = points),
      by = "team"
    ) %>%
    mutate(
      points_difference = actual_final_points - projected_points_mean,
      within_range = actual_final_points >= projected_points_min & 
        actual_final_points <= projected_points_max,
      abs_error = abs(points_difference)
    ) %>%
    arrange(desc(actual_final_points))
  
  print(comparison)
  
  cat("\n=== SUMMARY STATISTICS ===\n")
  cat("Mean Absolute Error:", round(mean(comparison$abs_error, na.rm = TRUE), 2), "points\n")
  cat("Predictions within simulated range:", 
      sum(comparison$within_range, na.rm = TRUE), "/", nrow(comparison), "\n")
  cat("RMSE:", round(sqrt(mean(comparison$points_difference^2, na.rm = TRUE)), 2), "points\n")
  
  return(list(
    predictions = predictions,
    actual_final = actual_final,
    comparison = comparison
  ))
}

# USAGE:
# results <- run_ohl_prediction(allGames_df, n_simulations = 10000)
# 
# # Access components:
# results$standings          # Current standings
# results$performance        # Home/away splits
# results$elo_ratings        # Current Elo ratings
# results$projections        # Final season projections

# BACKTEST USAGE:
backtest_results <- backtest_predictions(allGames_25_df,
                                         cutoff_date = as.Date("2025-02-01"),
                                         n_simulations = 10000)

# # Access components:
# backtest_results$predictions    # What the model predicted
# backtest_results$actual_final   # What actually happened
backtest <- backtest_results$comparison     # Side-by-side comparison with error metrics
