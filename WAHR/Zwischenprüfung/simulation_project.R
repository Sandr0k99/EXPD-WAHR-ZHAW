# Fussball Saison-Simulation: Schweizer Super League (echte Daten, Saisonende 2023/24, mit Marktwert & Alter)

# Teams und deren statistische Werte (38 Spiele)
teams <- c("Young Boys", "Lugano", "Servette", "Zürich", "St. Gallen", "Winterthur", 
           "Luzern", "Basel", "Yverdon-Sport", "Lausanne-Sport", "Grasshoppers", "Stade-Lausanne")

avg_goals_scored <- c(2.00, 1.76, 1.55, 1.39, 1.58, 1.58, 1.24, 1.18, 1.32, 1.26, 1.08, 1.05)
avg_goals_conceded <- c(0.89, 1.34, 1.13, 1.08, 1.34, 1.87, 1.39, 1.37, 1.87, 1.39, 1.29, 2.03)
avg_age <- c(24.8, 24.5, 25.6, 25.0, 24.9, 26.3, 24.7, 23.2, 25.6, 25.3, 23.7, 25.6)
market_value <- c(2.35, 1.24, 0.842, 0.662, 0.899, 0.554, 0.869, 1.93, 0.538, 1.07, 0.536, 0.534)

# Normieren auf Mittelwert = 1
market_factors <- market_value / mean(market_value)
age_factors <- avg_age / mean(avg_age)

team_stats <- data.frame(Team = teams, GF = avg_goals_scored, GA = avg_goals_conceded,
                         MarketFactor = market_factors, AgeFactor = age_factors)

# Basis-Verletzungswahrscheinlichkeit
injury_probability_base <- 0.05
injury_penalty <- 0.9

# Funktion: Simuliere ob ein Team eine Verletzung hat (altersabhängig)
simulate_injury_status <- function(prob_base, age_factor) {
  ifelse(runif(1) < (prob_base * age_factor), injury_penalty, 1)
}

# Funktion: Simuliere ein Spiel mit Marktwert, Heimvorteil und Verletzungen
simulate_match_with_injuries <- function(home_team, away_team, team_stats) {
  injury_factors <- sapply(teams, function(team) simulate_injury_status(injury_probability_base, team_stats$AgeFactor[team_stats$Team == team]))
  injury_factors <- setNames(injury_factors, teams)
  
  base_lambda_home <- team_stats$GF[team_stats$Team == home_team] * 1.1 # Heimvorteil
  base_lambda_away <- team_stats$GF[team_stats$Team == away_team]
  
  lambda_home <- base_lambda_home * injury_factors[home_team] * team_stats$MarketFactor[team_stats$Team == home_team]
  lambda_away <- base_lambda_away * injury_factors[away_team] * team_stats$MarketFactor[team_stats$Team == away_team]
  
  goals_home <- rpois(1, lambda_home)
  goals_away <- rpois(1, lambda_away)
  
  result <- ifelse(goals_home > goals_away, "Home Win",
                   ifelse(goals_home < goals_away, "Away Win", "Draw"))
  
  return(data.frame(Home = home_team, Away = away_team, Goals_Home = goals_home, Goals_Away = goals_away, Result = result))
}

# Funktion: Simuliere eine Saison
simulate_season <- function(team_stats, n_simulations = 1000) {
  teams <- team_stats$Team
  n_teams <- length(teams)
  standings <- matrix(0, nrow = n_simulations, ncol = n_teams)
  colnames(standings) <- teams
  
  for (i in 1:n_simulations) {
    points <- setNames(rep(0, n_teams), teams)
    
    for (home in teams) {
      for (away in teams) {
        if (home != away) {
          match <- simulate_match_with_injuries(home, away, team_stats)
          
          if (match$Result == "Home Win") {
            points[home] <- points[home] + 3
          } else if (match$Result == "Away Win") {
            points[away] <- points[away] + 3
          } else {
            points[home] <- points[home] + 1
            points[away] <- points[away] + 1
          }
        }
      }
    }
    standings[i, ] <- points
  }
  return(standings)
}

# Simulation starten
set.seed(42)
standings <- simulate_season(team_stats, n_simulations = 1000)

# Analyse: Meisterwahrscheinlichkeiten
champions <- apply(standings, 1, function(x) names(which.max(x)))
champion_counts <- table(champions)
champion_probabilities <- prop.table(champion_counts)

print(champion_probabilities)

# Visualisierung
barplot(champion_probabilities, main = "Meisterwahrscheinlichkeiten Schweizer Super League", las = 2, col = "skyblue")
