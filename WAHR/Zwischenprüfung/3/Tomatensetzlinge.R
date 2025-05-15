set.seed(123) # Für Reproduzierbarkeit

n_sim <- 100000
n_plants <- 19

# Weibull-Parameter (angepasst an die R-Notation)
lambda <- 1 / 6.6
beta <- 7.5

# Simuliere Lebensdauern für alle Pflanzen in allen Simulationen
lifetimes <- matrix(rweibull(n_sim * n_plants, shape = beta, scale = 1 / lambda), ncol = n_plants)

# Prüfen welche Pflanzen länger als 5 Monate leben
survive <- lifetimes > 5

# Ertrag pro überlebender Pflanze
yield_per_plant <- matrix(rnorm(n_sim * n_plants, mean = 3, sd = sqrt(0.2)), ncol = n_plants)

# Setze Ertrag auf 0 für Pflanzen, die nicht überleben
yield_per_plant[!survive] <- 0

# Summiere den Gesamtertrag pro Simulation
total_yield <- rowSums(yield_per_plant)

# Berechne den Median
median_yield <- median(total_yield)

# Runde auf 2 Nachkommastellen
round(median_yield, 2)

