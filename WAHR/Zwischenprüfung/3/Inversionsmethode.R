# Parameter
c <- 1215
n <- 6
a <- 3
N <- 100000

# Inversionsmethode: Generierung von Uniform-Zufallszahlen
set.seed(42)  # Für Reproduzierbarkeit
u <- runif(N)

# Inverse der CDF anwenden
x <- a / (1 - u)^(1 / (n - 1))

# Mittelwert berechnen
mean_x <- mean(x)
print(round(mean_x, 2))
