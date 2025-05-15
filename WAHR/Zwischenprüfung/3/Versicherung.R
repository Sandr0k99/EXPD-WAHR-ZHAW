set.seed(42)
N <- 100000

# Parameter
lambda_A <- 23
lambda_B <- 13
lambda_C <- 1

# Simulation der Schadensummen pro Woche
simulated_sums <- replicate(N, {
  n_A <- rpois(1, lambda_A)
  n_B <- rpois(1, lambda_B)
  n_C <- rpois(1, lambda_C)
  
  sum_A <- sum(runif(n_A, 0, 62))
  sum_B <- sum(runif(n_B, 62, 97))
  sum_C <- sum(runif(n_C, 97, 200))
  
  sum_A + sum_B + sum_C
})

# 67% Quantil berechnen
q_67 <- quantile(simulated_sums, 0.67)

# Ergebnis auf 2 Dezimalstellen runden
round(q_67, 2)
