#####
#1a

set.seed(1)
lambda <- 2
n      <- 5
m      <- 10000

# m x n Matrix: jede Zeile ist eine Stichprobe
x <- matrix(rexp(m * n, rate = lambda), nrow = m)

lambda_hat <- 1 / rowMeans(x)

mean(lambda_hat)
bias <- mean(lambda_hat) - lambda
bias

#1b
mse <- mean((lambda_hat - lambda)^2)
mse

# Kontrolle: MSE = Varianz + Bias^2
var(lambda_hat) + bias^2


#####
#3a
set.seed(1)
mu    <- 0
sigma <- 1
n     <- 20
m     <- 10000

x <- matrix(rnorm(m * n, mean = mu, sd = sigma), nrow = m)

rnorm(m * n, mean = mu, sd = sigma)

mittel <- apply(x, 1, mean)
median <- apply(x, 1, median)

mse_mittel <- mean((mittel - mu)^2) # ca. 0.05
mse_median <- mean((median - mu)^2) # ca. 0.07

mse_mittel / mse_median # ca. 0.7 => Mittelwert ist effizienter da weniger als 1

#3b
# install.packages("extraDistr")
library(extraDistr)

set.seed(1)
m_par <- 0
s     <- 1

y <- matrix(rlaplace(m * n, mu = m_par, sigma = s), nrow = m)

mittel_l <- apply(y, 1, mean)
median_l <- apply(y, 1, median)

mse_mittel_l <- mean((mittel_l - m_par)^2)   # ca. 0.10
mse_median_l <- mean((median_l - m_par)^2)   # ca. 0.06

mse_mittel_l / mse_median_l # ca. 1.47 =>Median ist effizienter da grösser als 1

#####
#4
set.seed(1)
n     <- 20
n_kon <- 3        # verunreinigte Beobachtungen
m     <- 10000
mu    <- 0

x_sauber <- matrix(rnorm(m * (n - n_kon), mean = 0, sd = 1), nrow = m)
x_kon    <- matrix(rnorm(m * n_kon,       mean = 0, sd = 3), nrow = m)
x <- cbind(x_sauber, x_kon)   # m x 20 Matrix

mittel <- apply(x, 1, mean)
median <- apply(x, 1, median)

mse_mittel <- mean((mittel - mu)^2)   # ca. 0.11
mse_median <- mean((median - mu)^2)   # ca. 0.09

mse_mittel / mse_median               # ca. 1.2, also > 1 => Median

#####
#5
zeitpunkte <- c(36, 128, 341)

# a) Wartezeiten zwischen den Kontrollen (geometrisch, r = 1)
wartezeiten <- diff(c(0, zeitpunkte))   # 36, 92, 213
p_a <- 1 / mean(wartezeiten)            # p = 1 / E(X)
p_a                                     # 0.0088

# Variante mit R-Konvention (Anzahl Misserfolge): p = 1 / (1 + E(Y))
misserfolge <- wartezeiten - 1          # 35, 91, 212
1 / (1 + mean(misserfolge))             # ebenfalls 0.0088

# b) Negative Binomialverteilung, r = 3, eine Beobachtung X = 341
r <- 3
p_b <- r / 341                          # p = r / E(X)
p_b

# c) Binomialverteilung, n = 341, K = 3
n <- 341
k <- 3
p_c <- k / n                            # p = E(K) / n
p_c

# Vergleich
c(a = p_a, b = p_b, c = p_c)
