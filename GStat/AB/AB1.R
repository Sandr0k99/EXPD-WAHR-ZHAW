##### 1
### a)
set.seed(1)
n <- 10000
lambda <- 2/5

x_sim <- rexp(n, rate = lambda)

# Anteil der Werte zwischen 2 und 10
p_sim <- mean(x_sim >= 2 & x_sim <= 10)
p_sim

hist(x_sim, breaks = 50, freq = FALSE,
     main = "Simulierte Wartezeiten (Exponentialverteilung)",
     xlab = "Wartezeit X (Minuten)", col = "lightblue")
curve(dexp(x, rate = lambda), add = TRUE, col = "red", lwd = 2)

### b)
p_exakt <- pexp(10, rate = lambda) - pexp(2, rate = lambda)
p_exakt

### c)
fun <- function(x) dexp(x = x, rate = 2/5)

result <- integrate(fun, lower = 2, upper = 10)
result$value




##### 2
### a)
set.seed(1)
n <- 10000
lambda <- 2/5

x_sim <- rexp(n, rate = lambda)

# Mittelwert der simulierten Werte als Schätzung für E(X)
mean(x_sim)


### b)
lambda <- 2/5

fun <- function(x) x * dexp(x, rate = lambda)

result <- integrate(fun, lower = 0, upper = Inf)
result$value


##### 3
### a)
mu <- 20
sigma <- 3

p_a <- 1 - pnorm(25, mean = mu, sd = sigma)
p_a

### b)
mu <- 20
sigma <- 3

mu_F <- (9/5) * mu + 32
sigma_F <- (9/5) * sigma

mu_F
sigma_F

### c
mu_F <- 68
sigma_F <- 5.4

p_c <- 1 - pnorm(77, mean = mu_F, sd = sigma_F)
p_c


##### 4
### a)
n <- 200
p <- 0.45

# P(X >= 101) = 1 - P(X <= 100)
p_a <- 1 - pbinom(100, size = n, prob = p)
p_a

### b)
n <- 200
p <- 0.45

p_b <- 1 - pbinom(108, size = n, prob = p)
p_b

### c)
N <- 5000000
K <- 0.45 * N
n <- 200

# P(X >= 109) = 1 - P(X <= 108)
p_c <- 1 - phyper(108, m = K, n = N - K, k = n)
p_c
