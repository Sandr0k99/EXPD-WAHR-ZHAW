#####
#1
set.seed(1)
lambda <- 1
ns <- c(5, 20, 100, 1000)
par(mfrow = c(2, 2))

for (n in ns) {
  mittel <- replicate(1000, mean(rexp(n, rate = lambda)))
  hist(mittel, freq = FALSE, breaks = 30, col = "lightgray",
       main = paste("n =", n), xlab = "Arithmetisches Mittel")
  curve(dnorm(x, mean = 1/lambda, sd = sqrt(1/lambda^2 / n)),
        add = TRUE, col = "red", lwd = 2)
}

#####
#2
load("data/qqplot.RData")

par(mfrow = c(2, 3))
for (name in c("brust", "lohn", "waerme")) {
  x <- get(name)
  qqnorm(x, main = name); qqline(x, col = "red")
}
for (name in c("brust", "lohn", "waerme")) {
  x <- get(name)
  qqnorm(log(x), main = paste("log", name)); qqline(log(x), col = "red")
}

#####
#3
n <- 20; mu <- 2; sigma <- 3; B <- 10000
X <- matrix(rnorm(B * n, mean = mu, sd = sigma), nrow = B, ncol = n)

T1 <- rowMeans(X)          # arithmetisches Mittel
T2 <- X[, 1]               # erste Beobachtung
T3 <- apply(X, 1, min)     # Minimum
T6 <- apply(X, 1, var)     # empirische Varianz (var() teilt durch n-1)

par(mfrow = c(2, 2))
hist(T1, freq = FALSE, breaks = 40, main = "T1: Mittelwert", col = "lightgray")
hist(T2, freq = FALSE, breaks = 40, main = "T2: X1", col = "lightgray")
hist(T3, freq = FALSE, breaks = 40, main = "T3: Minimum", col = "lightgray")
hist(T6, freq = FALSE, breaks = 40, main = "T6: Varianz", col = "lightgray")

#####
#4
lambda <- 2; n <- 5; B <- 10000

X <- matrix(rexp(B * n, rate = lambda), nrow = B)
lambda_hat <- 1 / rowMeans(X)

# a) Erwartungstreue und Bias
mean(lambda_hat)             # Schätzung von E(lambda_hat)
bias <- mean(lambda_hat) - lambda
bias

# b) MSE
mse <- mean((lambda_hat - lambda)^2)
mse
