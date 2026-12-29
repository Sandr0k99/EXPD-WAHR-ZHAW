#####
#1
# Gegebene Wahrscheinlichkeiten
p_dieb      <- 1/500   # P(D): Kunde ist Ladendieb
p_ehrlich   <- 1 - p_dieb   # P(E): Kunde ist ehrlich
p_A_dieb    <- 0.995   # P(A | D)
p_A_ehrlich <- 0.006   # P(A | E)

# Totale Wahrscheinlichkeit für einen Alarm
p_A <- p_A_dieb * p_dieb + p_A_ehrlich * p_ehrlich

# a) P(D | A) nach Bayes
p_dieb_A <- p_A_dieb * p_dieb / p_A

# b) P(E | A)
p_ehrlich_A <- p_A_ehrlich * p_ehrlich / p_A   # oder: 1 - p_dieb_A

cat("P(Alarm)          =", round(p_A, 6), "\n")
cat("a) P(Dieb | Alarm)    =", round(p_dieb_A, 4), "\n")
cat("b) P(ehrlich | Alarm) =", round(p_ehrlich_A, 4), "\n")


#####
#2
# Daten
x <- c(9.61, 9.68, 9.66, 9.41, 9.54, 9.75, 9.74, 9.76, 9.62, 9.38)
n <- length(x)
sigma2 <- 0.04            # bekannte Varianz der Messungen

# Prior: mu ~ N(9.8, 0.25^2)
mu0  <- 9.8
tau2 <- 0.25^2

# a) Maximum-Likelihood-Schätzung
mu_ML <- mean(x)
mu_ML

# b) Posterior (Normal-Normal-Modell, konjugiert)
prec_post <- 1/tau2 + n/sigma2                       # Präzision
var_post  <- 1/prec_post
mu_post   <- var_post * (mu0/tau2 + n*mu_ML/sigma2)  # a-posteriori-Mittelwert
mu_post
sqrt(var_post)

# Diagramm
mu <- seq(9.2, 10.4, length.out = 1000)
prior <- dnorm(mu, mu0, sqrt(tau2))
post  <- dnorm(mu, mu_post, sqrt(var_post))

# Likelihood (Produkt der Dichten), skaliert auf das Maximum der Posterior
lik <- sapply(mu, function(m) prod(dnorm(x, m, sqrt(sigma2))))
lik <- lik / max(lik) * max(post)

plot(mu, post, type = "l", lwd = 2, col = "red",
     xlab = expression(mu), ylab = "Dichte",
     main = "Prior, Likelihood und Posterior")
lines(mu, prior, lwd = 2, col = "blue")
lines(mu, lik, lwd = 2, lty = 2, col = "darkgreen")
abline(v = c(mu0, mu_ML, mu_post), col = c("blue", "darkgreen", "red"), lty = 3)
legend("topright",
       legend = c("Prior", "Likelihood (skaliert)", "Posterior"),
       col = c("blue", "darkgreen", "red"), lty = c(1, 2, 1), lwd = 2)


#####
#3
n <- 50
x <- 13
p_ML <- x / n

priors <- data.frame(
  person = c("Herr A.", "Frau B.", "Herr C.", "Frau D.", "Herr E."),
  a = c(1, 2, 10, 4, 1/4),
  b = c(1, 2, 15, 6, 1)
)

p <- seq(0.001, 0.999, length.out = 1000)

par(mfrow = c(2, 3))
for (i in 1:nrow(priors)) {
  a <- priors$a[i]; b <- priors$b[i]
  prior <- dbeta(p, a, b)
  post  <- dbeta(p, a + x, b + n - x)
  post_mean <- (a + x) / (a + b + n)
  
  plot(p, post, type = "l", lwd = 2, col = "red",
       ylim = c(0, max(post) * 1.1),
       xlab = "p", ylab = "Dichte",
       main = paste0(priors$person[i], ": Beta(", a, ", ", b, ")"))
  lines(p, prior, lwd = 2, col = "blue")
  abline(v = p_ML, lty = 2, col = "darkgreen", lwd = 2)
  abline(v = post_mean, lty = 3, col = "red")
  legend("topright", bty = "n", cex = 0.8,
         legend = c("Prior", "Posterior", "ML-Schätzer"),
         col = c("blue", "red", "darkgreen"), lty = c(1, 1, 2), lwd = 2)
  
  cat(priors$person[i], ": Posterior Beta(", a + x, ",", b + n - x,
      "), Mittelwert =", round(post_mean, 4), "\n")
}
par(mfrow = c(1, 1))


#####
#4
# Gegebene Werte
sigma <- 0.02
n     <- 1219
xbar  <- 6.048
alpha <- 0.10
z     <- qnorm(1 - alpha/2)   # 1.6449

# a) 90%-Konfidenzintervall (sigma bekannt -> z-Intervall)
se <- sigma / sqrt(n)
KI <- xbar + c(-1, 1) * z * se
KI

# b) Anteil Packungen unter 6.00 kg
anteil <- pnorm(6.00, mean = xbar, sd = sigma)
anteil
# Bandbreite, wenn man die Unsicherheit über mu berücksichtigt:
pnorm(6.00, mean = rev(KI), sd = sigma)

# c) Mindeststichprobengrösse für KI-Länge <= 0.001
L <- 0.001
n_min <- ceiling((2 * z * sigma / L)^2)
n_min

#####
#5
set.seed(1)
n   <- 3
mu  <- 42
sigma <- 4
m   <- 10000   # Anzahl Stichproben

# 10'000 Stichproben à n = 3 (jede Zeile eine Stichprobe)
X <- matrix(rnorm(m * n, mean = mu, sd = sigma), nrow = m)
xbar <- rowMeans(X)
s    <- apply(X, 1, sd)

# a) sigma bekannt
z <- (xbar - mu) / (sigma / sqrt(n))

# b) sigma geschätzt
t <- (xbar - mu) / (s / sqrt(n))

par(mfrow = c(2, 2))

# a) Histogramm + N(0,1)
hist(z, breaks = 50, freq = FALSE, col = "lightblue",
     main = "a) sigma bekannt", xlab = "z")
curve(dnorm(x), add = TRUE, col = "red", lwd = 2)

# a) QQ-Plot gegen N(0,1)
qqnorm(z, main = "a) QQ-Plot vs. N(0,1)")
qqline(z, col = "red", lwd = 2)

# b) Histogramm + N(0,1) + t(2), Ausreisser abgeschnitten für die Darstellung
hist(t[abs(t) < 8], breaks = 80, freq = FALSE, col = "lightgreen",
     xlim = c(-8, 8), main = "b) sigma geschätzt", xlab = "t")
curve(dnorm(x), add = TRUE, col = "red", lwd = 2)
curve(dt(x, df = n - 1), add = TRUE, col = "blue", lwd = 2)
legend("topright", legend = c("N(0,1)", "t(2)"),
       col = c("red", "blue"), lwd = 2, bty = "n")

# b) QQ-Plot gegen t(2)
qqplot(qt(ppoints(m), df = n - 1), t,
       main = "b) QQ-Plot vs. t(2)",
       xlab = "Theoretische Quantile t(2)", ylab = "Simulierte Quantile")
abline(0, 1, col = "blue", lwd = 2)

par(mfrow = c(1, 1))

# Optional: QQ-Plot von t gegen N(0,1), zeigt die schweren Ränder
qqnorm(t, main = "b) QQ-Plot vs. N(0,1)")
qqline(t, col = "red", lwd = 2)


#####
#6
x <- c(104, 103, 107, 105, 102, 109, 105, 104, 106)
n <- length(x)

xbar <- mean(x)
s    <- sd(x)
t_q  <- qt(0.975, df = n - 1)   # sigma unbekannt -> t-Verteilung

KI <- xbar + c(-1, 1) * t_q * s / sqrt(n)
KI

# Kontrolle mit eingebauter Funktion
t.test(x, mu = 100, conf.level = 0.95)$conf.int
