#####
# Dichtefunktion
f_theta <- function(x, theta) {
  ifelse(x > 0 & x < 1, theta * x^(theta - 1), 0)
}

# ------------------------------------------------------------
# a) Plot der Dichte fuer theta in {1/3, 1/2, 1, 2, 3}
# ------------------------------------------------------------
thetas <- c(1/3, 1/2, 1, 2, 3)
labels <- c("1/3", "1/2", "1", "2", "3")
farben <- c("red", "orange", "black", "blue", "darkgreen")

x <- seq(0.001, 0.999, length.out = 1000)

plot(NULL, xlim = c(0, 1), ylim = c(0, 3.5),
     xlab = "x", ylab = expression(f[theta](x)),
     main = expression(paste("Dichte ", f[theta](x) == theta * x^(theta - 1))))
for (i in seq_along(thetas)) {
  lines(x, f_theta(x, thetas[i]), col = farben[i], lwd = 2)
}
legend("top", legend = paste("theta =", labels),
       col = farben, lwd = 2, ncol = 3, bty = "n")

# ------------------------------------------------------------
# b) Einsetz-Schaetzer (Momentenmethode)
#    E(X) = theta / (theta + 1)  =>  theta_hat = Xbar / (1 - Xbar)
# ------------------------------------------------------------
theta_mm <- function(x) {
  xbar <- mean(x)
  xbar / (1 - xbar)
}

# Kontrolle des Erwartungswerts per numerischer Integration (z. B. theta = 2)
integrate(function(x) x * f_theta(x, 2), 0, 1)$value  # sollte 2/3 sein

# ------------------------------------------------------------
# c) Maximum-Likelihood-Schaetzer
#    l(theta) = n log(theta) + (theta - 1) * sum(log x_i)
#    => theta_hat = -n / sum(log x_i)
# ------------------------------------------------------------
theta_ml <- function(x) {
  -length(x) / sum(log(x))
}

# Kontrolle: numerische Maximierung der Log-Likelihood
loglik <- function(theta, x) {
  length(x) * log(theta) + (theta - 1) * sum(log(x))
}

# ------------------------------------------------------------
# Simulation zur Ueberpruefung
# Verteilungsfunktion F(x) = x^theta, also Inversionsmethode: X = U^(1/theta)
# ------------------------------------------------------------
r_theta <- function(n, theta) runif(n)^(1 / theta)

set.seed(1)
theta_wahr <- 2
stichprobe <- r_theta(100, theta_wahr)

cat("Momentenschaetzer:      ", theta_mm(stichprobe), "\n")
cat("ML-Schaetzer (Formel):  ", theta_ml(stichprobe), "\n")
cat("ML-Schaetzer (optimize):",
    optimize(loglik, c(0.01, 50), x = stichprobe, maximum = TRUE)$maximum, "\n")

# Vergleich der beiden Schaetzer ueber viele Stichproben
B <- 5000
n <- 50
sim <- replicate(B, {
  s <- r_theta(n, theta_wahr)
  c(MM = theta_mm(s), ML = theta_ml(s))
})

cat("\nMittelwert (Bias-Check):\n");  print(rowMeans(sim))
cat("\nStandardabweichung:\n");      print(apply(sim, 1, sd))
cat("\nMSE:\n");                     print(rowMeans((sim - theta_wahr)^2))

boxplot(t(sim), main = paste0("Schaetzer fuer theta = ", theta_wahr, ", n = ", n),
        ylab = expression(hat(theta)))
abline(h = theta_wahr, col = "red", lty = 2)


#####
#2
# Aufgabe 2: Gitter-Suche fuer ML-Schaetzer (Normalverteilung)

# ------------------------------------------------------------
# 1) Stichprobe simulieren
# ------------------------------------------------------------
set.seed(42)
n           <- 200
mu_wahr     <- 5
sigma2_wahr <- 4
x <- rnorm(n, mean = mu_wahr, sd = sqrt(sigma2_wahr))

# ------------------------------------------------------------
# 2) Log-Likelihood der Normalverteilung
#    l(mu, s2) = -n/2 * log(2*pi*s2) - sum((x - mu)^2) / (2*s2)
# ------------------------------------------------------------
loglik <- function(mu, sigma2, x) {
  n <- length(x)
  -n / 2 * log(2 * pi * sigma2) - sum((x - mu)^2) / (2 * sigma2)
}

# ------------------------------------------------------------
# 3) Gitter-Suche
#    Log-Likelihood auf allen Gitterpunkten auswerten, Maximum nehmen
# ------------------------------------------------------------
gitter_suche <- function(x, mu_grid, s2_grid) {
  ll <- outer(mu_grid, s2_grid,
              Vectorize(function(m, s2) loglik(m, s2, x)))
  idx <- which(ll == max(ll), arr.ind = TRUE)[1, ]
  list(mu      = mu_grid[idx[1]],
       sigma2  = s2_grid[idx[2]],
       ll_max  = max(ll),
       ll      = ll,
       mu_grid = mu_grid,
       s2_grid = s2_grid)
}

# Grobes Gitter: mu im Bereich der Daten, sigma2 von klein bis gross
mu_grid <- seq(min(x), max(x), length.out = 201)
s2_grid <- seq(0.1, 3 * var(x), length.out = 201)

grob <- gitter_suche(x, mu_grid, s2_grid)

# Verfeinerung: feineres Gitter um das grobe Optimum (zweistufige Suche)
d_mu <- diff(mu_grid)[1]
d_s2 <- diff(s2_grid)[1]
fein <- gitter_suche(
  x,
  mu_grid = seq(grob$mu     - 2 * d_mu, grob$mu     + 2 * d_mu, length.out = 201),
  s2_grid = seq(grob$sigma2 - 2 * d_s2, grob$sigma2 + 2 * d_s2, length.out = 201)
)

# ------------------------------------------------------------
# 4) Analytische ML-Schaetzer aus der Vorlesung
#    mu_hat     = Xbar
#    sigma2_hat = 1/n * sum((X_i - Xbar)^2)   (nicht var(x), das teilt durch n-1!)
# ------------------------------------------------------------
mu_ana     <- mean(x)
sigma2_ana <- mean((x - mean(x))^2)

# ------------------------------------------------------------
# 5) Vergleich
# ------------------------------------------------------------
vergleich <- data.frame(
  Methode = c("Wahrer Wert", "Gitter grob", "Gitter fein", "Analytisch"),
  mu      = c(mu_wahr,     grob$mu,     fein$mu,     mu_ana),
  sigma2  = c(sigma2_wahr, grob$sigma2, fein$sigma2, sigma2_ana)
)
vergleich$logLik <- mapply(loglik, vergleich$mu, vergleich$sigma2,
                           MoreArgs = list(x = x))
print(vergleich, digits = 6)

cat("\nAbweichung Gitter (fein) zu analytisch:\n")
cat("  mu:    ", abs(fein$mu - mu_ana), "\n")
cat("  sigma2:", abs(fein$sigma2 - sigma2_ana), "\n")

# ------------------------------------------------------------
# 6) Visualisierung: Konturplot der Log-Likelihood
# ------------------------------------------------------------
contour(grob$mu_grid, grob$s2_grid, grob$ll, nlevels = 40,
        xlim = mu_ana + c(-1, 1), ylim = sigma2_ana * c(0.5, 1.6),
        xlab = expression(mu), ylab = expression(sigma^2),
        main = "Log-Likelihood mit Gitter- und analytischem Optimum")
points(fein$mu, fein$sigma2, pch = 4, col = "blue", cex = 2, lwd = 2)
points(mu_ana, sigma2_ana, pch = 1, col = "red", cex = 2, lwd = 2)
points(mu_wahr, sigma2_wahr, pch = 17, col = "darkgreen", cex = 1.5)
legend("topright", bty = "n",
       legend = c("Gitter-Suche", "Analytisch", "Wahrer Wert"),
       pch = c(4, 1, 17), col = c("blue", "red", "darkgreen"))

# ------------------------------------------------------------
# 7) Zusatz: Einfluss der Gitterfeinheit auf den Fehler
# ------------------------------------------------------------
groessen <- c(11, 21, 51, 101, 201, 401)
fehler <- t(sapply(groessen, function(k) {
  g <- gitter_suche(x,
                    seq(min(x), max(x), length.out = k),
                    seq(0.1, 3 * var(x), length.out = k))
  c(Punkte = k,
    Fehler_mu     = abs(g$mu - mu_ana),
    Fehler_sigma2 = abs(g$sigma2 - sigma2_ana))
}))
print(fehler, digits = 4)


#####
#3
# Aufgabe 3: Numerische ML-Parameterschaetzung fuer die logistische Verteilung

# ------------------------------------------------------------
# a) Zufallszahlen erzeugen
# ------------------------------------------------------------
set.seed(123)
n      <- 500
m_wahr <- 2
s_wahr <- 1.5
x <- rlogis(n, location = m_wahr, scale = s_wahr)

hist(x, breaks = 40, freq = FALSE, col = "grey90",
     main = "Stichprobe aus der logistischen Verteilung")
curve(dlogis(x, m_wahr, s_wahr), add = TRUE, col = "red", lwd = 2)

# ------------------------------------------------------------
# b) Startwerte mit dem Analogieprinzip
#    E(X) = m                =>  m0 = Xbar
#    Var(X) = s^2 * pi^2 / 3 =>  s0 = sqrt(3 * S^2) / pi
# ------------------------------------------------------------
m0 <- mean(x)
s0 <- sqrt(3 * var(x)) / pi
startwerte <- c(m = m0, s = s0)
startwerte

# ------------------------------------------------------------
# c) ML-Schaetzung mit optim()
#    optim() minimiert, darum wird die NEGATIVE Log-Likelihood verwendet.
# ------------------------------------------------------------
negloglik <- function(par, x) {
  m <- par[1]
  s <- par[2]
  if (s <= 0) return(Inf)                # s muss positiv sein
  -sum(dlogis(x, location = m, scale = s, log = TRUE))
}

# Variante 1: Nelder-Mead (Standard von optim)
fit_nm <- optim(par = startwerte, fn = negloglik, x = x, hessian = TRUE)

# Variante 2: L-BFGS-B mit unterer Schranke fuer s
fit_lb <- optim(par = startwerte, fn = negloglik, x = x,
                method = "L-BFGS-B", lower = c(-Inf, 1e-8), hessian = TRUE)

# Konvergenz pruefen (0 bedeutet erfolgreich)
fit_nm$convergence
fit_lb$convergence

# ------------------------------------------------------------
# Vergleich
# ------------------------------------------------------------
ergebnis <- rbind(
  "Wahrer Wert"       = c(m_wahr, s_wahr),
  "Startwerte (MM)"   = startwerte,
  "ML (Nelder-Mead)"  = fit_nm$par,
  "ML (L-BFGS-B)"     = fit_lb$par
)
colnames(ergebnis) <- c("m", "s")
print(ergebnis, digits = 5)

# Zusatz: Standardfehler aus der Hesse-Matrix
#   (inverse Hesse-Matrix der neg. Log-Likelihood = geschaetzte Kovarianzmatrix)
se <- sqrt(diag(solve(fit_lb$hessian)))
cat("\nStandardfehler:  m:", se[1], "  s:", se[2], "\n")

# Zusatz: Kontrolle mit MASS::fitdistr (Paket MASS ist bei R dabei)
MASS::fitdistr(x, "logistic")

# Geschaetzte Dichte im Vergleich zur wahren Dichte
hist(x, breaks = 40, freq = FALSE, col = "grey90",
     main = "Wahre und geschaetzte Dichte")
curve(dlogis(x, m_wahr, s_wahr), add = TRUE, col = "red", lwd = 2)
curve(dlogis(x, fit_lb$par[1], fit_lb$par[2]), add = TRUE,
      col = "blue", lwd = 2, lty = 2)
legend("topright", bty = "n", legend = c("wahr", "ML-Schaetzung"),
       col = c("red", "blue"), lwd = 2, lty = c(1, 2))


#####
#4
p_D <- 1/500; p_A_D <- 0.995; p_A_nD <- 0.006
p_A <- p_A_D * p_D + p_A_nD * (1 - p_D)
c(Dieb = p_A_D * p_D / p_A, Ehrlich = p_A_nD * (1 - p_D) / p_A)
