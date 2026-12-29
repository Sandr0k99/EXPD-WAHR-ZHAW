#####
#1
# Gegeben
a <- 2
b <- 2
n <- 10
x <- 8

# a) Klassischer Schätzwert (Maximum-Likelihood)
p_klassisch <- x / n
p_klassisch   # 0.8

# b) A-posteriori-Verteilung: Beta(a + x, b + n - x)
a_post <- a + x
b_post <- b + n - x
cat("Posteriori: Beta(", a_post, ",", b_post, ")\n")   # Beta(10, 4)

# c) Erwartungswert der A-posteriori-Verteilung (Bayes-Punktschätzer)
p_bayes <- (a + x) / (a + b + n)
p_bayes   # 0.7142857

# d) Vergleich
cat("Klassisch:", p_klassisch, "\n")
cat("Bayes:    ", round(p_bayes, 4), "\n")

# Optional: Grafik von Priori, Likelihood (skaliert) und Posteriori
p <- seq(0, 1, length.out = 500)
priori     <- dbeta(p, a, b)
posteriori <- dbeta(p, a_post, b_post)
likelihood <- dbinom(x, n, p)
likelihood <- likelihood / (sum(likelihood) * (p[2] - p[1]))  # auf Fläche 1 skaliert

plot(p, posteriori, type = "l", lwd = 2, col = "red",
     ylim = c(0, max(posteriori, priori, likelihood)),
     xlab = "p", ylab = "Dichte",
     main = "Priori, Likelihood und Posteriori")
lines(p, priori, lwd = 2, col = "blue")
lines(p, likelihood, lwd = 2, col = "darkgreen", lty = 2)
abline(v = c(p_klassisch, p_bayes), lty = 3, col = c("darkgreen", "red"))
legend("topleft", legend = c("Priori Beta(2,2)", "Likelihood (skaliert)", "Posteriori Beta(10,4)"),
       col = c("blue", "darkgreen", "red"), lwd = 2, lty = c(1, 2, 1))



#####
#2
# Gegeben
x      <- 11     # beobachtete Todesfälle 2008
lambda <- 8.4    # langjähriges Mittel (unter H0)
alpha  <- 0.05

# a) Kochrezept
# H0: lambda = 8.4   gegen   HA: lambda > 8.4 (einseitig)
# Teststatistik: X ~ Pois(8.4) unter H0

# Verwerfungsbereich: kleinstes c mit P(X >= c) <= alpha
c_krit <- qpois(1 - alpha, lambda) + 1
c_krit                                   # 14
ppois(c_krit - 1, lambda, lower.tail = FALSE)   # P(X >= 14) = 0.0475
ppois(c_krit - 2, lambda, lower.tail = FALSE)   # P(X >= 13) = 0.0850 (zu gross)

x >= c_krit                              # FALSE -> H0 nicht verwerfen

# b) p-Wert: P(X >= 11) unter H0
p_wert <- ppois(x - 1, lambda, lower.tail = FALSE)
p_wert                                   # 0.2257
# alternativ: 1 - ppois(10, 8.4)

# c) poisson.test
poisson.test(x, T = 1, r = lambda, alternative = "greater")



#####
#3
# Gegeben
fehler <- c(9, 8, 12)
flaeche <- 3 * 3          # 3 Stücke à 3 m^2 = 9 m^2
lambda0 <- 3              # Grenzwert pro m^2
alpha <- 0.05

# Beobachtete Fehlerrate pro m^2
x <- sum(fehler)          # 29 Fehler insgesamt
x / flaeche               # 3.222

# Kochrezept
# H0: lambda <= 3   gegen   HA: lambda > 3 (einseitig)
# Unter H0 (Rand): X = Gesamtzahl Fehler ~ Pois(3 * 9) = Pois(27)
mu0 <- lambda0 * flaeche  # 27

# Verwerfungsbereich: kleinstes c mit P(X >= c) <= alpha
c_krit <- qpois(1 - alpha, mu0) + 1
c_krit                                        # 37
ppois(c_krit - 1, mu0, lower.tail = FALSE)    # P(X >= 37) <= 0.05
ppois(c_krit - 2, mu0, lower.tail = FALSE)    # P(X >= 36) = 0.0559 (zu gross)

x >= c_krit                                   # FALSE -> H0 nicht verwerfen

# p-Wert: P(X >= 29) unter H0
ppois(x - 1, mu0, lower.tail = FALSE)         # 0.3753

# Mit poisson.test
poisson.test(x, T = flaeche, r = lambda0, alternative = "greater")


#####
#4
# Daten einlesen
daten <- readRDS("data/unterlegscheiben.rds")

# Falls es ein Data Frame ist, die Durchmesser-Spalte auswählen
# str(daten)                      # Struktur anschauen
d <- if (is.data.frame(daten)) daten[[1]] else daten

# Gegeben
mu0   <- 0.3
sigma <- 0.003      # bekannt -> Gauss-Test (z-Test)
alpha <- 0.05
n     <- length(d)  # 20

# Kochrezept
# H0: mu = 0.3   gegen   HA: mu != 0.3 (zweiseitig)
xbar <- mean(d)
z    <- (xbar - mu0) / (sigma / sqrt(n))   # Teststatistik, unter H0 ~ N(0,1)

# Verwerfungsbereich: |z| > z_(1 - alpha/2)
z_krit <- qnorm(1 - alpha / 2)             # 1.96
c(xbar = xbar, z = z, z_krit = z_krit)
abs(z) > z_krit                            # TRUE -> H0 verwerfen

# p-Wert (zweiseitig)
p_wert <- 2 * pnorm(-abs(z))
p_wert

# 95%-Vertrauensintervall (Gegenprobe)
xbar + c(-1, 1) * z_krit * sigma / sqrt(n)


#####
#5
n  <- 18
df <- n - 1   # 17 Freiheitsgrade

# a) einseitiger t-Test (linksseitig)
# H0: mu >= 10   gegen   HA: mu < 10

# b) t = -2.3, alpha = 0.05
qt(0.05, df)            # kritischer Wert: -1.740
pt(-2.3, df)            # p-Wert: ca. 0.017

# c) t = -2.7, alpha = 0.01
qt(0.01, df)            # kritischer Wert: -2.567
pt(-2.7, df)            # p-Wert: ca. 0.0076

# d) zweiseitiger t-Test, t = -2.7, alpha = 0.01
# H0: mu = 10   gegen   HA: mu != 10
qt(1 - 0.01/2, df)      # kritischer Wert: 2.898
2 * pt(-abs(-2.7), df)  # p-Wert: ca. 0.015

# Mit Rohdaten x wäre es:
# t.test(x, mu = 10, alternative = "less")
# t.test(x, mu = 10, alternative = "two.sided")


#####
#6
# Gegeben
n     <- 50
xbar  <- 148
s     <- 3
mu0   <- 150
alpha <- 0.05
df    <- n - 1

# Kochrezept
# H0: mu >= 150   gegen   HA: mu < 150 (linksseitig, "verbessert" = kleinere Konzentration)
t <- (xbar - mu0) / (s / sqrt(n))     # Teststatistik, unter H0 ~ t_49
t                                      # -4.714

# Verwerfungsbereich: t < -t_(1-alpha; 49)
t_krit <- qt(alpha, df)                # -1.677
t < t_krit                             # TRUE -> H0 verwerfen

# p-Wert
pt(t, df)                              # Grössenordnung 1e-05

# Vertrauensgrenze (einseitig, obere Grenze)
xbar + qt(1 - alpha, df) * s / sqrt(n)

