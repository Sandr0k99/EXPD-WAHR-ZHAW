#####
#1
#a
library(MASS)
library(boot)
data(galaxies)

n <- length(galaxies)
B <- 10000
set.seed(1)

# Punktschätzung
median(galaxies)

# Bootstrap von Hand
med_boot <- replicate(B, median(sample(galaxies, size = n, replace = TRUE)))

# 95%-Perzentil-Intervall
quantile(med_boot, probs = c(0.025, 0.975))

# 95%-Basic-Intervall
theta_hat <- median(galaxies)
2 * theta_hat - quantile(med_boot, probs = c(0.975, 0.025))

# Histogramm der Bootstrap-Verteilung
hist(med_boot, breaks = 50, main = "Bootstrap-Verteilung des Medians",
     xlab = "Median")
abline(v = quantile(med_boot, probs = c(0.025, 0.975)), col = "red", lwd = 2)

# Kontrolle mit dem Paket boot
med_fun <- function(x, i) median(x[i])
b_med <- boot(galaxies, statistic = med_fun, R = B)
b_med
boot.ci(b_med, conf = 0.95, type = c("norm", "basic", "perc", "bca"))

#b
# Quartilsdispersionskoeffizient
qdk <- function(x) {
  q <- quantile(x, probs = c(0.25, 0.5, 0.75), names = FALSE)
  (q[3] - q[1]) / q[2]
}

# Punktschätzung
qdk(galaxies)

# Bootstrap von Hand
qdk_boot <- replicate(B, qdk(sample(galaxies, size = n, replace = TRUE)))

# 99%-Perzentil-Intervall
quantile(qdk_boot, probs = c(0.005, 0.995))

# 99%-Basic-Intervall
theta_hat <- qdk(galaxies)
2 * theta_hat - quantile(qdk_boot, probs = c(0.995, 0.005))

# Histogramm der Bootstrap-Verteilung
hist(qdk_boot, breaks = 50, main = "Bootstrap-Verteilung des QDK",
     xlab = "QDK")
abline(v = quantile(qdk_boot, probs = c(0.005, 0.995)), col = "red", lwd = 2)

# Kontrolle mit dem Paket boot
qdk_fun <- function(x, i) qdk(x[i])
b_qdk <- boot(galaxies, statistic = qdk_fun, R = B)
b_qdk
boot.ci(b_qdk, conf = 0.99, type = c("norm", "basic", "perc", "bca"))



#####
#2
#a
library(boot)

# a) Daten einlesen und Scatterplot
obj <- load("data/spatial.Rdata")
spatial <- get(obj[1])

str(spatial)
summary(spatial)

plot(spatial[, 1], spatial[, 2],
     xlab = "Test A", ylab = "Test B",
     main = "Test A vs. Test B",
     pch = 19, xlim = c(0, 50), ylim = c(0, 50))
abline(lm(spatial[, 2] ~ spatial[, 1]), col = "red", lwd = 2)

cor(spatial[, 1], spatial[, 2])

# ===== b) 1000 Bootstrap-Stichproben und Histogramm
cor_fun <- function(daten, i) {
  d <- daten[i, ]
  cor(d[, 1], d[, 2])
}

set.seed(2026)
b_cor <- boot(data = spatial, statistic = cor_fun, R = 1000)
b_cor

hist(b_cor$t, breaks = 30,
     main = "Bootstrap-Verteilung des Korrelationskoeffizienten",
     xlab = "Korrelation")
abline(v = b_cor$t0, col = "red", lwd = 2)

# ===== c) 90%-BCa-Konfidenzintervall
ci <- boot.ci(b_cor, conf = 0.90, type = "bca")
ci
ci$bca[4:5]


#####
#3
# Verteilung unter H0 anschauen
k <- 0:20
round(dbinom(k, size = 20, prob = 0.5), 4)
barplot(dbinom(k, 20, 0.5), names.arg = k,
        col = ifelse(k >= 15, "red", "grey"),
        main = "Bin(20, 0.5) mit Verwerfungsbereich (rot)")

# Verwerfungsbereich bestimmen: P(T >= c) für c = 10,...,20
c_werte <- 10:20
data.frame(c = c_werte, P_T_ge_c = round(1 - pbinom(c_werte - 1, 20, 0.5), 4))

# kritischer Wert direkt
qbinom(0.95, 20, 0.5) + 1      # ergibt 15

# p-Wert von Hand
1 - pbinom(14, 20, 0.5)        # P(T >= 15) = 0.0207

# Test mit binom.test
binom.test(x = 15, n = 20, p = 0.5, alternative = "greater")


#####
#5
n  <- 120
p0 <- 0.3
x  <- 47

# Erwartungswert unter H0
n * p0

# Verwerfungsbereich: P(T >= c) für c = 40,...,50
c_werte <- 40:50
data.frame(c = c_werte, P_T_ge_c = round(1 - pbinom(c_werte - 1, n, p0), 4))

# kritischer Wert direkt
qbinom(0.95, n, p0) + 1        # ergibt 45

# p-Wert von Hand
1 - pbinom(x - 1, n, p0)       # P(T >= 47) = 0.0200

# Test mit binom.test
binom.test(x = x, n = n, p = p0, alternative = "greater")

