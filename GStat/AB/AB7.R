#####
#1
sigma <- 0.02; n <- 1219; xbar <- 6.048; alpha <- 0.10
z <- qnorm(1 - alpha/2)

# a) 90%-Konfidenzintervall für mu (sigma bekannt)
KI <- xbar + c(-1, 1) * z * sigma / sqrt(n)
KI

# b) Anteil < 6.00 kg, mu geschätzt durch xbar
pnorm(6.00, mean = xbar, sd = sigma)

# c) Mindeststichprobengrösse für KI-Länge <= 0.001
L <- 0.001
ceiling((2 * z * sigma / L)^2)


#####
#2
set.seed(42)
n <- 3; mu <- 42; sigma <- 4; m <- 10000

# 10'000 Stichproben à n = 3 (jede Zeile = eine Stichprobe)
X <- matrix(rnorm(n * m, mean = mu, sd = sigma), nrow = m)
xbar <- rowMeans(X)
s    <- apply(X, 1, sd)

# a) sigma bekannt
z <- (xbar - mu) / (sigma / sqrt(n))

par(mfrow = c(1, 2))
hist(z, breaks = 50, freq = FALSE, main = "a) sigma bekannt", xlab = "z")
curve(dnorm(x), add = TRUE, col = "red", lwd = 2)
qqnorm(z, main = "QQ-Plot gegen N(0,1)"); qqline(z, col = "red", lwd = 2)

# b) sigma geschätzt durch s
t <- (xbar - mu) / (s / sqrt(n))

par(mfrow = c(1, 3))
hist(t, breaks = 2000, freq = FALSE, xlim = c(-6, 6),
     main = "b) sigma geschätzt", xlab = "t")
curve(dnorm(x), add = TRUE, col = "red", lwd = 2)
curve(dt(x, df = n - 1), add = TRUE, col = "blue", lwd = 2)
legend("topright", c("N(0,1)", "t (2 FG)"), col = c("red", "blue"), lwd = 2)

qqnorm(t, main = "QQ-Plot gegen N(0,1)"); qqline(t, col = "red", lwd = 2)

qqplot(qt(ppoints(m), df = n - 1), t, main = "QQ-Plot gegen t (2 FG)",
       xlab = "Theoretische Quantile t(2)", ylab = "Stichprobe")
abline(0, 1, col = "blue", lwd = 2)


#####
#3
x <- c(104, 103, 107, 105, 102, 109, 105, 104, 106)
n <- length(x)

# 95%-Konfidenzintervall, sigma unbekannt → t-Verteilung mit n-1 FG
xbar <- mean(x)
s    <- sd(x)
q    <- qt(0.975, df = n - 1)

KI <- xbar + c(-1, 1) * q * s / sqrt(n)
KI

# Kontrolle mit eingebauter Funktion
t.test(x, conf.level = 0.95)$conf.int

#####
#4
set.seed(42)
m <- 10000; mu <- 0; sigma <- 1; alpha <- 0.05
ns <- c(5, 10, 20, 100)

ueberdeckung <- function(n) {
  X    <- matrix(rnorm(n * m, mu, sigma), nrow = m)
  xbar <- rowMeans(X)
  s    <- apply(X, 1, sd)
  z    <- qnorm(1 - alpha/2)
  tq   <- qt(1 - alpha/2, df = n - 1)
  
  # Halbe Intervallbreiten der drei Versionen
  h_bekannt  <- z  * sigma / sqrt(n)   # wahres sigma
  h_schummel <- z  * s     / sqrt(n)   # s eingesetzt, aber z-Quantil
  h_t        <- tq * s     / sqrt(n)   # korrekt: t-Quantil
  
  c(sigma_bekannt = mean(abs(xbar - mu) <= h_bekannt),
    geschummelt   = mean(abs(xbar - mu) <= h_schummel),
    t_Intervall   = mean(abs(xbar - mu) <= h_t))
}

res <- t(sapply(ns, ueberdeckung))
rownames(res) <- paste0("n=", ns)
round(res, 3)

# Theoretische Überdeckung der geschummelten Version zum Vergleich
round(2 * pt(qnorm(1 - alpha/2), df = ns - 1) - 1, 3)



#####
#5
n <- 487; k <- 35; alpha <- 0.01

# Punktschätzung
p_hat <- k / n

# 99%-Konfidenzintervall (Normalapproximation, Wald-Intervall)
z  <- qnorm(1 - alpha/2)
se <- sqrt(p_hat * (1 - p_hat) / n)
KI <- p_hat + c(-1, 1) * z * se
p_hat; KI

# Voraussetzung prüfen: n*p und n*(1-p) beide gross genug (> 5 bzw. > 10)
c(n * p_hat, n * (1 - p_hat))

# Zum Vergleich: genauere Intervalle mit eingebauten Funktionen
prop.test(k, n, conf.level = 0.99)$conf.int    # Wilson-Intervall
binom.test(k, n, conf.level = 0.99)$conf.int   # exaktes Clopper-Pearson


#####
#6
# a) Erdbeben: eine Beobachtung (1 Jahr), Anzahl 62
k <- 62; alpha <- 0.05
z <- qnorm(1 - alpha/2)

# Normalapproximation: Var(X) = lambda, geschätzt durch k
KI_a <- k + c(-1, 1) * z * sqrt(k)
KI_a

# Exaktes Poisson-Intervall zum Vergleich
poisson.test(k, conf.level = 0.95)$conf.int


# b) Asbest: 73 Filterstücke, 99%-KI für lambda pro Filterstück
obj <- load("data/asbestos.RData")   # lädt die Datei und gibt den Objektnamen zurück
obj                             # Namen anschauen
x <- get(obj[1])                # ggf. anpassen, z.B. x <- asbestos$Anzahl
if (is.data.frame(x)) x <- x[[1]]
str(x)

n <- length(x)                  # sollte 73 sein
alpha <- 0.01
z <- qnorm(1 - alpha/2)

lambda_hat <- mean(x)           # Schätzung: Mittelwert der Zählungen
KI_b <- lambda_hat + c(-1, 1) * z * sqrt(lambda_hat / n)
lambda_hat; KI_b

# Exaktes Intervall: Summe der Zählungen über T = n Filterstücke
poisson.test(sum(x), T = n, conf.level = 0.99)$conf.int


#####
#7
library(MASS)
data(galaxies)
x <- galaxies
n <- length(x)          # 82

set.seed(42)
B <- 10000              # Anzahl Bootstrap-Stichproben

# Bootstrap: B-mal mit Zurücklegen aus x ziehen und Median berechnen
med_boot <- replicate(B, median(sample(x, size = n, replace = TRUE)))

median(x)               # Punktschätzung

# 95%-Perzentil-Intervall
quantile(med_boot, c(0.025, 0.975))

# Verteilung der Bootstrap-Mediane anschauen
hist(med_boot, breaks = 50, main = "Bootstrap-Verteilung des Medians",
     xlab = "Median (km/s)")
abline(v = median(x), col = "red", lwd = 2)
abline(v = quantile(med_boot, c(0.025, 0.975)), col = "blue", lty = 2, lwd = 2)

# Optional: Kontrolle mit dem Paket boot
library(boot)
b <- boot(x, statistic = function(d, i) median(d[i]), R = B)
boot.ci(b, conf = 0.95, type = c("perc", "basic"))



#####
#8
library(boot)

# a) Daten einlesen und Scatterplot
obj <- load("data/spatial.Rdata")
obj                          # Objektnamen anzeigen
d <- get(obj[1])             # ggf. anpassen, z.B. d <- spatial
str(d)                       # Spaltennamen prüfen (hier angenommen: A und B)

plot(d$A, d$B, pch = 19, xlab = "Test A", ylab = "Test B",
     main = "Räumliches Vorstellungsvermögen")
abline(lm(B ~ A, data = d), col = "red", lwd = 2)
cor(d$A, d$B)                # Punktschätzung

# b) Bootstrap: ganze Zeilen (Paare A,B) ziehen
kor <- function(daten, i) cor(daten$A[i], daten$B[i])

set.seed(42)
b <- boot(data = d, statistic = kor, R = 1000)
b                            # Original, Bias, Standardfehler

hist(b$t, breaks = 30, main = "Bootstrap-Verteilung der Korrelation",
     xlab = "Korrelationskoeffizient")
abline(v = b$t0, col = "red", lwd = 2)

# c) 90%-BCa-Konfidenzintervall
boot.ci(b, conf = 0.90, type = "bca")
