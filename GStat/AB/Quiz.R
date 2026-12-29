#####
#1
load("data/simDat.rda")          # lädt das Objekt simDat

# a) Robuster Schätzer für sigma
sigma_hat <- IQR(simDat) / 1.34898
sigma_hat

# b) 84%-Bootstrap-KI (Perzentil-Methode), 10000 Stichproben
set.seed(759)
n <- length(simDat)
B <- 10000
sigma_boot <- numeric(B)
for (i in 1:B) {
  x_star <- sample(simDat, n, replace = TRUE)
  sigma_boot[i] <- IQR(x_star) / 1.34898
}

alpha <- 1 - 0.84
quantile(sigma_boot, c(alpha/2, 1 - alpha/2))   # 8%- und 92%-Quantil


#####
#2
load("data/schraubenlaengen.rda")
ls()                        # zeigt den Namen des geladenen Objekts

x <- schraubenlaengen       # ggf. an den Namen aus ls() anpassen
length(x)                   # sollte 159 ergeben

# a) 98%-Konfidenzintervall (t-Intervall, Varianz unbekannt)
t.test(x, conf.level = 0.98)$conf.int

# b) Punktschätzer
mean(x)                     # Erwartungswert
sd(x)                       # Standardabweichung (mit n-1)




#####
#3
load("data/stichprobe_dichte.rda")
ls()                                  # Name des Objekts prüfen
x <- stichprobe_dichte                # ggf. anpassen
length(x)                             # sollte 250 sein

# Negative Log-Likelihood
negLogLik <- function(theta) {
  -sum(log(theta) + (theta - 1) * log(x))
}

fit <- optim(par = 1, fn = negLogLik, method = "BFGS")
fit$par                               # ML-Schätzer für theta

# Kontrolle mit der analytischen Lösung
-length(x) / sum(log(x))




#####
set.seed(759)                 # beliebig, da kein Seed vorgegeben
B <- 10000
n <- 5
S1 <- numeric(B)
S2 <- numeric(B)
for (i in 1:B) {
  x <- rlnorm(n, meanlog = 1, sdlog = 1)
  S1[i] <- mean(log(x))
  S2[i] <- log(mean(x))
}

# a) Erwartungswerte
mean(S1)
mean(S2)

# c) Stichprobenvarianzen
var(S1)
var(S2)
