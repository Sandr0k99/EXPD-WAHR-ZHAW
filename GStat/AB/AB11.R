#####
# Aufgabe 1: Wärmepumpen

# a) Einseitiger Binomialtest (H0: p = 0.5, H1: p < 0.5)
binom.test(x = 15, n = 50, p = 0.5, alternative = "less")
# p-Wert ca. 0.0033 < 0.05, also signifikant

# Alternativ direkt:
pbinom(15, size = 50, prob = 0.5)


# d) Simulation zu c)
set.seed(123)
n_sim     <- 10000
n_filial  <- 10
n_verkauf <- 50
p0        <- 0.5
alpha     <- 0.05

signifikant <- logical(n_sim)

for (i in 1:n_sim) {
  abos <- rbinom(n_filial, size = n_verkauf, prob = p0)  # Abos aller 10 Filialen
  schlechteste <- min(abos)                              # schlechteste Filiale
  p_wert <- binom.test(schlechteste, n_verkauf, p = p0,
                       alternative = "less")$p.value
  signifikant[i] <- p_wert < alpha
}

mean(signifikant)   # Anteil der zu Unrecht beschuldigten Filialen


# Kontrolle (theoretisch):
k_krit <- max(which(pbinom(0:n_verkauf, n_verkauf, p0) <= alpha)) - 1  # = 18
1 - (1 - pbinom(k_krit, n_verkauf, p0))**n_filial                      # ca. 0.28


#####
# Aufgabe 2: Kükengewicht
data(chickwts)
str(chickwts)

# a) Boxplots
boxplot(weight ~ feed, data = chickwts,
        xlab = "Futtersorte", ylab = "Gewicht (g)",
        main = "Kükengewicht nach Futtersorte", col = "lightblue")
tapply(chickwts$weight, chickwts$feed, median)

# b) Paarweise t-Tests ohne Korrektur
pairwise.t.test(chickwts$weight, chickwts$feed,
                p.adjust.method = "none", pool.sd = FALSE)

# c) mit Bonferroni-Korrektur
pairwise.t.test(chickwts$weight, chickwts$feed,
                p.adjust.method = "bonferroni", pool.sd = FALSE)

# d) mit Holm-Korrektur
pairwise.t.test(chickwts$weight, chickwts$feed,
                p.adjust.method = "holm", pool.sd = FALSE)

# Übersicht: Anzahl signifikanter Vergleiche
p_roh <- pairwise.t.test(chickwts$weight, chickwts$feed,
                         p.adjust.method = "none", pool.sd = FALSE)$p.value
p_roh <- p_roh[!is.na(p_roh)]
c(ohne       = sum(p_roh < 0.05),
  bonferroni = sum(p.adjust(p_roh, "bonferroni") < 0.05),
  holm       = sum(p.adjust(p_roh, "holm") < 0.05))


#####
# Aufgabe 3: Lieferantenwechsel
load("isolier.Rdata")
ls()            # Name des geladenen Objekts anzeigen
str(isolier)    # Struktur anschauen (Name ggf. anpassen!)

daten <- isolier          # <- hier ggf. den richtigen Objektnamen einsetzen

# Falls Wide-Format (eine Spalte pro Lieferant, 10 Zeilen):
fehler_total <- colSums(daten)
# Falls Long-Format (Spalten z.B. "anzahl" und "lieferant"):
# fehler_total <- tapply(daten$anzahl, daten$lieferant, sum)

fehler_total
fehler_total / 10       # mittlere Fehler pro m^2

# b) Poisson-Tests ohne Korrektur
# H0: lambda = 7 pro m^2, H1: lambda < 7 (weniger Fehler = besser)
p_werte <- sapply(fehler_total, function(x)
  poisson.test(x, T = 10, r = 7, alternative = "less")$p.value)
round(p_werte, 4)
p_werte < 0.05

# c) Mit Korrektur für multiples Testen
p_bonf <- p.adjust(p_werte, method = "bonferroni")
p_holm <- p.adjust(p_werte, method = "holm")
round(cbind(roh = p_werte, bonferroni = p_bonf, holm = p_holm), 4)
p_holm < 0.05

# Zusatz: kritische Werte (Summe der Fehler auf 10 m^2, unter H0 ~ Pois(70))
qpois(0.05, 70) - 1      # ohne Korrektur: signifikant, wenn Summe <= diesem Wert
qpois(0.05/5, 70) - 1    # mit Bonferroni

#####
# Aufgabe 4: Simulation von p-Werten beim t-Test
set.seed(1)

# Funktion: gibt n_sim p-Werte zurück
sim_p <- function(n, mu, n_sim = 10000) {
  replicate(n_sim, t.test(rnorm(n, mean = mu, sd = 1), mu = 0)$p.value)
}

# a) H0 gilt: mu = 0, n = 10
p0 <- sim_p(n = 10, mu = 0)
hist(p0, breaks = 20, main = "p-Werte unter H0 (mu = 0, n = 10)",
     xlab = "p-Wert", col = "lightblue")
mean(p0 < 0.05)

# b) H0 gilt nicht, n = 10
p01 <- sim_p(n = 10, mu = 0.1)
p1  <- sim_p(n = 10, mu = 1)

par(mfrow = c(1, 2))
hist(p01, breaks = 20, main = "mu = 0.1, n = 10", xlab = "p-Wert", col = "lightblue")
hist(p1,  breaks = 20, main = "mu = 1, n = 10",   xlab = "p-Wert", col = "lightblue")
par(mfrow = c(1, 1))

mean(p01 < 0.05)
mean(p1  < 0.05)

# c) gleiches mit n = 100
p01_100 <- sim_p(n = 100, mu = 0.1)
p1_100  <- sim_p(n = 100, mu = 1)

par(mfrow = c(1, 2))
hist(p01_100, breaks = 20, main = "mu = 0.1, n = 100", xlab = "p-Wert", col = "lightblue")
hist(p1_100,  breaks = 20, main = "mu = 1, n = 100",   xlab = "p-Wert", col = "lightblue")
par(mfrow = c(1, 1))

mean(p01_100 < 0.05)
mean(p1_100  < 0.05)

# Kontrolle mit der exakten Macht
power.t.test(n = 10,  delta = 0.1, sd = 1, type = "one.sample")$power
power.t.test(n = 10,  delta = 1,   sd = 1, type = "one.sample")$power
power.t.test(n = 100, delta = 0.1, sd = 1, type = "one.sample")$power
power.t.test(n = 100, delta = 1,   sd = 1, type = "one.sample")$power
