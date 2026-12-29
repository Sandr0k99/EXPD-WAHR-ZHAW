#####
#1
# Daten einlesen
sodium <- readRDS("data/sodium.rds")

# Deskriptive Statistik
summary(sodium)
sd(sodium)
length(sodium)

# Normalverteilung prüfen
library(car)
qqPlot(sodium)

# Einstichproben-t-Test (zweiseitig, alpha = 0.01) mit 99%-Konfidenzintervall
res <- t.test(sodium, mu = 1500, alternative = "two.sided", conf.level = 0.99)
res

# Testentscheidung über den p-Wert
res$p.value < 0.01

# Testentscheidung über das KI (TRUE = 1500 liegt ausserhalb, also H0 verwerfen)
res$conf.int
!(1500 >= res$conf.int[1] & 1500 <= res$conf.int[2])


#####
#2
# a) Vierfeldertafel
tab <- matrix(c(12, 18,
                21,  9),
              nrow = 2, byrow = TRUE,
              dimnames = list(Variante = c("A", "B"),
                              Registriert = c("ja", "nein")))
tab

# Registrierungsanteile pro Variante (zeilenweise)
prop.table(tab, margin = 1)

# b)
# H₀: p_A = p_B
# Hi: p_A =! p_B

# c) Test auf gleiche Anteile (alpha = 0.05)
prop.test(tab)

# d) Exakter Test nach Fisher
fisher.test(tab)
# fisher test besser bei kleinen Stichproben, da dieser exakt aus der hypergeometrischen verteilung kommt und keine approximation ist

# p-Werte direkt vergleichen
prop.test(tab)$p.value
fisher.test(tab)$p.value
# * Ein Odds Ratio von 1 bedeutet: gleiche Chancen in beiden Gruppen, also kein Unterschied.
# * Enthält das Intervall den Wert 1, ist „kein Unterschied“ mit den Daten vereinbar, und H₀ kann nicht verworfen werden.
# * Enthält es die 1 nicht, ist der Unterschied signifikant. Weil hier p < 0.05 ist, solltest du im Output ein Intervall sehen,
#   das ganz unter 1 liegt. Das heisst, die Registrierungschance ist bei A tiefer als bei B.


#####
#4
# Daten laden (enthält x und y)
load("data/blutdruck.Rdata")     # oder: load(file.choose())
x <- blutdruck$x
y <- blutdruck$y

# Deskriptiv
mean(x); mean(y)
sd(x);   sd(y)
boxplot(x, y, names = c("Kalzium", "Placebo"), ylab = "Abnahme Blutdruck")

# Normalverteilung grob prüfen
par(mfrow = c(1, 2))
qqnorm(x, main = "Kalzium"); qqline(x)
qqnorm(y, main = "Placebo"); qqline(y)
par(mfrow = c(1, 1))

#H₀: μ_x = μ_y (Kalzium führt zu keiner grösseren Abnahme)
#H₁: μ_x > μ_y (die Blutdruckabnahme ist mit Kalzium grösser)

# Ungepaarter t-Test, einseitig (x > y), alpha = 0.05
t.test(x, y, alternative = "greater", paired = F, var.equal = T)


#####
#5
# Daten laden und nachsehen, wie die Objekte heissen
load("data/hals.Rdata")     # oder: load(file.choose())
ls()
str(get(ls()[1]))      # Struktur ansehen

vorher <- hals$Before
nachher <- hals$After

# Differenzen
d <- nachher - vorher
summary(d); mean(d); sd(d)

# Normalverteilung der Differenzen prüfen
qqnorm(d); qqline(d)
# library(car)
qqPlot(d)

# Gepaarter t-Test, zweiseitig, alpha = 0.01 (mit 99%-KI)
t.test(nachher, vorher, paired = TRUE, alternative = "two.sided", conf.level = 0.99)

# gleichwertig: Einstichproben-t-Test auf die Differenzen
t.test(d, mu = 0, conf.level = 0.99)
