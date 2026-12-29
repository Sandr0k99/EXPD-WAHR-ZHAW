#####
# 1

load("data/p_werte.rda")

p <- c(p_werte)
bon <- p.adjust(p, method = "bonferroni")
sum(bon < 0.05) # Ergebnis = 2

#####
# 2
load("data/marktforschungtabelle.rda")

test <- chisq.test(marktforschungtabelle[1:2,1:2])
test
test$expected


#####
# 7
load("data/pilze.rda")

behandelt   <- pilze$Gewicht[pilze$Behandelt]
unbehandelt <- pilze$Gewicht[!pilze$Behandelt]

qqnorm(behandelt)
qqline(behandelt) # liegt die linie ungefähr auf den Punkten -> t-Test
# standardabweichung bekannt z-Test
# Wilcoxon-Test nur wenn Daten schief verteilt
t.test(behandelt, unbehandelt, alternative = "greater")

#####
# 8
load("data/kaffeepulver.rda")
a <- kaffeepulver[,1]
b <- kaffeepulver[,2]

qqnorm(a)
qqline(a)

t.test(a,b,var.equal = TRUE) #var.equal = TRUE weil es steht mit derselben varaianz


#####
# 9
load("data/testscores.rda")

vorher <- testscores$Vorher
nachher <- testscores$Nachher
diff <- vorher - nachher

qqnorm(diff)
qqline(diff)

wilcox.test(vorher, nachher, paired = T, alternative = "less")
# less bezieht sich auf erste variable. Also ob vorher die scores kleiner waren -> wir wollen ja rausfinden ob sie sich vergrössert haben





