n_sim <- 100000

# Feste Zeiten
abfahrt_marseille <- as.POSIXct("2023-01-01 21:57", tz = "UTC")
fahrt_dauer_zug <- 11 * 60 # 11 Stunden in Minuten
ankunft_ohne_delay <- abfahrt_marseille + fahrt_dauer_zug * 60

# Exponentialverteilte Verspätung in Minuten (Exp mit Mean 44 Minuten)
exp_delay <- rexp(n_sim, rate = 1 / 44)

# Zusatzverspätung in 46% der Fälle (Normalverteilt mit mean 31, var 3 => sd = sqrt(3))
zusatz_delay <- ifelse(runif(n_sim) < 0.46, rnorm(n_sim, mean = 31, sd = sqrt(3)), 0)

# Gesamte Zugankunftszeit in Zürich in Minuten
total_delay_zug <- exp_delay + zusatz_delay
ankunft_zuerich <- abfahrt_marseille + (fahrt_dauer_zug + total_delay_zug) * 60

# Gehzeit + Wartezeit Tram (Uniform verteilt 0 - 10 Min) + Fahrzeit Tram (10 Min)
geh_warte_tram <- runif(n_sim, min = 0, max = 10)
fahrzeit_tram <- 10

# Gesamte Ankunftszeit an der ETH Haltestelle
total_ankunft_eth <- ankunft_zuerich + (geh_warte_tram + fahrzeit_tram) * 60

# Stichtzeit 09:55 Uhr am Verteidigungstag
deadline <- as.POSIXct("2023-01-02 09:55", tz = "UTC")

# Bestimmen, ob Serafina zu spät kommt
zu_spaet <- total_ankunft_eth > deadline

# Wahrscheinlichkeit berechnen
prob_zu_spaet <- mean(zu_spaet)

# Ergebnis auf 2 Dezimalstellen
round(prob_zu_spaet, 2)

