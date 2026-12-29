#####
#A2
library(dplyr)

# Spalten die mit h starten und e enthalten
starwars |>
  select(starts_with('h') & contains('e'))

# Spalten vom Typ Int oder mit color enden
starwars|>
  select(where(is.integer)|ends_with('color'))

# Kategorische var erstellen
starwars|>
  mutate(class=case_when(
    height<100~"below100",#~=then
    height>200~"above200",
    TRUE~"between"),
    class=factor(class,
                 levels=c("below100","between","above200"),
                 ordered=T))|>pull(class)

# Alle werte in grossbuchstaben umwandeln
starwars|>
  mutate(across(.cols=where(is.character),toupper))

# num Spalten standardisieren
starwars|>
  mutate(across(.cols=where(is.numeric),
                .f=\(x){(x-mean(x,na.rm=TRUE))/sd(x,na.rm=T)}))



#####
#A3
library(readr)
library(tidyr)
library(stringr)
library(ggplot2)

dataPath <- "./Data/exercises_fish.csv"
fish_df <- read_csv(file = dataPath)

#spalten untersuchen
slice_head(fish_df, n = 3)
glimpse(fish_df)

#spalten transformieren
fish_df <- read_csv(file = dataPath,
                    col_types = cols(
                      salmon_id = col_integer(),
                      `common_name-size` = col_factor(),
                      variable = col_factor(),
                      value = col_double()))
fish_df

slice_head(fish_df, n = 3)
glimpse(fish_df)

# b) seperated column into 2 cols
fish_df |>
  separate(`common_name-size`, sep = " - ", into=c("name", "age"), remove=TRUE) |>
  pivot_wider(names_from = variable, values_from = value)-> fish_df
fish_df

# c) tibble aus steadhead fische
fish_df |>
  filter(name == 'Steelhead') |>
  select(age, IGF1_ng_ml)

# d) alle die mit s starten ohne die eine Spalte ud sortieren
fish_df|>
  filter(str_starts(name,'S')) |>
  select(-IGF1_ng_ml)|>
  arrange(name,desc(length_mm))

# e)
fish_df|>
  group_by(age)|>filter(rank(length_mm)<=5)|>
  summarise(meanLength=mean(length_mm),
            varLength=var(length_mm,na.rm=T),
            n=n())

# f)
fish_df|>
  filter(age=='yearling')|>
  group_by(name)|>
  mutate(length_zscore=scale(length_mm))|>
  ggplot(aes(x=name,y=length_zscore))+
  geom_boxplot(fill=c('gold','darkorange'))






#####
# A4
# b) Objekttyp herausfinden und als tibble convertieren
is(mtcars)

mtcars<-tibble::as_tibble(mtcars)
mtcars

# c) wenger als 100 hp
mtcars |>
  filter(hp<100)|>
  summarise(n=n())

# d) 2 spalten entfernen
mtcars |>
  select(-gear,-carb) -> dat
dat

# e) sortieren
mtcars|>
  arrange(desc(cyl),desc(hp))->dat
dat

# f) umbenennen
mtcars|>
  rename(power=hp)->dat
dat

#####
# A5
# a) neue spalte erstellen
mtcars|>
  mutate(liters_100km=235.2146/mpg)|>
  select(-mpg)|>
  slice_head(n=3) #Darstellung der ersten drei Zeilen

# b) kat var erstellen
mtcars|>
  mutate(type=case_when(qsec>20~'fast',
                        qsec<16~'slow',
                        TRUE~'normal'),
         type=factor(type,levels=c('slow','normal','fast'),ordered=T))->dat
dat$type

# c) grouping und berechnen
mtcars|>
  mutate(liters_100km=235.2146/mpg,
         type=case_when(qsec > 20~'fast',qsec<16~'slow',
                        TRUE~'normal'),
         type=factor(
           type,
           levels=c('slow','normal','fast'),
           ordered=T))|>
  select(-mpg)|>
  group_by(type)|>
  summarise(n=n(),
            mean_hp=mean(hp),
            mean_liters_100km=mean(liters_100km),
            mad_liters_100km=mad(liters_100km))


#####
# A6

install.packages('nycflights13')
library(nycflights13)
data('flights')

?flights

# b) wie viele Flüge pro Flughafen
flights |>
  group_by(origin) |>
  summarise(n = n())

# c)
flights |>
  group_by(origin, month) |>
  summarise(n = n())


# d) am längsten in der luft
flights |>
  group_by(carrier) |>
  summarise(tot_air_time = sum(air_time, na.rm = T)) |>
  filter(tot_air_time == max(tot_air_time))

# e) im mittel am schnellsten
flights |>
  mutate(speed = distance / air_time) |>
  group_by(carrier) |>
  summarise(mean_speed = mean(speed, na.rm = T)) |>
  filter(mean_speed == max(mean_speed))

# f)
flights|>
  filter(arr_delay>0)|>#> 0 =Verspätung
  group_by(carrier)|>
  summarise(average_arr_delay=mean(arr_delay,na.rm=TRUE))|>
  arrange(desc(average_arr_delay))

#NeinesgibtkeinenZusammenhangzwischenAnkunftsverspätungundFlugzeit.
#Achtung:Korrelationdarfnurgerechnetwerden,wennScatterplotangeschautwurde
flights|>
  filter(arr_delay>0&dep_delay>0)|>
  group_by(carrier)|>
  summarise(r=cor(arr_delay,air_time,method='spearman'),n=n())|>
  arrange(desc(r))

flights|>
  filter(arr_delay>0&dep_delay>0)|>
  group_by(dest,carrier)|>
  summarise(average_arr_delay=mean(arr_delay,na.rm=TRUE),
            average_air_time=mean(air_time,na.rm=TRUE),
            average_dep_delay=mean(dep_delay,na.rm=TRUE))->dat

dat|>ggplot(aes(x=average_arr_delay,y=average_air_time))+
  geom_point(aes(size=average_dep_delay,color=carrier))

#AberesgibteinenklarenZusammenhangzwischenAbflugs-undAnkunftsverspätung.
dat|>ggplot(aes(x=average_arr_delay,y=average_dep_delay))+
  geom_point(aes(size=average_air_time,color=carrier))





#####
# A7

# a) join dataset
flights |>
  left_join(airports, by = c("dest" = "faa")) |> # Namen der Zielflughafen
  left_join(weather, by = c('origin', 'time_hour')) |> # weatdher daten hinzufügen
  group_by(name) |>
  summarise(n_precip = sum(precip > 0, na.rm =T), n_flights = n()) |>
  mutate(freq_precip = n_precip/n_flights ) |>
  slice_max(freq_precip)
