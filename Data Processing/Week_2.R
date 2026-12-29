#####
# A2
# a)
library(stringr)
str_c(words,collapse="+")

# c)
str_subset(string=words,pattern='^[aeiou]')
str_subset(string=words,pattern= '[aeiou]',negate=T)
str_subset(string=words,pattern= '[^e](ed)$')
str_subset(string=words,pattern= 'i(ng|se)$')

# d)
length(str_subset(stringr::words,"cei|[^c]ie"))
length(str_subset(stringr::words, "cie|[^c]ei"))

# e)
str_subset(words, "q[^u]")

# f)
imdb_urls <- c(
  "https://www.imdb.com/title/tt6751668/?ref_=hm_fanfav_tt_4_pd_fp1",
  "https://www.imdb.com/title/tt0260991/",
  "www.imdb.com/title/tt7282468/reviews",
  "https://m.imdb.com/title/tt4768776/"
)

str_extract(string = imdb_urls, pattern = 'tt\\d{7}')


#####
# A3
filenames <- c( 'S123.P2.C10_20120621_213422.jpg',
                'S10.P1.C1_20120622_050148.jpg',
                'S187.P2.C2_20120702_023501.jpg')

#####
# A4
library(readxl)
library(dplyr)
dat<-read_excel('./data/bad-table-psych.xlsx',skip=2,n_max=12)

cleanNames <- function(df)
{
  df |> rename_all(str_squish) |>
    rename_all(tolower) |>
    rename_all( \(x){str_c( 'x', 1:length(x),'_',x) }) |> # nur als Sicherheit
    rename_all( ~ str_replace_all(.x, '[:space:]+', '_') ) |>
    rename_all( ~ str_replace_all(.x, '[:punct:]+', '_') ) |>
    rename_all( ~ str_remove_all(.x, '[:punct:]+$') ) |>
    rename_all( ~ str_replace_all(.x, 'ä', 'ae') ) |>
    rename_all( ~ str_replace_all(.x, 'ü', 'ue') ) |>
    rename_all( ~ str_replace_all(.x, 'ö', 'oe') ) |>
    rename_all( ~ str_remove_all(.x, '^x\\d+_') ) |>
    rename_all(~ case_when(str_detect(.x, '^\\d') ~ str_c('x', .x), TRUE ~ .x))
}
cleanNames(dat) |>
  names()


#####
# A6
# a)
library(babynames)
library(tidyr)
babynames |>
  group_by(name, sex) |>
  summarise(number = n()) |>
  arrange(desc(number))-> gby

# b)
gby |> filter(str_detect(name, 'shine'))

# c)
gby |> filter(str_detect(name, '[aeiouAEIOU]{4}'))

# d)
who|>select(1:4,matches('f2534'))|>
  filter(str_detect(country, '([a-z])\\1'))|> #länder mit doppelbuchstaben
  slice_sample(n=10)











