library(tidyverse)
library(lubridate)

df <- read_csv("data/netflix_titles.csv")

# Eksik duration ve rating satırlarına bakalım
df %>% filter(is.na(duration) | is.na(rating)) %>%
  select(title, type, rating, duration)

# Temizleme
df_temiz <- df %>%
  distinct() %>%
  mutate(
    date_added   = mdy(str_trim(date_added)),
    yil_eklenen  = year(date_added),
    ay_eklenen   = month(date_added, label = TRUE),
    country      = replace_na(country, "Bilinmiyor"),
    director     = replace_na(director, "Bilinmiyor"),
    cast         = replace_na(cast, "Bilinmiyor"),
    sure_dakika  = if_else(type == "Movie", parse_number(duration), NA_real_),
    sezon_sayisi = if_else(type == "TV Show", parse_number(duration), NA_real_)
  )

# Kontrol
glimpse(df_temiz)
colSums(is.na(df_temiz))
nrow(df_temiz)