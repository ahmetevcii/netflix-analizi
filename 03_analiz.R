library(tidyverse)
library(lubridate)

# 02_temizleme.R'ı çalıştırdığını varsayıyoruz (df_temiz hazır olmalı)

# 1) Süresi boş filmlere bak
df_temiz %>%
  filter(type == "Movie", is.na(sure_dakika)) %>%
  select(title, rating, duration)

# 2) rating sütununda "min" yazan satırlar süre olmalı, düzeltelim
df_temiz <- df_temiz %>%
  mutate(
    sure_dakika = if_else(type == "Movie" & is.na(sure_dakika) & str_detect(rating, "min"),
                          parse_number(rating), sure_dakika),
    rating = if_else(str_detect(rating, "min"), NA_character_, rating),
    rating = replace_na(rating, "Bilinmiyor")
  )

# Kontrol
sum(is.na(df_temiz$sure_dakika[df_temiz$type == "Movie"]))
table(df_temiz$rating)

# 3) Temiz veriyi kaydet
dir.create("data", showWarnings = FALSE)
write_csv(df_temiz, "data/netflix_temiz.csv")

# 4) Soru 1: Film mi dizi mi daha çok?
df_temiz %>% count(type) %>% mutate(oran = round(n / sum(n) * 100, 1))

ggplot(df_temiz, aes(x = type, fill = type)) +
  geom_bar(show.legend = FALSE) +
  labs(title = "Netflix'te Film ve Dizi Sayısı", x = "", y = "Adet") +
  theme_minimal()

# Soru 2: Yıllara göre eklenen içerik
yillik <- df_temiz %>%
  filter(!is.na(yil_eklenen)) %>%
  count(yil_eklenen, type)

ggplot(yillik, aes(x = yil_eklenen, y = n, color = type)) +
  geom_line(linewidth = 1.2) +
  geom_point() +
  labs(title = "Yıllara Göre Netflix'e Eklenen İçerik",
       x = "Yıl", y = "Adet", color = "Tür") +
  theme_minimal()

# Soru 3: En çok içerik üreten ülkeler
ulkeler <- df_temiz %>%
  separate_rows(country, sep = ",\\s*") %>%
  filter(country != "Bilinmiyor", country != "") %>%
  count(country, sort = TRUE) %>%
  slice_head(n = 10)

ulkeler

ggplot(ulkeler, aes(x = reorder(country, n), y = n)) +
  geom_col(fill = "firebrick") +
  coord_flip() +
  labs(title = "En Çok İçeriğe Sahip 10 Ülke", x = "", y = "Adet") +
  theme_minimal()

dir.create("grafikler", showWarnings = FALSE)

# En yaygın türler
turler <- df_temiz %>%
  separate_rows(listed_in, sep = ",\\s*") %>%
  count(listed_in, sort = TRUE) %>%
  slice_head(n = 10)

turler

g_tur <- ggplot(turler, aes(x = reorder(listed_in, n), y = n)) +
  geom_col(fill = "steelblue") +
  coord_flip() +
  labs(title = "En Yaygın 10 Tür", x = "", y = "Adet") +
  theme_minimal()
g_tur
ggsave("grafikler/turler.png", g_tur, width = 8, height = 5)

# Film süre dağılımı
filmler <- df_temiz %>% filter(type == "Movie")

summary(filmler$sure_dakika)

g_sure <- ggplot(filmler, aes(x = sure_dakika)) +
  geom_histogram(binwidth = 10, fill = "darkgreen", color = "white") +
  labs(title = "Film Sürelerinin Dağılımı", x = "Dakika", y = "Film sayısı") +
  theme_minimal()
g_sure
ggsave("grafikler/film_sureleri.png", g_sure, width = 8, height = 5)

# Türkiye'den içerikler
turkiye <- df_temiz %>%
  filter(str_detect(country, "Turkey"))

nrow(turkiye)
turkiye %>% count(type)

turkiye %>%
  select(title, type, release_year, listed_in) %>%
  slice_head(n = 15)

# Yıla göre toplam eklenen içerik
df_temiz %>%
  filter(!is.na(yil_eklenen)) %>%
  count(yil_eklenen, sort = TRUE) %>%
  slice_head(n = 5)

# Yıl ve türe göre
df_temiz %>%
  filter(!is.na(yil_eklenen)) %>%
  count(yil_eklenen, type) %>%
  arrange(desc(n)) %>%
  slice_head(n = 6)


df_temiz %>%
  filter(!is.na(yil_eklenen)) %>%
  count(yil_eklenen, sort = TRUE) %>%
  slice_head(n = 5)