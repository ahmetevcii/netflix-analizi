Netflix İçerik Analizi
================

## Proje hakkında

Bu projede Netflix’teki film ve dizilerin yer aldığı veri seti R
(tidyverse) ile analiz edildi. Veri: [Kaggle - Netflix Movies and TV
Shows](https://www.kaggle.com/datasets/shivamb/netflix-shows) (8.807
kayıt, 12 sütun).

**Cevaplanan sorular:** film/dizi oranı, yıllara göre içerik, ülkeler,
türler, film süreleri, Türkiye’den içerikler.

## 1. Veri yükleme ve temizleme

``` r
df <- read_csv("data/netflix_titles.csv")

df_temiz <- df %>%
  distinct() %>%
  mutate(
    date_added   = mdy(str_trim(date_added)),
    yil_eklenen  = year(date_added),
    country      = replace_na(country, "Bilinmiyor"),
    director     = replace_na(director, "Bilinmiyor"),
    cast         = replace_na(cast, "Bilinmiyor"),
    sure_dakika  = if_else(type == "Movie", parse_number(duration), NA_real_),
    sezon_sayisi = if_else(type == "TV Show", parse_number(duration), NA_real_)
  ) %>%
  mutate(
    sure_dakika = if_else(type == "Movie" & is.na(sure_dakika) & str_detect(rating, "min"),
                          parse_number(rating), sure_dakika),
    rating = if_else(str_detect(rating, "min"), NA_character_, rating),
    rating = replace_na(rating, "Bilinmiyor")
  )
```

Yapılan temizlik işlemleri:

- `date_added` yazıdan tarihe çevrildi (10 kayıtta tarih yok).
- Eksik `director`, `cast`, `country` değerleri “Bilinmiyor” ile
  dolduruldu.
- `duration` sütunu film için dakika, dizi için sezon sayısı olarak
  ikiye ayrıldı.
- Süresi `rating` sütununa kaymış 3 film düzeltildi.

## 2. Film mi dizi mi?

``` r
df_temiz %>% count(type) %>% mutate(oran = round(n / sum(n) * 100, 1))
```

    ## # A tibble: 2 × 3
    ##   type        n  oran
    ##   <chr>   <int> <dbl>
    ## 1 Movie    6131  69.6
    ## 2 TV Show  2676  30.4

``` r
ggplot(df_temiz, aes(x = type, fill = type)) +
  geom_bar(show.legend = FALSE) +
  labs(title = "Netflix'te Film ve Dizi Sayısı", x = "", y = "Adet") +
  theme_minimal()
```

![](README_files/figure-gfm/tur-oran-1.png)<!-- -->

**Bulgu:** İçeriğin yaklaşık %70’i film (6.131), %30’u dizi (2.676).

## 3. Yıllara göre eklenen içerik

``` r
yillik <- df_temiz %>%
  filter(!is.na(yil_eklenen)) %>%
  count(yil_eklenen, type)

ggplot(yillik, aes(x = yil_eklenen, y = n, color = type)) +
  geom_line(linewidth = 1.2) +
  geom_point() +
  labs(title = "Yıllara Göre Netflix'e Eklenen İçerik",
       x = "Yıl", y = "Adet", color = "Tür") +
  theme_minimal()
```

![](README_files/figure-gfm/yillik-1.png)<!-- -->

**Bulgu:** Netflix’e en çok içerik 2019’da eklenmiş. Film sayısı 2019’da
zirve yapmış (1.424), sonraki yıllarda düşmüş. Dizi sayısı 2019 ve
2020’de en yüksek seviyede. 2015 öncesinde eklenen içerik çok azdı,
2016’dan sonra hızlı bir artış başladı. Veri seti 2021 Eylül’ünde
bittiği için 2021 yılı eksik, bu yıldaki düşüş gerçek bir düşüş olarak
yorumlanamaz.

## 4. En çok içeriğe sahip ülkeler

``` r
ulkeler <- df_temiz %>%
  separate_rows(country, sep = ",\\s*") %>%
  filter(country != "Bilinmiyor", country != "") %>%
  count(country, sort = TRUE) %>%
  slice_head(n = 10)

ggplot(ulkeler, aes(x = reorder(country, n), y = n)) +
  geom_col(fill = "firebrick") +
  coord_flip() +
  labs(title = "En Çok İçeriğe Sahip 10 Ülke", x = "", y = "Adet") +
  theme_minimal()
```

![](README_files/figure-gfm/ulkeler-1.png)<!-- -->

**Bulgu:** ABD açık ara birinci, ardından Hindistan ve Birleşik Krallık
geliyor. *Not: Birden fazla ülkeyle üretilen içerik her ülkeye ayrı
sayıldığı için toplam, kayıt sayısını geçer.*

## 5. En yaygın türler

``` r
turler <- df_temiz %>%
  separate_rows(listed_in, sep = ",\\s*") %>%
  count(listed_in, sort = TRUE) %>%
  slice_head(n = 10)

ggplot(turler, aes(x = reorder(listed_in, n), y = n)) +
  geom_col(fill = "steelblue") +
  coord_flip() +
  labs(title = "En Yaygın 10 Tür", x = "", y = "Adet") +
  theme_minimal()
```

![](README_files/figure-gfm/turler-1.png)<!-- -->

**Bulgu:** En yaygın tür International Movies (2.752), ardından Dramas
(2.427) ve Comedies (1.674) geliyor. Bir içerik birden fazla türde
listelendiği için sayılar toplamda kayıt sayısını geçer.

## 6. Film süreleri

``` r
filmler <- df_temiz %>% filter(type == "Movie")
summary(filmler$sure_dakika)
```

    ##    Min. 1st Qu.  Median    Mean 3rd Qu.    Max. 
    ##    3.00   87.00   98.00   99.56  114.00  312.00

``` r
ggplot(filmler, aes(x = sure_dakika)) +
  geom_histogram(binwidth = 10, fill = "darkgreen", color = "white") +
  labs(title = "Film Sürelerinin Dağılımı", x = "Dakika", y = "Film sayısı") +
  theme_minimal()
```

![](README_files/figure-gfm/sure-1.png)<!-- -->

**Bulgu:** Filmlerin çoğu 90-110 dakika civarında toplanıyor (medyan 98,
ortalama 99,6). Dağılım hafif sağa çarpık: 150 dakikayı aşan az sayıda
uzun film var, en uzunu 312 dakika.

## 7. Türkiye’den içerikler

``` r
turkiye <- df_temiz %>% filter(str_detect(country, "Turkey"))

nrow(turkiye)
```

    ## [1] 113

``` r
turkiye %>% count(type)
```

    ## # A tibble: 2 × 2
    ##   type        n
    ##   <chr>   <int>
    ## 1 Movie      83
    ## 2 TV Show    30

``` r
turkiye %>%
  select(title, type, release_year, listed_in) %>%
  slice_head(n = 15)
```

    ## # A tibble: 15 × 4
    ##    title                                        type    release_year listed_in  
    ##    <chr>                                        <chr>          <dbl> <chr>      
    ##  1 Resurrection: Ertugrul                       TV Show         2018 Internatio…
    ##  2 The Gift                                     TV Show         2021 Internatio…
    ##  3 Have You Ever Seen Fireflies? - Theatre Play Movie           1999 Dramas, In…
    ##  4 Fatma                                        TV Show         2021 Internatio…
    ##  5 Among Family                                 Movie           2017 Comedies, …
    ##  6 Dedemin Fisi                                 Movie           2016 Comedies, …
    ##  7 Deliha                                       Movie           2014 Comedies, …
    ##  8 Düğün Dernek                                 Movie           2013 Comedies, …
    ##  9 Dügün Dernek 2: Sünnet                       Movie           2015 Comedies, …
    ## 10 G.O.R.A                                      Movie           2004 Action & A…
    ## 11 Hayat Öpücügü                                Movie           2015 Comedies, …
    ## 12 Kara Bela                                    Movie           2015 Comedies, …
    ## 13 Kocan Kadar Konus                            Movie           2015 Comedies, …
    ## 14 Kocan Kadar Konus 2: Dirilis                 Movie           2016 Comedies, …
    ## 15 My Travel Buddy                              Movie           2017 Comedies, …

**Bulgu:** Türkiye’nin yer aldığı 113 içerik var: 83 film ve 30 dizi. Bu
sayıya ortak yapımlar da dahil.

## Kullanılan araçlar

R, tidyverse (dplyr, ggplot2, tidyr, readr), lubridate, R Markdown
