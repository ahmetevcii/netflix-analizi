install.packages(c("tidyverse", "lubridate"))

library(tidyverse)
library(lubridate)

df <- read_csv("data/netflix_titles.csv")

head(df)
glimpse(df)
colSums(is.na(df))