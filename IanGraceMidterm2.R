---
title: "Midterm 2"
author: Ian Grace 
output: html_document
---
  
  ```{r setup, message=FALSE, warning=FALSE}
library(tidyverse)
library(maps)       
library(readxl)      
library(tidytext) 
library(dplyr)
library(textdata)   
library(wordcloud)
library(gridExtra)
library(tidyr)
library(ggplot2)
library(stringr)

#Problem 1

milk_prod <- readr::read_csv("https://raw.githubusercontent.com/mahsaashouri/STA309-Dataset/main/Milk-Production-Consumption/milk-production-tonnes.csv")

milk_cons <- readr::read_csv("https://raw.githubusercontent.com/mahsaashouri/STA309-Dataset/main/Milk-Production-Consumption/per-capita-milk-consumption.csv")

names(milk_prod)
names(milk_cons)

milk_prod_clean <- milk_prod %>%
  rename(
    country = Entity,
    year = Year,
    production_tonnes = "Milk Production (tonnes)"
  ) %>%
  filter(!is.na(production_tonnes))

milk_cons_clean <- milk_cons %>%
  rename(
    country = Entity,
    year = Year,
    cons_kg_per_person = "Milk consumption (kilograms per year per capita)"
  ) %>%
  filter(!is.na(cons_kg_per_person))

milk_prod_clean <- milk_prod_clean %>% filter(country != "World")
milk_cons_clean <- milk_cons_clean %>% filter(country != "World")

map_year <- 2003

prod_2003 <- milk_prod_clean %>%
  filter(year == map_year)

cons_2003 <- milk_cons_clean %>%
  filter(year == map_year)
world_map <- map_data("world")
prod_map_data <- world_map %>%
  left_join(prod_2003, by = c("region" = "country"))

graph1 <- ggplot(prod_map_data, aes(x = long, y = lat, group = group, fill = production_tonnes)) +
  geom_polygon(color = "white", size = 0.1) +
  scale_fill_viridis_c(option = "plasma", na.value = "grey90") +
  theme_minimal() +
  labs(
    title = paste("Milk Production by Country in", map_year),
    fill = "Tonnes",
    caption = "Gray countries have missing data."
  ) 

cons_map_data <- world_map %>%
  left_join(cons_2003, by = c("region" = "country"))

graph2 <- ggplot(cons_map_data, aes(x = long, y = lat, group = group, fill = cons_kg_per_person)) +
  geom_polygon(color = "white", size = 0.1) +
  scale_fill_viridis_c(option = "magma", na.value = "grey90") +
  theme_minimal() +
  labs(
    title = paste("Per Capita Milk Consumption in", map_year),
    fill = "kg per person",
    caption = "Per capita milk consumption by country"
  ) 

prod_global <- milk_prod_clean %>%
  group_by(year) %>%
  summarize(global_prod_tonnes = sum(production_tonnes, na.rm = TRUE)) %>%
  filter(year >= 2000)   

graph3 <- ggplot(prod_global, aes(x = year, y = global_prod_tonnes / 1e9)) +
  geom_line(size = 1) +
  theme_minimal() +
  labs(
    title = "Milk Production Over Time (2000 - Present)",
    subtitle = "Total production across all countries",
    x = "Year",
    y = "Production (B tonnes)"
  )

prod_cons_2003 <- prod_2003 %>%
  inner_join(cons_2003, by = c("country", "year"))

graph4 <- ggplot(prod_cons_2003,
       aes(x = production_tonnes / 1e6, y = cons_kg_per_person)) +
  geom_point(alpha = 0.7) +
  geom_smooth(method = "lm", se = FALSE) +
  theme_minimal() +
  labs(
    title = paste("Milk Production vs Consumption Per Capita", map_year),
    x = "Milk production (M tonnes)",
    y = "Per capita milk consumption ",
    caption = "Shows whether major countries also consume more per person."
  )

grid.arrange(
  graph1,
  graph2,
 graph3,
  graph4,
  ncol = 2
)

#Problem 2

genius <- read_excel("Downloads/Taylor_Swift_Genius_Data.xlsx")
spotify <- read_excel("Downloads/Taylor_Swift_Spotify_Data.xlsx")
words   <- read_excel("Downloads/Taylor_Swift_Words_Data.xlsx")

album1 <- "Red"
album2 <- "1989"
albums_to_use <- c(album1, album2)

data("stop_words")

lyrics_words <- genius %>%
  filter(Album %in% albums_to_use) %>%
  select(Album, `Song Name`, Lyrics) %>%
  unnest_tokens(word, Lyrics) %>%    
  anti_join(stop_words, by = "word")

word_counts_album <- lyrics_words %>%
  count(Album, word, sort = TRUE)

red_words <- word_counts_album %>%
  filter(Album == album1)

album1989_words <- word_counts_album %>%
  filter(Album == album2)

wordcloud(
  words = red_words$word,
  freq  = red_words$n,
  max.words = 100,
  random.order = FALSE,
  colors = brewer.pal(8, "Dark2")
)
title(main = paste("'Red' Word Cloud"))

wordcloud(
  words = album1989_words$word,
  freq  = album1989_words$n,
  max.words = 100,
  random.order = FALSE,
  colors = brewer.pal(8, "Set1")
)
title(main = paste("'1989' Word Cloud"))

bing_lex <- get_sentiments("bing")   

lyrics_sentiment <- lyrics_words %>%
  inner_join(bing_lex, by = "word")  

album_sentiment_counts <- lyrics_sentiment %>%
  count(Album, sentiment)

song_sentiment <- lyrics_sentiment %>%
  count(Album, `Song Name`, sentiment) %>%
  pivot_wider(
    names_from  = sentiment,
    values_from = n,
    values_fill = 0
  ) %>%
  mutate(net_sentiment = positive - negative)

ggplot(album_sentiment_counts,
       aes(x = Album, y = n, fill = sentiment)) +
  geom_col(position = "dodge") +
  labs(
    title = "Sentiment Comparison: Red vs 1989",
    x = "Album",
    y = "Word Count",
    fill = "Sentiment"
  )
sentiment_spotify <- song_sentiment %>%
  inner_join(
    spotify,
    by = c("Album", "Song Name")
  )
Plot1 <- ggplot(sentiment_spotify,
       aes(x = Valence, y = net_sentiment, color = Album)) +
  geom_point(size = 3) +
  labs(
    title = "Song Sentiment vs Valence Red vs 1989",
    x = "Spotify Valence (happiness)",
    y = "Net Sentiment"
  )
Plot2 <- ggplot(sentiment_spotify,
       aes(x = Danceability, y = net_sentiment, color = Album)) +
  geom_point(size = 3) +
  labs(
    title = "Song Sentiment vs Danceability Red vs 1989",
    x = "Danceability",
    y = "Net Sentiment"
  )
Plot3 <- ggplot(sentiment_spotify,
       aes(x = Energy, y = net_sentiment, color = Album)) +
  geom_point(size = 3) +
  labs(
    title = "Song Sentiment vs Energy Red vs 1989",
    x = "Energy",
    y = "Net Sentiment"
  )
Plot4 <- ggplot(sentiment_spotify,
                aes(x = Album, y = Valence, fill = Album)) +
  geom_boxplot() +
  labs(
    title = "Distribution of Spotify Valence by Album",
    x = "Album",
    y = "Valence"
  )

grid.arrange(
  Plot1,
  Plot2,
  Plot3,
  Plot4,
  ncol = 2
)
