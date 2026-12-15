#load packages
library(ggplot2)
library(dplyr)
library(tidyr)
library(kableExtra)
library(knitr)


#load the data
steamspy_insights_data <- read.csv("./steamspy_insights.csv") #use actual file directory for this code
game_index_data <- read.csv("./games-index.csv") #use actual file directory for this code

#research question: Which video game genres tend to have more positive player reviews

SteamspyInsightsTidy <- steamspy_insights_data %>%
  filter(developer != "\\N") %>% #Removes the NA rows
  separate_wider_delim( #This separates the first genre from the other genres putting them in a separate column called other
    cols = genres,
    delim = ",",
    names = c("genres", "Other"),
    too_few = "align_start",
    too_many = "merge"
  )

GameIndexTidy <- game_index_data %>%
select(app_id, total_positive, total_negative) #only select the app_id and reviews

CombinedGames <- SteamspyInsightsTidy %>% #Combined table for genres and reviews
  inner_join(GameIndexTidy, by = "app_id") %>%
  filter(genres %in% c("Adventure", "RPG", "Casual","Indie", "Strategy", "Action","Free To Play")) %>% # Selects the genres we want to compare
  mutate( #making a new total reviews column
    total_reviews = total_positive + total_negative
  ) %>%
  filter(total_reviews > 0) %>%
  mutate( #getting the percentage of positive reviews for each row
    positive_percentage = (total_positive / total_reviews) * 100
  )

GenreSummary <- CombinedGames %>% #Summarizing the data by genre
  group_by(genres) %>%
  summarise(
    game_count = n(), #how many games belong to that genre
    total_positive = sum(total_positive), #calculates the total number of positive reviews for each genre.
    total_negative = sum(total_negative), #calculates the total number of negative reviews for each genre.
    average_positive_percentage = mean(positive_percentage), #calculates the average positive review percentage across games in each genre.
    .groups = "drop"
  ) %>%
  arrange(desc(average_positive_percentage)) #sorts the genres from highest to lowest.

ggplot(GenreSummary, aes(#bar graph of average positive review percentage for each genre
  x = reorder(genres, average_positive_percentage),
  y = average_positive_percentage,
  fill = genres
)) +
  geom_col() +
  labs(
    title = "Average Positive Review Percentage by Genre",
    x = "Video Game Genre",
    y = "Average Positive Review Percentage"
  ) +
  theme_minimal()

GenreSummary %>%
  kable( #table summary representation of the genresummary
    caption = "Player Review Statistics by Video Game Genre",
    digits = 2
  ) %>%
  kable_styling()


# Scatterplot of individual game reviews by genre
ggplot(CombinedGames, aes(
  x = positive_percentage,
  y = genres
)) +
  geom_jitter(
    height = 0.15,
    width = 0,
    alpha = 0.2,
    size = 1.5
  ) +
  labs(
    title = "Positive Review Percentage by Game Genre",
    x = "Individual Game Positive Review Percentage (%)",
    y = "Video Game Genre"
  ) +
  theme_minimal()

# Horizontal box and whisker plot
ggplot(CombinedGames, aes(
  x = genres,
  y = positive_percentage,
  fill = genres
)) +
  geom_boxplot() +
  coord_flip() +
  labs(
    title = "Distribution of Positive Reviews by Game Genre",
    x = "Video Game Genre",
    y = "Positive Review Percentage (%)"
  ) +
  theme_minimal()
