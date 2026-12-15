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
  filter(developer != "\\N") %>% #Removes the \N rows indicating missing information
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
    total_positive = sum(total_positive), #total number of positive reviews 
    total_negative = sum(total_negative), #total number of negative reviews 
    average_positive_percentage = mean(positive_percentage), #the average positive review percentage 
    median_positive_percentage = median(positive_percentage), #the median positive review percentage
    standard_deviation = sd(positive_percentage), #Measures the spread of positive review percentages
    IQR = IQR(positive_percentage), #Measures the spread of the middle 50% of ratings
    .groups = "drop"
  ) %>%
  arrange(desc(average_positive_percentage)) #sorts the genres from highest to lowest.

# Preparing the positive, negative, and net review counts
ReviewCounts <- GenreSummary %>%
  mutate(net_reviews = total_positive - total_negative) %>%
  select(genres, total_positive, total_negative, net_reviews) %>%
  pivot_longer(
    cols = c(total_positive, total_negative, net_reviews),
    names_to = "review_type",
    values_to = "review_count"
  )

# Creates a bar graph comparing the postive, negitave, and net reviews in millions
ggplot(ReviewCounts, aes(x = genres,y = review_count / 1000000,fill = review_type)) +# Genre on x, reviews on the y, colors of bars based on review type
  geom_col(position = "dodge") + # Bars are next to each other
  labs(# Create labels for bar graph
    title = "Positive, Negative, and Net Reviews by Genre",
    x = "Video Game Genre",
    y = "Number of Reviews (Millions)",
    fill = "Review Type"
  ) +
  scale_fill_manual( # Choose colors for labels
    values = c(
      "net_reviews" = "#F8766D",
      "total_negative" = "#00BA38",
      "total_positive" = "#619CFF"
    ),
    labels = c( # Change legend label names instead of var names
      "net_reviews" = "Net Reviews",
      "total_negative" = "Negative Reviews",
      "total_positive" = "Positive Reviews"
    )
  ) +
  theme_minimal() +
  theme(axis.text.x = element_text(angle = 45, hjust = 1))

# Horizontal box and whisker plot
ggplot(CombinedGames, aes(
  x = genres,
  y = positive_percentage,
  fill = genres
)) +
  geom_boxplot(outlier.size = 0.8) + #smaller outliers
  stat_summary(fun = mean,geom = "point",shape = 18,size = 3,color = "black")+ #adding the means to the plot
  coord_flip() +
  labs(
    title = "Distribution of Positive Reviews by Game Genre",
    subtitle = "Black diamonds represent the mean",
    x = "Video Game Genre",
    y = "Positive Review Percentage (%)"
  ) +
  theme_minimal() +
  theme(legend.position = "none", plot.title = element_text(size = 12, hjust = 0.5)) #getting rid of legend and adjusting title size

# We group games based on their positive review percentage
RatingDistribution <- CombinedGames %>%
  mutate( #Separates games into 5 categories based on their positive review percentage
    rating_category = cut(
      positive_percentage,
      breaks = c(0, 20, 40, 60, 80, 100),
      labels = c("Very Negative", "Negative", "Mixed", "Positive", "Very Positive"),
      include.lowest = TRUE #make sure games with exactly 0% positive reviews would be assigned to Very Negative
    )
  ) %>%
  group_by(genres, rating_category) %>%
  summarise(
    game_count = n(), #Counts how many games are in each rating category for each genre
    .groups = "drop"
  ) %>%
  group_by(genres) %>%
  mutate(
    percentage = (game_count / sum(game_count)) * 100 #we get the percentage of games in each rating category
  ) %>%
  ungroup()

#The stacked bar graph comparing the distribution of ratings for each genre
ggplot(RatingDistribution, aes(
  x = genres,
  y = percentage,
  fill = rating_category
)) +
  geom_col(position = position_stack(reverse = TRUE)) + #We Stack ratings from negative to positive
  coord_flip() + #Flips the x and y axes to make the bar graph horizontal
  scale_fill_manual(values = c("firebrick", "orange", "gold", "green", "darkgreen")) +
  labs(
    title = "Distribution of Game Ratings by Genre",
    x = "Video Game Genre",
    y = "Percentage of Games (%)",
    fill = "Rating Category"
  ) +
  theme_minimal() +
  theme(legend.position = "bottom") +#set the legend at the bottom
  guides(fill = guide_legend(nrow = 3, byrow = TRUE)) #separating legend into rows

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
