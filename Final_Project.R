#load packages
library(ggplot2)
library(dplyr)
library(tidyr)
library(kableExtra)
library(knitr)


#load the data
steamspy_insights_data <- read.csv("./steamspy_insights.csv")
game_index_data <- read.csv("./games-index.csv")

