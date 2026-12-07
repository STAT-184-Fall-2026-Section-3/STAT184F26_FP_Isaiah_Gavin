#load packages
library(ggplot2)
library(dplyr)
library(tidyr)
library(kableExtra)
library(knitr)


#load the data
data <- read.csv("./steamspy_insights.csv")
data <- read.csv("./games-index.csv")