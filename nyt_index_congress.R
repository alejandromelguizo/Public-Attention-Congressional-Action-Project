#~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
# ALEJANDRO MELGUIZO
# Personal Research
# DATE: 4/10/26
# TOPIC: NYT vs Congress v.3
#~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
#SETUP:

setwd("~/Desktop/Intro to Data Modeling (Spring 2026)/DSS")

library(ggplot2)
library(dplyr)
library(glue) #used to add variables to a string in the title part of the final graph

nyt_index <- read.csv('nyt_index.csv')
congress_hearing <- read.csv('US_congressional_hearings.csv')

#~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
#
#nyt_index_filt: nyt index filtered by major topic of choice
#nyt_index_grouped : nyt index grouped by year


#~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~

majortopic_num <- 1

#~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~

topic_labels <- c(
  "1" = "Macroeconomics",
  "2" = "Civil Rights & Civil Liberties",
  "3" = "Health",
  "4" = "Agriculture",
  "5" = "Labor & Employment",
  "6" = "Education",
  "7" = "Environment",
  "8" = "Energy",
  "9" = "Immigration",
  "10" = "Transportation",
  "12" = "Law, Crime & Family",
  "13" = "Social Welfare",
  "14" = "Community Development & Housing",
  "15" = "Banking, Finance & Commerce",
  "16" = "Defense",
  "17" = "Space, Science & Technology",
  "18" = "Foreign Trade",
  "19" = "International Affairs",
  "20" = "Government Operations",
  "21" = "Public Lands & Water"
)

#~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
#NOTE: would be cool for this data set to group it by month to get an even 
#better picture of what the nyt was talking about month to month. Then I could
#see how it lines up with actual major events. (9/11, 2008 collapse, JFK assassination)

nyt_index_filt <- filter(nyt_index, 
                       majortopic == majortopic_num)

nyt_index_grouped <- nyt_index_filt %>% group_by(year, majortopic) %>%
  summarize(story_count = n(), .groups = "drop") %>%
  arrange(year, majortopic)

nyt_index_yr_totals <- nyt_index %>%
  group_by(year) %>%
  summarize(total_stories = n(), .groups = "drop")

merged_nyt_index <- merge(nyt_index_grouped, nyt_index_yr_totals, by = 'year')
merged_nyt_index$pct_yearly <- merged_nyt_index$story_count / merged_nyt_index$total_stories

#~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~

months <- c(1, 2, 3, 4, 5, 6, 7, 8, 9, 10, 11, 12)

nyt_index$month_year
