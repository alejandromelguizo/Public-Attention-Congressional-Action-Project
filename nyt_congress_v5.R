#~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
# ALEJANDRO MELGUIZO
# Personal Research
# DATE: 4/17/26
# TOPIC: NYT front page and congressional hearings
#~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
#SETUP:

setwd("~/Desktop/Intro to Data Modeling (Spring 2026)/DSS")

library(ggforce)
library(ggplot2)
library(dplyr)
library(glue) #used to add variables to a string in the title part of the final graph

tv_news <- read.csv('TV_News_Data.csv')
nyt_fp <- read.csv('NYT_front_page.csv')
congress_hearing <- read.csv('US_congressional_hearings.csv')

#~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~

## NAME SPACE
# nyt_filtered : nyt data set filtered to only have specified major topic
# nyt_grouped : nyt data of major topic grouped by year
# nyt_yr_totals : total stories by year
# nyt_graph 
 
# congress_filtered : same as above
# congress_grouped : ''
# congress_yr_totals : total hearings by year
# congr_graph

#selecting the major topic for the rest of the code
majortopic_num <- 9

#~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
#Vector list of all the PAP Major Topics
topic_labels <- c(
  "1" = "Macroeconomics",
  "2" = "Civil Rights & Civil Liberties",
  "3" = "Health",
  "4" = "Agriculture",
  "5" = "Labor & Employment",
  "6" = "Education",
  "7" = "Environment",
  "8" = "Energy",
  "9" = "Immigration", #similar trend
  "10" = "Transportation",
  "12" = "Law, Crime & Family",
  "13" = "Social Welfare",
  "14" = "Community Development & Housing",
  "15" = "Banking, Finance & Commerce",
  "16" = "Defense", #big difference between congress and nyt
  "17" = "Space, Science & Technology",
  "18" = "Foreign Trade",
  "19" = "International Affairs", #BIG difference between congress and nyt
  "20" = "Government Operations",
  "21" = "Public Lands & Water",
  #PAP Major topics for congress only go up to 21 in this data set ('US_congressional_hearings.csv')
  "23" = "Arts & Entertainment",
  "24" = "State & Local Government",
  "26" = "Weather & Natural Disasters",
  "27" = "Fires",
  "29" = "Sports & Recreation",
  "30" = "Death Notices",
  "31" = "Churches & Religion",
  "99" = "Other & Human Interest"
)

#~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
#filtering nyt data by the major topic selected
nyt_filtered <- filter(nyt_fp, 
                       majortopic == majortopic_num)

#grouping all of the occurrences of the selected major topic within a year
nyt_grouped <- nyt_filtered %>% group_by(year, majortopic) %>%
  summarize(story_count = n(), .groups = "drop") %>%
  arrange(year, majortopic)

#total fp stories in each year
nyt_yr_totals <- nyt_fp %>%
  group_by(year) %>%
  summarize(total_stories = n(), .groups = "drop")

#merged fp stories on topic and total fp stories
merged_nyt <- merge(nyt_grouped, nyt_yr_totals, by = 'year')
merged_nyt$pct_yearly <- merged_nyt$story_count / merged_nyt$total_stories

#~~~~~~~~~

#filtering congressional hearing data by the major topic selected
congress_filtered <- filter(congress_hearing, 
                            pap_majortopic == majortopic_num,
                            year >= 1996 & year <= 2006)

#grouping congressional hearings by year for the selected major topic
congress_grouped <- congress_filtered %>% group_by(year, pap_majortopic) %>%
  summarize(hearing_count = n(), .groups = "drop") %>%
  arrange(year, pap_majortopic)

#total hearings in each year
congress_yr_totals <- congress_hearing %>%
  group_by(year) %>%
  summarize(total_hearings = n(), .groups = "drop")

#merged grouped hearing and total hearings
merged_congress <- merge(congress_grouped, congress_yr_totals, by = 'year')
merged_congress$pct_yearly <- merged_congress$hearing_count / merged_congress$total_hearings

#making z-score var
merged_nyt$z_score <- scale(merged_nyt$story_count)
merged_congress$z_score <- scale(merged_congress$hearing_count)

merged_nyt$pct_z_score <- scale(merged_nyt$pct_yearly)
merged_congress$pct_z_score <- scale(merged_congress$pct_yearly)

merged_nyt$series <- "NYT front page"
merged_congress$series <- "Congressional hearings"

df_long <- bind_rows(merged_nyt, merged_congress)

#~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
ggplot(df_long, aes(x = year, y = pct_yearly, color = series, linetype = series, shape = series)) +
  geom_line() +
  geom_point() +
  scale_color_manual(values = c(
    "NYT front page" = "#2c7fb8",
    "Congressional hearings" = "#4daf4a"
  )) +
  scale_linetype_manual(values = c(
    "NYT front page" = "solid",
    "Congressional hearings" = "dashed"
  )) +
  scale_shape_manual(values = c(
    "NYT front page" = 16,
    "Congressional hearings" = 17
  )) +
  scale_x_continuous(breaks = seq(1996, 2006, 1)) +
  scale_y_continuous(labels = scales::percent) +
  labs(
    title = glue('{topic_labels[as.character(majortopic_num)]}: Congressional Hearings vs NYT front page'),
    subtitle = glue('Percentage of total stories/hearings on {topic_labels[as.character(majortopic_num)]}, 1996-2006'),
    caption = 'source: https://www.comparativeagendas.net/',
    x = "Year", y = 'Percentage of Hearings / Stories'
  ) +
  guides(
    color = guide_legend(keywidth = unit(1.5, "cm")),
    linetype = guide_legend(keywidth = unit(1.5, "cm")),
    shape = guide_legend(keywidth = unit(1.5, "cm"))
  ) +
  theme(
    legend.position = "top",
    legend.justification = "left",
    legend.title = element_blank(),
    legend.background = element_blank(),
    legend.key = element_blank()
  )
#~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~

#I can talk about how in 2006 there was push for an immigration reform act that failed to get passed. 

#~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
#ggpie(nyt_fp, majortopic)





