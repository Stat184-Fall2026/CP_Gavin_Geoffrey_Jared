#Scrape Team Data
## Coder: Geoffrey Sauk
## Co-Coder Gavin Reinhert
##Scrape advanced stats data from NBA team data, so we can tidy it later.

# Step 0: Install any needed packages that are not installed
## install.packages(pkgs = c("tidyverse", "rvest")

# Step 1: Load Packages ----
## Needed Packages:{tidyverse}, {rvest}
library(tidyverse)
library(rvest)

#Step 2: Scrape data from basketball reference website
## Step 2A: Get the data sets
nba_Team_Data <- read_html(
  x = "https://www.basketball-reference.com/leagues/NBA_2026.html#all_advanced-team"
) |>
  html_elements(css = "table") |>
  html_table()

## Step 2B: Views the data sets, and see which data we actually need
View(nba_Team_Data)

##Step 2C: Select the data sets that we need
nba_Team_Data[[1]] -> nba_Eastern_Conference
nba_Team_Data[[2]] -> nba_Western_Conference
nba_Team_Data[[11]] -> nba_Advanced_Stats

#Step 3: Join Eastern and Western conference together
##Step 3A: Remove redundancies
east <- nba_Eastern_Conference |>
  select(Team = "Eastern Conference") |>
  mutate(Conference = "Eastern")

west <- nba_Western_Conference |>
  select(Team = "Western Conference") |>
  mutate(Conference = "Western")

##Step3B: Join them together
nba_Teams <- bind_rows(east, west)

#Step 4: Save data sets to access later
write.csv(nba_Advanced_Stats, "nba_Advanced_Stats.csv" )
write.csv(nba_Teams, "nba_Teams.csv")