#Scrape Team Data
## Coder: Geoffrey Sauk
##Scrape advanced stats data from NBA team data, so we can tidy it later

# Step 1: Load Packages ----
## Needed Packages:{tidyverse}, {rvest}
library(tidyverse)
library(rvest)

nba_Team_Data <- read_html(
  x = "https://www.basketball-reference.com/leagues/NBA_2026.html#all_advanced-team"
) |>
  html_elements(css = "table") |>
  html_table()

View(nba_Team_Data)

nba_Team_Data[[1]] -> nba_Eastern_Conference
nba_Team_Data[[2]] -> nba_Western_Conference
nba_Team_Data[[11]] -> nba_Advanced_Stats

east <- nba_Eastern_Conference |>
  select(Team = "Eastern Conference") |>
  mutate(Conference = "E")

west <- nba_Western_Conference |>
  select(Team = "Western Conference") |>
  mutate(Conference = "W")

nba_Teams <- bind_rows(east, west)


write.csv(nba_Advanced_Stats, "nba_Advanced_Stats.csv" )
write.csv(nba_Teams, "nba_Teams.csv")