# Step 1: Load Packages ----
## Needed Packages:{tidyverse}, {rvest}
library(tidyverse)
library(rvest)
library(readr)

nba_Advanced_Stats <- read_csv("nba_Advanced_Stats.csv")
nba_Teams <- read_csv("nba_Teams.csv")

View(nba_Advanced_Stats)
View(nba_Teams)

tidy_Nba_Advanced_Stats <- nba_Advanced_Stats |>
  select(3,5,6) |>
  rename(
    Team = 1,
    Wins = 2,
    Loses = 3
  ) |>
  slice(-1, -32) |>
  mutate(
    Wins = readr::parse_number(Wins),
    Loses = readr::parse_number(Loses),
    win_Rate = Wins / (Wins +Loses)
  )
view(tidy_Nba_Advanced_Stats)

tidy_Nba_Teams <- nba_Teams |>
  select(-1)

tidy_Nba_Conference <- left_join(tidy_Nba_Advanced_Stats, tidy_Nba_Teams) 

write.csv(tidy_Nba_Conference, "tidy_Nba_Conference.csv")


