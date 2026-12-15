# Tidy NBA Conference Data Set ----
## Coder: Geoffrey Sauk
## Co-Coder: Gavin Reinhert 
## Tidy NBA Advanced Stats and NBA Team Datasets and then join them together,
## change Team names to the abbreviated form and un-abbreviate Eastern and 
## Western. Also, get total salaries from main players, and join the datasets
## together.

# Step 0: Install any needed packages that are not installed
## install.packages(pkgs = c("tidyverse", "rvest", "readr", "readxl"))

# Step 1: Load Packages ----
## Needed Packages:{tidyverse}, {rvest}, {readr}, {readxl}
library(tidyverse)
library(rvest)
library(readr)
library(readxl)

# Step 2: Load Data and double check they are what we want
nba_Advanced_Stats <- read_csv("Stat184/Big Data/CP_Gavin_Geoffrey_Jared/nba_Advanced_Stats.csv")
nba_Teams <- read_csv("Stat184/Big Data/CP_Gavin_Geoffrey_Jared/nba_Teams.csv")
player_Main_Team <- read_excel("Stat184/Big Data/CP_Gavin_Geoffrey_Jared/player_Main_Team.xlsx")

View(nba_Advanced_Stats)
View(nba_Teams)
View(player_Main_Team)

# Step 3: Tidy Advanced Stats Dataset
tidy_Nba_Advanced_Stats <- nba_Advanced_Stats |>
  ##Step 3A:Only interested in 3 columns, rename them, and remove rows 1 and 31
  select(3,5,6) |>
  rename(
    Team = 1,
    Wins = 2,
    Loses = 3
  ) |>
  slice(-1, -32) |>
  ## Step 3B: Change Wins and Loses columns to numeric, and create new column for
  ## Win Rate
  mutate(
    Wins = readr::parse_number(Wins),
    Loses = readr::parse_number(Loses),
    win_Rate = Wins / (Wins +Loses)
  )
view(tidy_Nba_Advanced_Stats)

# Step 4: Tidy NBA Teams Dataset
tidy_Nba_Teams <- nba_Teams |>
  ## Step 4A: Remove row 1
  select(-1)

# Step 5: Join them together and double check
tidy_Nba_Conference <- left_join(tidy_Nba_Advanced_Stats, tidy_Nba_Teams) 
View(tidy_Nba_Conference)

# Step 6: Change Team names to abbreviations, un-abbreviate Eastern and Western,
# and double check
tidy_Nba_Conference <- tidy_Nba_Conference |>
  ##Step 6A: Change Team names
  mutate(Team = case_when(
    Team == "Atlanta Hawks*" ~ "ATL",
    Team == "Boston Celtics*" ~ "BOS",
    Team == "Brooklyn Nets" ~ "BRK",
    Team == "Charlotte Hornets" ~ "CHO",
    Team == "Chicago Bulls" ~ "CHI",
    Team == "Cleveland Cavaliers*" ~ "CLE",
    Team == "Dallas Mavericks" ~ "DAL",
    Team == "Denver Nuggets*" ~ "DEN",
    Team == "Detroit Pistons*" ~ "DET",
    Team == "Golden State Warriors" ~ "GSW",
    Team == "Houston Rockets*" ~ "HOU",
    Team == "Indiana Pacers" ~ "IND",
    Team == "Los Angeles Clippers" ~ "LAC",
    Team == "Los Angeles Lakers*" ~ "LAL",
    Team == "Memphis Grizzlies" ~ "MEM",
    Team == "Miami Heat" ~ "MIA",
    Team == "Milwaukee Bucks" ~ "MIL",
    Team == "Minnesota Timberwolves*" ~ "MIN",
    Team == "New Orleans Pelicans" ~ "NOP",
    Team == "New York Knicks*" ~ "NYK",
    Team == "Oklahoma City Thunder*" ~ "OKC",
    Team == "Orlando Magic*" ~ "ORL",
    Team == "Philadelphia 76ers*" ~ "PHI",
    Team == "Phoenix Suns*" ~ "PHO",
    Team == "Portland Trail Blazers*" ~ "POR",
    Team == "Sacramento Kings" ~ "SAC",
    Team == "San Antonio Spurs*" ~ "SAS",
    Team == "Toronto Raptors*" ~ "TOR",
    Team == "Utah Jazz" ~ "UTA",
    Team == "Washington Wizards" ~ "WAS",
    )
  ) |>
  ## Step 6B: Un-abbreviate Eastern and Western
  mutate(Conference = case_when(
    Conference == "E" ~ "Eastern",
    Conference == "W" ~ "Western"
    )
  )

# Step 7: Find total salaries for each teams main players and join to our 
# tidy NBA Conferece dataset
team_Salary <- player_Main_Team |>
  ## Step7A: Select Team and salary columns, group by team, and change salary to
  ## average salary of top rotation players
  select(6,7) |>
  group_by(Team) |>
  summarise(avg_Salary = mean(salary))

##Step 7B: join datasets together
tidy_Nba_Conference <- left_join(tidy_Nba_Conference, team_Salary) 

view(tidy_Nba_Conference)

# Step 8: Save Dateset to csv file to access in other code later
write.csv(tidy_Nba_Conference, "tidy_Nba_Conference.csv")


