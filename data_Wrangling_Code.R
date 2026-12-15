# Basketball Analytics Analysis ----
## Coder: Jared Stoddart
## Wrangle original data into usable format

# Step 1: Load Packages ----
## Needed Packages:tidyverse
library(tidyverse)
library(readxl)
library(writexl)

# Step 2: Load Player Data CSV ----
players_Raw <- read_html("https://www.basketball-reference.com/leagues/NBA_2026_per_game.html") |>
  html_element("#per_game_stats") |>
  html_table()
# Step 3: Wrangle Player Data ----
players_Clean <- players_Raw |>
  filter(Rk != "Rk", Player != "League Average") |>
  select(Rk, Player, PTS, TRB, AST, Age, Team, Pos, G, GS, MP) |>
  mutate(
    across(c(Rk, PTS, TRB, AST, Age, G, GS, MP), as.numeric),
    Total_MP = G * MP
  ) |>
  filter(Total_MP >= 1000)
# Step 4: Load and Wrangle Salary Data ----
salary_Clean <- read_xlsx("nba_Salary.xlsx") |>
  separate_wider_delim(
    cols = name,
    delim = ",",
    names = c("Player", "delete"),
    too_few = "align_start",
    too_many = "merge"
  ) |>
  mutate(Player = str_squish(Player)) |>
  select(!c(delete, Rk))
# Step 5: Join Both Data Frames ----
players_Clean <- players_Clean |>
  left_join(salary_Clean, by = "Player")
# Step 7: Add Top Player Headshots ----
players_Clean <- players_Clean |>
  mutate(
  headshot_URL = case_when(
    Player == "Giannis Antetokounmpo" ~ "https://www.basketball-reference.com/req/202610140/images/headshots/antetgi01.jpg",
    Player == "Luka Dončić" ~ "https://www.basketball-reference.com/req/202610140/images/headshots/doncilu01.jpg",
    Player == "Nikola Jokić" ~ "https://www.basketball-reference.com/req/202610140/images/headshots/jokicni01.jpg",
    Player == "Jalen Johnson" ~ "https://www.basketball-reference.com/req/202610140/images/headshots/johnsja05.jpg",
    Player == "Shai Gilgeous-Alexander" ~ "https://www.basketball-reference.com/req/202610140/images/headshots/gilgesh01.jpg",
    Player == "Cade Cunningham" ~ "https://www.basketball-reference.com/req/202610140/images/headshots/cunnica01.jpg",
    Player == "Jaylen Brown" ~ "https://www.basketball-reference.com/req/202610140/images/headshots/brownja02.jpg",
    Player == "Victor Wembanyama" ~ "https://www.basketball-reference.com/req/202610140/images/headshots/wembavi01.jpg",
    Player == "Tyrese Maxey" ~ "https://www.basketball-reference.com/req/202610140/images/headshots/maxeyty01.jpg",
    Player == "Deni Avdija" ~ "https://www.basketball-reference.com/req/202610140/images/headshots/avdijde01.jpg",
    Player == "Joel Embiid" ~ "https://www.basketball-reference.com/req/202610140/images/headshots/embiijo01.jpg",
    Player == "Donovan Mitchell" ~ "https://www.basketball-reference.com/req/202610140/images/headshots/mitchdo01.jpg",
    Player == "Josh Giddey" ~ "https://www.basketball-reference.com/req/202610140/images/headshots/giddejo01.jpg",
    Player == "James Harden" ~ "https://www.basketball-reference.com/req/202610140/images/headshots/hardeja01.jpg",
    Player == "Jamal Murray" ~ "https://www.basketball-reference.com/req/202610140/images/headshots/murraja01.jpg",
    TRUE ~ NA_character_
  )
)
# Step 6: Split into Individual and Team Frames ----
players_Season <- players_Clean |>
  distinct(Rk, .keep_all = TRUE) |>
  select(Player, PTS, TRB, AST, Pos, salary, headshot_URL)

players_Team <- players_Clean |>
  filter(!str_detect(Team, "TM"), Total_MP > 1000) |>
  select(Player, PTS, TRB, AST, Pos, salary, Team, headshot_URL)
# Step 7: Make Baseline for Performance Score Making ----
baseline <- players_Season |>
  summarise(
    m_PTS = mean(PTS, na.rm = TRUE), s_PTS = sd(PTS, na.rm = TRUE),
    m_TRB = mean(TRB, na.rm = TRUE), s_TRB = sd(TRB, na.rm = TRUE),
    m_AST = mean(AST, na.rm = TRUE), s_AST = sd(AST, na.rm = TRUE)
  )
# Step 8: Apply Function to calculate Value ----
players_Season <- calc_Impact(players_Season, baseline)
players_Team <- calc_Impact(players_Team, baseline)
# Step 9: Clean Up Data Frames ----
players_Season <- players_Season |>
  mutate(
    z_PTS = round(z_PTS, 2),
    z_TRB = round(z_TRB, 2),
    z_AST = round(z_AST, 2),
    impact_Score = round(impact_Score, 2),
    salary_Short = round((salary / 1000000), 2)
  )

players_Team <- players_Team |>
  mutate(
    z_PTS = round(z_PTS, 2),
    z_TRB = round(z_TRB, 2),
    z_AST = round(z_AST, 2),
    impact_Score = round(impact_Score, 2),
    salary_Short = round((salary / 1000000), 2)
  )
# Step 10: Add Expected Salary ----
salary_model <- lm(salary ~ impact_Score, data = players_Season)

players_Season <- add_Expected_Salary(players_Season, salary_model)
players_Team <- add_Expected_Salary(players_Team, salary_model)

players_Season <- players_Season |>
  mutate(
    expected_Salary = round(expected_Salary, 0),
    salary_Diff = round(salary_Diff, 0),
    salary_Ratio = round(salary_Ratio, 2),
    expected_Salary_Short = round((expected_Salary / 1000000),2)
  )

players_Team <- players_Team |>
  mutate(
    expected_Salary = round(expected_Salary, 0),
    salary_Diff = round(salary_Diff, 0),
    salary_Ratio = round(salary_Ratio, 2),
    expected_Salary_Short = round((expected_Salary / 1000000),2)
  )  
# Step 10: Save Sheets ----
write_xlsx(players_Season, "player_Full_Season.xlsx")
write_xlsx(players_Team, "player_Main_Team.xlsx")