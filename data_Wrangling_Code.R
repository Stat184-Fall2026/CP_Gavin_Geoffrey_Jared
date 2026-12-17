# Basketball Analytics Analysis ----
## Coder: Jared Stoddart
## Wrangle original data into usable format

# Step 1: Load Packages ----
## Needed Packages:tidyverse
library(tidyverse)
library(readxl)
library(writexl)

# Step 2: Load Player Data CSV ----
players_Raw <- read_html(
  "https://www.basketball-reference.com/leagues/NBA_2026_per_game.html") |>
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
    Player == "Giannis Antetokounmpo" ~ 
      "https://cdn.nba.com/headshots/nba/latest/1040x760/203507.png",
    Player == "Luka Dončić" ~ 
      "https://cdn.nba.com/headshots/nba/latest/1040x760/1629029.png",
    Player == "Nikola Jokić" ~ 
      "https://cdn.nba.com/headshots/nba/latest/1040x760/203999.png",
    Player == "Jalen Johnson" ~ 
      "https://cdn.nba.com/headshots/nba/latest/1040x760/1630552.png",
    Player == "Shai Gilgeous-Alexander" ~ 
      "https://cdn.nba.com/headshots/nba/latest/1040x760/1628983.png",
    Player == "Cade Cunningham" ~ 
      "https://cdn.nba.com/headshots/nba/latest/1040x760/1630595.png",
    Player == "Jaylen Brown" ~ 
      "https://cdn.nba.com/headshots/nba/latest/1040x760/1627759.png",
    Player == "Victor Wembanyama" ~ 
      "https://cdn.nba.com/headshots/nba/latest/1040x760/1641705.png",
    Player == "Tyrese Maxey" ~ 
      "https://cdn.nba.com/headshots/nba/latest/1040x760/1630178.png",
    Player == "Deni Avdija" ~ 
      "https://cdn.nba.com/headshots/nba/latest/1040x760/1630166.png",
    Player == "Joel Embiid" ~ 
      "https://cdn.nba.com/headshots/nba/latest/1040x760/203954.png",
    Player == "Donovan Mitchell" ~ 
      "https://cdn.nba.com/headshots/nba/latest/1040x760/1628378.png",
    Player == "Josh Giddey" ~ 
      "https://cdn.nba.com/headshots/nba/latest/1040x760/1630581.png",
    Player == "James Harden" ~ 
      "https://cdn.nba.com/headshots/nba/latest/1040x760/201935.png",
    Player == "Jamal Murray" ~ 
      "https://cdn.nba.com/headshots/nba/latest/1040x760/1627750.png",
    Player == "Stephen Curry" ~ 
      "https://cdn.nba.com/headshots/nba/latest/1040x760/201939.png",
    Player == "Kevin Durant" ~ 
      "https://cdn.nba.com/headshots/nba/latest/1040x760/201142.png",
    Player == "Karl-Anthony Towns" ~ 
      "https://cdn.nba.com/headshots/nba/latest/1040x760/1626157.png",
    Player == "Jimmy Butler" ~ 
      "https://cdn.nba.com/headshots/nba/latest/1040x760/202710.png",
    Player == "Devin Booker" ~ 
      "https://cdn.nba.com/headshots/nba/latest/1040x760/1626164.png",
    Player == "LeBron James" ~ 
      "https://cdn.nba.com/headshots/nba/latest/1040x760/2544.png",
    Player == "Paul George" ~ 
      "https://cdn.nba.com/headshots/nba/latest/1040x760/202331.png",
    Player == "Kawhi Leonard" ~ 
      "https://cdn.nba.com/headshots/nba/latest/1040x760/202695.png",
    Player == "Zach LaVine" ~ 
      "https://cdn.nba.com/headshots/nba/latest/1040x760/203897.png",
    Player == "Lauri Markkanen" ~ 
      "https://cdn.nba.com/headshots/nba/latest/1040x760/1628374.png",
    Player == "Evan Mobley" ~ 
      "https://cdn.nba.com/headshots/nba/latest/1040x760/1630596.png",
    Player == "Anthony Edwards" ~ 
      "https://cdn.nba.com/headshots/nba/latest/1040x760/1630162.png",
    Player == "Pascal Siakam" ~ 
      "https://cdn.nba.com/headshots/nba/latest/1040x760/1627783.png",
    Player == "OG Anunoby" ~ 
      "https://cdn.nba.com/headshots/nba/latest/1040x760/1628384.png",
    Player == "Zion Williamson" ~ 
      "https://cdn.nba.com/headshots/nba/latest/1040x760/1629627.png",
    Player == "Darius Garland" ~ 
      "https://cdn.nba.com/headshots/nba/latest/1040x760/1629636.png",
    Player == "Scottie Barnes" ~ 
      "https://cdn.nba.com/headshots/nba/latest/1040x760/1630567.png",
    Player == "Franz Wagner" ~ 
      "https://cdn.nba.com/headshots/nba/latest/1040x760/1630532.png",
    Player == "Michael Porter Jr." ~ 
      "https://cdn.nba.com/headshots/nba/latest/1040x760/1629008.png",
    Player == "Brandon Ingram" ~ 
      "https://cdn.nba.com/headshots/nba/latest/1040x760/1627742.png",
    TRUE ~ NA_character_
  )
)
# Step 6: Split into Individual and Team Frames ----
players_Season <- players_Clean |>
  distinct(Rk, .keep_all = TRUE) |>
  select(Player, PTS, TRB, AST, Pos, salary, headshot_URL, Team)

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
    expected_Salary_Short = round((expected_Salary / 1000000),2),
    PRA = PTS + TRB + AST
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