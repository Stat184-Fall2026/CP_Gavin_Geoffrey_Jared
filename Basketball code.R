# Load packages
library(tidyverse)
library(rvest)

nba_Team_Salaries1 <- read_html(
  x = "https://www.espn.com/nba/salaries/_/year/2026"
) |>
  html_elements(css = "table") |>
  html_table()

nba_Team_Salaries2 <- read_html(
  x = "https://www.espn.com/nba/salaries/_/year/2026/page/2"
) |>
  html_elements(css = "table") |>
  html_table()

nba_Team_Salaries3 <- read_html(
  x = "https://www.espn.com/nba/salaries/_/year/2026/page/3"
) |>
  html_elements(css = "table") |>
  html_table()

nba_Team_Salaries4 <- read_html(
  x = "https://www.espn.com/nba/salaries/_/year/2026/page/4"
) |>
  html_elements(css = "table") |>
  html_table()

nba_Team_Salaries5 <- read_html(
  x = "https://www.espn.com/nba/salaries/_/year/2026/page/5"
) |>
  html_elements(css = "table") |>
  html_table()

nba_Team_Salaries6 <- read_html(
  x = "https://www.espn.com/nba/salaries/_/year/2026/page/6"
) |>
  html_elements(css = "table") |>
  html_table()

nba_Team_Salaries7 <- read_html(
  x = "https://www.espn.com/nba/salaries/_/year/2026/page/7"
) |>
  html_elements(css = "table") |>
  html_table()

nba_Team_Salaries8 <- read_html(
  x = "https://www.espn.com/nba/salaries/_/year/2026/page/8"
) |>
  html_elements(css = "table") |>
  html_table()

nba_Team_Salaries9 <- read_html(
  x = "https://www.espn.com/nba/salaries/_/year/2026/page/9"
) |>
  html_elements(css = "table") |>
  html_table()

nba_Team_Salaries10 <- read_html(
  x = "https://www.espn.com/nba/salaries/_/year/2026/page/10"
) |>
  html_elements(css = "table") |>
  html_table()

nba_Team_Salaries11 <- read_html(
  x = "https://www.espn.com/nba/salaries/_/year/2026/page/11"
) |>
  html_elements(css = "table") |>
  html_table()

nba_Team_Salaries12 <- read_html(
  x = "https://www.espn.com/nba/salaries/_/year/2026/page/12"
) |>
  html_elements(css = "table") |>
  html_table()

# Put all 12 tables into one list
nba_salary_list <- list(
  nba_Team_Salaries1,
  nba_Team_Salaries2,
  nba_Team_Salaries3,
  nba_Team_Salaries4,
  nba_Team_Salaries5,
  nba_Team_Salaries6,
  nba_Team_Salaries7,
  nba_Team_Salaries8,
  nba_Team_Salaries9,
  nba_Team_Salaries10,
  nba_Team_Salaries11,
  nba_Team_Salaries12
)

# Combine all tables into one dataset
nba_salaries <- bind_rows(nba_salary_list)

# Tidy the data
nba_salaries <- nba_salaries |>
  distinct() |>
  na.omit()

# View the combined dataset
View(nba_salaries)

# Check the data
head(nba_salaries)
str(nba_salaries)