# Step 1: Load Packages ----
## Needed Packages:{tidyverse}, {rvest}
library(tidyverse)
library(rvest)
library(readr)
library(knitr)
library(kableExtra)

# Step 2: Load data
tidy_Nba_Conference <- read_csv("tidy_Nba_Conference.csv")
View(tidy_Nba_Conference)

# Step 3: Create statistics
conference_Stats <- tidy_Nba_Conference |>
  group_by(Conference) |>
  summarise(
    mean_Win = mean(win_Percentage),
    sd_Win = sd(win_Percentage),
    mean_Salary = mean(avg_Salary),
    sd_Salary = sd(avg_Salary)
  )
# Step 4: Create Table
conference_Stats |>
  mutate(
    across(c(mean_Win, sd_Win), ~ round(.x, 2)),
    across(c(mean_Salary, sd_Salary), ~ round(.x / 1e6, 2))
  ) |>
  kable(
    col.names = c("Conference", "Average Win %", "SD Win %",
                  "Average Salary ($M)", "SD Salary ($M)"),
    caption = "Win Percentage and Average Salary by Conference"
  ) |>
  kable_classic(
    font_size = 8
  ) |>
  row_spec(0, bold = TRUE) |> 
  row_spec(1, background = "#1D428A", color = "white") |> 
  row_spec(2, background = "#C8102E", color = "white") 

# Step 5: Create boxplot
ggplot(
  tidy_Nba_Conference,
  aes(
    x = Conference,
    y = win_Percentage,
    fill = Conference
  )
) +
  geom_boxplot() + 
  labs(
    x = "Conference",
    y = "Win Percentage",
    fill = "Conference",
    title = "Win Percentages by Conference"
  ) +
  scale_fill_manual(values = c("Eastern" = "blue", "Western" = "red")) +
  theme_minimal() +
  theme(legend.position = "none")
# Step 6: Save box-plot
ggsave("win_Rate_Conference.png")