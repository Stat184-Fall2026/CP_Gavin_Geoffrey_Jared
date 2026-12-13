# Step 1: Load Packages ----
## Needed Packages:{tidyverse}, {rvest}
library(tidyverse)
library(rvest)
library(readr)

tidy_Nba_Conference <- read_csv("Stat184/Big Data/CP_Gavin_Geoffrey_Jared/tidy_Nba_Conference.csv")
View(tidy_Nba_Conference)
ggplot(
  tidy_Nba_Conference,
  aes(
    x = Conference,
    y = win_Rate,
    fill = Conference
  )
) +
  geom_boxplot() + 
  labs(
    x = "Conference",
    y = "Win Rate",
    fill = "Conference",
    title = "Win Rates by Conference"
  ) +
  scale_fill_manual(values = c("Eastern" = "blue", "Western" = "red")) +
  theme_minimal() +
  theme(legend.position = "none")
ggsave("win_Rate_Converence.png")