# Basketball Analytics Figures ----
## Coder: Jared Stoddart
## Create Figures for Basketball Analysis

# Step 1: Load Packages ----
library(tidyverse)
library(knitr)
library(kableExtra)
library(ggimage)

#Step 2: Make Top Player Table ----
players_Season |>
  slice_max(impact_Score, n = 10) |>
  mutate(
    salary = scales::dollar(salary)
  ) |>
  select(Player, Team, PTS, TRB, AST, impact_Score, salary) |>
  kable(
    digits = 2,
    col.names = c("Player", "Team", "PPG", "RPG", "APG", "Impact", "Salary"),
    format.args = list(big.mark = ","),
    align = "lcccccc",
    format = "latex"
  ) |>
  kable_classic(font_size = 10, lightable_options = "striped") |>
  kable_styling(
    font_size = 10,
    latex_options = c("striped", "hold_position")
  )

# Step 3: Make Top 30 Data Frame & Means ----
salary_Top_30 <- players_Season |>
  slice_max(salary, n = 30)

mean_Salary <- mean(salary_Top_30$salary_Short)
mean_Impact <- mean(salary_Top_30$impact_Score)
# Step 4: Make Scatterplot ----
ggplot(
  data = salary_Top_30,
  mapping = aes(
    x = salary_Short,
    y = impact_Score
  )
) +
  geom_vline(xintercept = mean_Salary, alpha = 0.5) +
  geom_hline(yintercept = mean_Impact, alpha = 0.5) +
  geom_image(
    mapping = aes(image = headshot_URL),
    size = 0.065,
    asp = 1.4,
    use_cache = TRUE
  ) +
  geom_text_repel(
    mapping = aes(label = word(Player, start = 2, end = -1)),
    size = 3,
    fontface = "bold",
    bg.color = "white",
    bg.r = 0.12,
    box.padding = 0.6,
    point.padding = 0.75,
    force = 3,
    min.segment.length = 0,
    segment.color = "gray50",
    max.overlaps = Inf,
    seed = 42
  ) +
  labs(
    x = "Player Salary (Millions USD)",
    y = "Player Impact Score",
    title = "Player Impact vs. Salary",
    subtitle = "Top Thirty Players by Salary | Minimum 1,000 Minutes Played"
  ) +
  annotate("text", x = mean_Salary - 6, y = mean_Impact + 1, label = "Underpaid", color = "#999999") +
  annotate("text", x = mean_Salary + 10, y = mean_Impact + 1, label = "More Salary & More Impact", color = "#999999") +
  annotate("text", x = mean_Salary - 4, y = mean_Impact - 0.9, label = "Less Salary & Less Impact", color = "#999999") +
  annotate("text", x = mean_Salary + 10, y = mean_Impact - 1, label = "Overpaid", color = "#999999") +
  annotate(
    "text",
    x = mean_Salary,
    y = Inf,
    label = paste0("Avg: $", round(mean_Salary, 2), "M"),
    angle = 90,
    vjust = -0.6,
    hjust = 1.1,
    color = "#999999"
  ) +
  annotate(
    "text",
    x = Inf,
    y = mean_Impact,
    label = paste0("Avg: ", round(mean_Impact, 2)),
    hjust = 1.1,
    vjust = -0.6,
    color = "#999999"
  ) +
  theme_bw() +
  theme(legend.position = "none")

# Step 4: Wrangle Salary Code ----
salary_outliers <- bind_rows(
  players_Season |> slice_max(salary_Diff, n = 15),
  players_Season |> slice_min(salary_Diff, n = 15)
) |>
  mutate(
    diff_Short = salary_Diff / 1000000,
    status = if_else(diff_Short >= 0, "Underpaid (Surplus)", "Overpaid (Deficit)"),
    Player = fct_reorder(Player, diff_Short)
  )
# Step 5: Create Salary Dot plot ----
ggplot(salary_outliers, aes(x = diff_Short, y = Player, color = status)) +
  geom_vline(xintercept = 0, linetype = "dashed", color = "gray40") +
  geom_segment(
    mapping = aes(x = 0, 
                  xend = diff_Short, 
                  yend = Player), 
    linewidth = 0.8, alpha = 0.7) +
  geom_point(size = 3) +
  scale_color_manual(values = c("Underpaid (Surplus)" = "#99CC00", "Overpaid (Deficit)" = "#BC204B")) +
  labs(
    x = "Expected Salary - Actual Salary (Millions USD)",
    y = NULL,
    color = NULL,
    title = "NBA Contract Surplus & Deficit (2025–26)",
    subtitle = "Top 15 Most Underpaid vs. Top 15 Most Overpaid Players | Minimum 1,000 Minutes"
  ) +
  theme_bw() +
  theme(legend.position = "bottom")