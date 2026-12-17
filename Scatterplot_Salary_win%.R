library(tidyverse)
library(scales)
library(ggrepel)

top_10_salary_table |>
  mutate(
    avg_sal_num = parse_number(`Average Salary`),
    win_rate_num = parse_number(`Win %`) / 100
  ) |>
  ggplot(aes(x = avg_sal_num, y = win_rate_num)) +
  geom_smooth(method = "lm", color = "#1E56A0", fill = "#D6E4F0", linewidth = 1.2) +
  geom_point(size = 4, color = "#1E56A0", alpha = 0.85) +
  geom_label_repel(
    aes(label = paste0(
      `Team Name`, "\n(",
      round(win_rate_num * 100, 1), "%, $",
      round(avg_sal_num / 1e6, 1), "M)"
    )),
    size = 2.5,
    label.padding = unit(0.15, "lines"),
    label.r = unit(0.1, "lines"),
    box.padding = 0.25,
    point.padding = 0.2,
    segment.color = "grey60"
  ) +
  scale_x_continuous(
    labels = label_dollar(scale = 1e-6, suffix = "M"),
    expand = expansion(mult = 0.1)
  ) +
  scale_y_continuous(
    labels = label_percent(accuracy = 1),
    expand = expansion(mult = 0.1)
  ) +
  labs(
    title = "Top 10 NBA Teams by Average Salary vs. Win Percentage",
    subtitle = "STAT 184: Data Computing • Analysis of Top 10 Highest Average Salaries",
    x = "Average Salary (USD, Millions)",
    y = "Win Percentage (Win %)",
    caption = "Data: tidy_Nba_Conference.csv | STAT 184 Final Project"
  ) +
  theme_minimal(base_size = 12) +
  theme(
    plot.title = element_text(face = "bold", size = 15),
    plot.subtitle = element_text(color = "grey30", margin = margin(b = 15)),
    plot.caption = element_text(color = "grey50", size = 9, margin = margin(t = 12)),
    panel.grid.minor = element_blank(),
    axis.title = element_text(face = "bold")
  )
