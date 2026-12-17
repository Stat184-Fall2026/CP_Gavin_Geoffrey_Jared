# STEP 1: LOAD PACKAGES

library(tidyverse)
library(scales)
library(ggplot2)

# STEP 1: PREPARE THE DATA

top_10_Teams <- top_10_Salary_Table |>
  mutate(
    Salary_Number = readr::parse_number(as.character(`Average Salary`))
  )

# STEP 2: BAR GRAPH
# Top 10 NBA Teams by Average Salary

ggplot(top_10_Teams,
       aes(x = forcats::fct_reorder(`Team Name`, Salary_Number, .desc = TRUE),
           y = Salary_Number,
           fill = `Team Name`)) +
  
  geom_col(width = 0.7) +
  
  geom_text(
    aes(label = scales::dollar(Salary_Number)),
    vjust = -0.5,
    size = 3
  ) +
  
  scale_fill_brewer(palette = "Paired") +
  
  scale_y_continuous(
    labels = scales::dollar_format(),
    expand = expansion(mult = c(0, 0.15))
  ) +
  
  labs(
    title = "Top 10 NBA Teams by Average Salary",
    subtitle = "Comparing average salaries across the top 10 teams",
    x = "NBA Team",
    y = "Average Salary"
  ) +
  
  theme_minimal(base_size = 13) +
  
  theme(
    plot.title = element_text(face = "bold", size = 17),
    plot.subtitle = element_text(color = "gray40"),
    axis.title = element_text(face = "bold"),
    axis.text.x = element_text(angle = 45, hjust = 1),
    legend.position = "none",
    panel.grid.minor = element_blank()
  )

