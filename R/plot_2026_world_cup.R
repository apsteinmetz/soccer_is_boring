library(tidyverse)
library(lubridate)

# Load data
results <- read_csv("data/results.csv")
shootouts <- read_csv("data/shootouts.csv")

# Create a flag for shootout matches
shootout_matches <- shootouts |>
  select(date, home_team, away_team) |>
  mutate(is_shootout = TRUE)

# Filter for 2026 FIFA World Cup matches
fifa_2026 <- results |>
  filter(year(date) == 2026, tournament == "FIFA World Cup") |>
  left_join(shootout_matches, by = c("date", "home_team", "away_team")) |>
  mutate(
    is_shootout = replace_na(is_shootout, FALSE),
    is_zero_zero = (home_score == 0 & away_score == 0),
    is_one_zero = ((home_score == 1 & away_score == 0) | (home_score == 0 & away_score == 1)),
    is_zero_zero_or_shootout = (is_zero_zero | is_shootout),
    is_low_scoring = (is_zero_zero | is_shootout | is_one_zero)
  )

# Count the matches
zero_zero_shootout_count <- fifa_2026 |> 
  filter(is_zero_zero_or_shootout) |> 
  nrow()

low_scoring_count <- fifa_2026 |> 
  filter(is_low_scoring) |> 
  nrow()

total_matches <- nrow(fifa_2026)

# Create a summary table
summary_data <- tibble(
  Metric = c("Total Matches", "0-0 Ties or Shootouts", "Low-Scoring Games (0-0, Shootout, or 1-0)"),
  Count = c(total_matches, zero_zero_shootout_count, low_scoring_count)
)

# Display the table
print(summary_data)

# Create a simple bar plot
summary_data_plot <- summary_data |>
  filter(Metric != "Total Matches") |>
  mutate(Metric = factor(Metric, levels = Metric))

ggplot(summary_data_plot, aes(x = Metric, y = Count, fill = Metric)) +
  geom_col(show.legend = FALSE) +
  geom_text(aes(label = Count), vjust = -0.5, size = 5, fontface = "bold") +
  labs(
    title = "2026 FIFA World Cup Match Results Analysis",
    x = "",
    y = "Number of Matches",
    caption = "Data from international soccer matches"
  ) +
  theme_minimal() +
  theme(
    plot.title = element_text(face = "bold", size = 14),
    axis.text.x = element_text(angle = 15, hjust = 1),
    panel.grid.minor = element_blank()
  ) +
  ylim(0, max(summary_data_plot$Count) * 1.1)
