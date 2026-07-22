library(tidyverse)
library(lubridate)

# Load data
results <- read_csv("data/results.csv")
shootouts <- read_csv("data/shootouts.csv")

START_YEAR <- 1950
# Create a flag for shootout matches in results
shootout_matches <- shootouts |>
  select(date, home_team, away_team) |>
  mutate(is_shootout = TRUE)

# Merge with results and identify 0-0 ties or shootouts
combined <- results |>
  left_join(shootout_matches, by = c("date", "home_team", "away_team")) |>
  mutate(
    is_shootout = replace_na(is_shootout, FALSE),
    is_zero_zero = (home_score == 0 & away_score == 0),
    is_zero_zero_or_shootout = (is_zero_zero | is_shootout)
  ) |>
  mutate(year = year(date))

# Count by year, excluding 2026
zero_zero_shootout_by_year <- combined |>
  filter(is_zero_zero_or_shootout, year < 2026) |>
  filter(year >= START_YEAR) |>
  count(year, name = "zero_zero_shootout_count") |>
  arrange(year)

# Count total matches by year, excluding 2026
total_by_year <- combined |>
  filter(year < 2026) |>
  filter(year >= START_YEAR) |>
  count(year, name = "total_count") |>
  arrange(year)

# Combine and calculate percentage
matches_by_year <- zero_zero_shootout_by_year |>
  left_join(total_by_year, by = "year") |>
  mutate(percentage = (zero_zero_shootout_count / total_count) * 100)

# Create plot 1: Absolute count with smoothed line
plot1 <- ggplot(matches_by_year, aes(x = year, y = zero_zero_shootout_count)) +
  geom_point(size = 2, color = "#F18F01", alpha = 0.6) +
  geom_smooth(method = "loess", se = FALSE, color = "#F18F01", linewidth = 0.8) +
  labs(
    title = "Matches Ending in 0-0 Tie or Shootout by Year",
    x = "Year",
    y = "Number of Matches",
    caption = 'SOURCE : Kaggle.com - "International football results from 1872 to 2026"'
  ) +
  theme_minimal() +
  theme(
    plot.title = element_text(face = "bold", size = 14),
    panel.grid.minor = element_blank()
  )

# Create plot 2: Percentage of total matches
plot2 <- ggplot(matches_by_year, aes(x = year, y = percentage)) +
  geom_point(size = 2, color = "#C97000", alpha = 0.6) +
  geom_smooth(method = "loess", se = FALSE, color = "#C97000", linewidth = 0.8) +
  labs(
    title = "Percentage of Matches Ending in 0-0 Tie or Shootout",
    x = "Year",
    y = "Percentage (%)",
    caption = 'SOURCE : Kaggle.com - "International football results from 1872 to 2026"'
  ) +
  theme_minimal() +
  theme(
    plot.title = element_text(face = "bold", size = 14),
    panel.grid.minor = element_blank()
  )

# Display both plots
plot1
plot2
