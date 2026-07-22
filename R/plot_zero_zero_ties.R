library(tidyverse)
library(lubridate)

# Load results data
results <- read_csv("data/results.csv")

# Extract year and filter for 0-0 ties
zero_zero_by_year <- results |>
  mutate(year = year(date)) |>
  filter(home_score == 0, away_score == 0, year < 2026) |>
  count(year, name = "zero_zero_count")

# Count total matches by year, excluding 2026
total_by_year <- results |>
  mutate(year = year(date)) |>
  filter(year < 2026) |>
  count(year, name = "total_count")

# Combine and calculate percentage
matches_by_year <- zero_zero_by_year |>
  full_join(total_by_year, by = "year") |>
  replace_na(list(zero_zero_count = 0)) |>
  mutate(percentage = (zero_zero_count / total_count) * 100)

# Create plot 1: Absolute count
plot1 <- ggplot(matches_by_year, aes(x = year, y = zero_zero_count)) +
  geom_point(size = 2, color = "#2E86AB", alpha = 0.6) +
  geom_smooth(method = "loess", se = FALSE, color = "#2E86AB", linewidth = 0.8) +
  labs(
    title = "Number of 0-0 Tie Matches by Year",
    x = "Year",
    y = "Number of 0-0 Ties"
  ) +
  theme_minimal() +
  theme(
    plot.title = element_text(face = "bold", size = 14),
    panel.grid.minor = element_blank()
  )

# Create plot 2: Percentage of total matches
plot2 <- ggplot(matches_by_year, aes(x = year, y = percentage)) +
  geom_point(size = 2, color = "#1B4965", alpha = 0.6) +
  geom_smooth(method = "loess", se = FALSE, color = "#1B4965", linewidth = 0.8) +
  labs(
    title = "Percentage of 0-0 Tie Matches by Year",
    x = "Year",
    y = "Percentage (%)",
    caption = "Data from international soccer matches (through 2025)"
  ) +
  theme_minimal() +
  theme(
    plot.title = element_text(face = "bold", size = 14),
    panel.grid.minor = element_blank()
  )

# Display both plots
plot1
plot2
