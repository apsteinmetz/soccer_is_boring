library(tidyverse)
library(lubridate)

# Load data
shootouts <- read_csv("data/shootouts.csv")
results <- read_csv("data/results.csv")

# Extract year and count shootout matches by year
shootouts_by_year <- shootouts |>
  mutate(year = year(date)) |>
  filter(year < 2026) |>
  count(year, name = "shootout_count")

# Count total matches by year, excluding 2026
total_by_year <- results |>
  mutate(year = year(date)) |>
  filter(year < 2026) |>
  count(year, name = "total_count")

# Combine and calculate percentage
matches_by_year <- shootouts_by_year |>
  full_join(total_by_year, by = "year") |>
  replace_na(list(shootout_count = 0)) |>
  mutate(percentage = (shootout_count / total_count) * 100)

# Create plot 1: Absolute count
plot1 <- ggplot(matches_by_year, aes(x = year, y = shootout_count)) +
  geom_point(size = 2, color = "#A23B72", alpha = 0.6) +
  geom_smooth(method = "loess", se = FALSE, color = "#A23B72", linewidth = 0.8) +
  labs(
    title = "Number of Matches Ending in Shootout by Year",
    x = "Year",
    y = "Number of Shootouts"
  ) +
  theme_minimal() +
  theme(
    plot.title = element_text(face = "bold", size = 14),
    panel.grid.minor = element_blank()
  )

# Create plot 2: Percentage of total matches
plot2 <- ggplot(matches_by_year, aes(x = year, y = percentage)) +
  geom_point(size = 2, color = "#6B2D5C", alpha = 0.6) +
  geom_smooth(method = "loess", se = FALSE, color = "#6B2D5C", linewidth = 0.8) +
  labs(
    title = "Percentage of Matches Ending in Shootout by Year",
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
