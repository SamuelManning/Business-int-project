library(tidyverse)

read_csv("data_clean/ethan_chicago_data/divvy_hourly.csv") |>
  mutate(day = if_else(lubridate::wday(date, week_start = 1) >= 6, "Weekend", "Weekday")) |>
  pivot_longer(c(member, casual), names_to = "rider", values_to = "trips") |>
  group_by(day, rider, hour) |>
  summarise(trips = mean(trips), .groups = "drop") |>
  ggplot(aes(hour, trips, colour = rider)) +
  geom_line(linewidth = 1) +
  facet_wrap(~ day) +
  labs(x = "Hour of day", y = "Average trips per hour", colour = NULL) +
  theme_minimal(base_size = 14) +
  theme(legend.position = "top")
ggsave("hour_by_rider.png", width = 7, height = 4, dpi = 300, bg = "white") # just saving the plot here rather than pathing