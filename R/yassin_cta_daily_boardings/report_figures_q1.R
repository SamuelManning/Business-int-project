##########################################################
# BUINT - Report figures Fig. 1-3 (Q1, Divvy descriptive)
# Same data as Samuel's "divv plots.R", but:
#   - all axes labelled (grading: "all axes labelled")
#   - no titles inside the plots (the caption in the paper is the title)
#   - size and font for one IEEE column (3.5 inch wide)
#
# HOW TO RUN: open bike-sharing-repo.Rproj first, then run this whole file.
# Output: figures/report/fig1_weekday.png, fig2_month_bike.png, fig3_hour_rider.png
##########################################################

library(tidyverse)
library(lubridate)

# English weekday and month names, also on a German/Swiss Windows
Sys.setlocale("LC_TIME", "English")

dir.create("figures/report", showWarnings = FALSE, recursive = TRUE)

# same small tables Samuel made from the cleaned trips
d <- read_csv("data_clean/samuel_chicago_data/Bike_Data/divvy_daily_bike.csv",
              show_col_types = FALSE)
h <- read_csv("data_clean/samuel_chicago_data/Bike_Data/divvy_hourly.csv",
              show_col_types = FALSE)

# one style for all three figures
report_theme <- theme_minimal(base_size = 9) +
  theme(legend.position = "top",
        panel.grid.minor = element_blank())


# ---- Fig. 1: average trips per day by weekday and rider type ----
fig1 <- d %>%
  mutate(weekday = wday(date, label = TRUE, week_start = 1)) %>%
  group_by(weekday) %>%
  summarise(member = mean(member), casual = mean(casual)) %>%
  pivot_longer(c(member, casual), names_to = "rider", values_to = "avg_trips") %>%
  ggplot(aes(weekday, avg_trips, fill = rider)) +
  geom_col(position = "dodge") +
  scale_y_continuous(labels = scales::comma) +
  labs(x = "Day of week", y = "Average trips per day", fill = "Rider") +
  report_theme

fig1
ggsave("figures/report/fig1_weekday.png", fig1,
       width = 3.5, height = 2.4, dpi = 300, bg = "white")


# ---- Fig. 2: average trips per day by month and bike type ----
fig2 <- d %>%
  mutate(month = month(date, label = TRUE)) %>%
  group_by(month) %>%
  summarise(electric = mean(electric), classic = mean(classic)) %>%
  pivot_longer(c(electric, classic), names_to = "bike", values_to = "avg_trips") %>%
  ggplot(aes(month, avg_trips, colour = bike, group = bike)) +
  geom_line() +
  geom_point(size = 1) +
  scale_colour_manual(values = c(classic = "grey40", electric = "darkorange")) +
  scale_y_continuous(labels = scales::comma) +
  labs(x = "Month", y = "Average trips per day", colour = "Bike") +
  report_theme

fig2
ggsave("figures/report/fig2_month_bike.png", fig2,
       width = 3.5, height = 2.4, dpi = 300, bg = "white")


# ---- Fig. 3: average trips per hour by rider type, weekdays vs weekends ----
fig3 <- h %>%
  mutate(day_type = if_else(wday(date, week_start = 1) >= 6, "Weekend", "Weekday")) %>%
  group_by(day_type, hour) %>%
  summarise(member = mean(member), casual = mean(casual), .groups = "drop") %>%
  pivot_longer(c(member, casual), names_to = "rider", values_to = "avg_trips") %>%
  ggplot(aes(hour, avg_trips, colour = rider)) +
  geom_line() +
  facet_wrap(~ day_type) +
  scale_x_continuous(breaks = seq(0, 24, 6)) +
  scale_y_continuous(labels = scales::comma) +
  labs(x = "Hour of day (0 = midnight)", y = "Average trips per hour", colour = "Rider") +
  report_theme

fig3
ggsave("figures/report/fig3_hour_rider.png", fig3,
       width = 3.5, height = 2.6, dpi = 300, bg = "white")

# Done: figures/report/fig1_weekday.png, fig2_month_bike.png, fig3_hour_rider.png
