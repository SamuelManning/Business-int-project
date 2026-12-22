# stuff for table II, season x day type, peak-hour info and the station flows (q3).
library(tidyverse)

root <- if (dir.exists("data_clean")) "." else if (dir.exists("../../data_clean")) "../.." else  # i don't know if the vscode r tool runs from proj root or from here so adding this
  stop("Run this from the repo root or from R/samuel_rcode")

data <- function(...) file.path(root, "data_clean", ...)
out  <- data("samuel_chicago_data", "tables_statsForQ1_Q3"); dir.create(out, showWarnings = FALSE)

# load all of the diff files
daily  <- read_csv(data("ethan_chicago_data", "divvy_daily_bike.csv"), show_col_types = FALSE) |>
  mutate(weekday  = if_else(wday(date, week_start = 1) >= 6, "Weekend", "Weekday"),
         season   = case_match(month(date), c(12, 1, 2) ~ "Winter", 3:5 ~ "Spring",
                               6:8 ~ "Summer", 9:11 ~ "Autumn") |>
                    factor(levels = c("Winter", "Spring", "Summer", "Autumn")))

hourly <- read_csv(data("ethan_chicago_data", "divvy_hourly.csv"), show_col_types = FALSE) |>
  mutate(weekday = if_else(wday(date, week_start = 1) >= 6, "Weekend", "Weekday"))

cta <- read_csv(data("yassin_cta_daily_boardings", "cta_daily_2025.csv"), show_col_types = FALSE) |>
  select(date, cta_total)

traffic <- read_csv(data("danicka_data", "daily_traffic.csv"),
                    col_types = cols(DATE = col_date("%d/%m/%Y"), .default = col_double())) |>
  select(date = DATE, road_speed = AVG_SPEED_MOVING)

weather <- read_csv(data("ethan_chicago_data", "WeatherDataChicago_2025.csv"), skip = 3,
                    col_types = cols(time = col_character(), .default = col_double())) |>
  setNames(c("time", "temp_c", "humidity", "feels_like_c", "precip_mm",
             "snow_cm", "snow_depth_m", "rain_mm", "wind_kmh", "gust_kmh")) |>
  mutate(date = as.Date(substr(time, 1, 10))) |>
  summarise(temp_f = mean(temp_c) * 9 / 5 + 32, precip_in = sum(precip_mm) / 25.4,
            snow_in = sum(snow_cm) / 2.54, .by = date)





# table II: summary stats of the attributes
all_days <- daily |> select(date, trips = total) |>
  left_join(weather, by = "date") |> left_join(cta, by = "date") |> left_join(traffic, by = "date") |>
  mutate(cta_total = cta_total / 1000)

table2 <- all_days |> select(-date) |>
  pivot_longer(everything(), names_to = "variable") |>
  summarise(mean = mean(value, na.rm = TRUE), median = median(value, na.rm = TRUE),
            sd = sd(value, na.rm = TRUE), min = min(value, na.rm = TRUE),
            max = max(value, na.rm = TRUE), .by = variable) |>
  mutate(across(where(is.numeric), \(x) round(x, 2)))
write_csv(table2, file.path(out, "summary_table2.csv"))

# avg daily trips by season and day type (need for Q1) 
season_daytype <- daily |>
  summarise(days = n(), member = mean(member), casual = mean(casual), total = mean(total),
            .by = c(season, weekday)) |>
  mutate(casual_share_pct = round(100 * casual / total, 1),
         across(c(member, casual, total), round)) |>
  arrange(season, weekday)
write_csv(season_daytype, file.path(out, "summary_season_daytype.csv"))

# share of weekday/weekend trips in the morning and evening windows (still Q1)
by_hour <- hourly |>
  pivot_longer(c(member, casual), names_to = "rider", values_to = "trips") |>
  summarise(trips = sum(trips), .by = c(weekday, rider, hour))

peak_hours <- by_hour |>
  summarise(morning_pct = 100 * sum(trips[hour %in% 7:9])   / sum(trips),
            evening_pct = 100 * sum(trips[hour %in% 16:18]) / sum(trips),
            peak_hour   = hour[which.max(trips)],
            .by = c(weekday, rider)) |>
  mutate(across(ends_with("_pct"), \(x) round(x, 1))) |>
  arrange(weekday, rider)
write_csv(peak_hours, file.path(out, "summary_peak_hours.csv"))

# (used for prescriptive so Q3) station flows: average net bikes gained per day in the morning etc.. 
n_days <- n_distinct(hourly$date)
station_flows <- read_csv(data("samuel_chicago_data", "Bike_Data", "divvy_station_hour_profile.csv"),
                          show_col_types = FALSE) |>
  filter(!is.na(station), station != "") |>
  summarise(morning = sum(net_inflow[hour %in% 7:9])   / n_days,
            evening = sum(net_inflow[hour %in% 16:18]) / n_days, .by = station) |>
  mutate(across(c(morning, evening), \(x) round(x, 1)))
write_csv(arrange(station_flows, desc(morning)), file.path(out, "station_flows.csv"))

# ---- 6. Print what the report quotes -----------------------------------------------
print(table2); print(season_daytype); print(peak_hours)
cat("\nLargest morning gains:\n");  print(slice_max(station_flows, morning, n = 4))
cat("\nLargest morning losses:\n"); print(slice_min(station_flows, morning, n = 4))