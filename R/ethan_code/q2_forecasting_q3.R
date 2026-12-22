# the fleet size and random forest script, RUN FROM ROOT ( I dont wan't to do the relative paths)

library(dplyr)
library(readr)
library(lubridate)
library(randomForest)
library(ggplot2)
library(tidyr)

divvy <- read_csv("data_clean/ethan_chicago_data/divvy_daily_bike.csv",
                  show_col_types = FALSE) |>
  select(date, rides = total)

cta <- read_csv("data_clean/yassin_cta_daily_boardings/cta_daily_2025.csv",
                show_col_types = FALSE) |>
  select(date, holiday, cta_total)

weather <- read_csv("data_clean/ethan_chicago_data/WeatherDataChicago_2025.csv",
                    skip = 3,
                    col_types = cols(time = col_character(), .default = col_double())) |>
  setNames(c("time", "temp_c", "humidity", "feels_like_c", "precip_mm",
             "snow_cm", "snow_depth_m", "rain_mm", "wind_kmh", "gust_kmh")) |>
  mutate(date = as.Date(substr(time, 1, 10))) |>
  group_by(date) |>
  summarise(temp_mean_f   = mean(temp_c) * 9 / 5 + 32,
            temp_max_f    = max(temp_c) * 9 / 5 + 32,
            feels_like_f  = mean(feels_like_c) * 9 / 5 + 32,
            humidity      = mean(humidity),
            precip_in     = sum(precip_mm) / 25.4,
            snow_in       = sum(snow_cm) / 2.54,
            snow_depth_in = max(snow_depth_m) * 39.37,
            wind_max_mph  = max(wind_kmh) / 1.609344)

daylight_hours <- function(date, lat = 41.88) {
  decl <- 23.44 * sin(2 * pi * (284 + yday(date)) / 365) * pi / 180
  24 / pi * acos(-tan(lat * pi / 180) * tan(decl))
}

daily <- divvy |>
  inner_join(weather, by = "date") |>
  inner_join(cta, by = "date") |>
  arrange(date) |>
  mutate(weekday    = wday(date, label = TRUE, week_start = 1),
         daylight_h = daylight_hours(date),
         cta_prev   = lag(cta_total) / 1000,   # yesterday, in thousands
         naive      = lag(rides, 7))

train <- filter(daily, date <= as.Date("2025-09-30"))
test  <- filter(daily, date >  as.Date("2025-09-30"))
train_cta <- filter(train, !is.na(cta_prev))   # drops 1 January

lm_form <- rides ~ temp_mean_f + I(temp_mean_f^2) + precip_in + snow_in +
  snow_depth_in + wind_max_mph + humidity + daylight_h + weekday + holiday
rf_form <- rides ~ temp_mean_f + temp_max_f + feels_like_f + precip_in + snow_in +
  snow_depth_in + wind_max_mph + humidity + daylight_h + weekday + holiday

fit_predict <- function(data, extra = NULL) {
  f_lm <- lm_form
  f_rf <- rf_form
  if (!is.null(extra)) {
    f_lm <- update(f_lm, paste(". ~ . +", extra))
    f_rf <- update(f_rf, paste(". ~ . +", extra))
  }
  lin <- lm(f_lm, data = data)
  set.seed(42)
  rf <- randomForest(f_rf, data = data, ntree = 500)
  floor_at <- function(x) pmax(x, min(data$rides))
  list(lm_train = floor_at(predict(lin, data)),
       lm = floor_at(predict(lin, test)),
       rf = predict(rf, test))
}

base     <- fit_predict(train)
with_cta <- fit_predict(train_cta, "cta_prev")

score <- function(model, pred) {
  tibble(model = model,
         RMSE = sqrt(mean((test$rides - pred)^2)),
         MAE  = mean(abs(test$rides - pred)),
         MAPE = 100 * mean(abs(test$rides - pred) / test$rides))
}

metrics <- bind_rows(
  score("Naive (last week)", test$naive),
  score("Linear", base$lm),
  score("Linear + CTA", with_cta$lm),
  score("Random forest", base$rf),
  score("Random forest + CTA", with_cta$rf))
cat("\n--- Q2: Oct-Dec forecast accuracy ---\n")
print(as.data.frame(metrics), digits = 4)

# HOW MANY BIKES TO DEPLOY 
# These three values are the assumptions
rides_per_bike   <- 4
revenue_per_ride <- 4.00
idle_cost_bike   <- 1.50

evaluate_plan <- function(plan, capacity, actual) {
  missed <- sum(pmax(actual - capacity, 0))
  idle   <- sum(pmax(capacity - actual, 0)) / rides_per_bike
  tibble(plan = plan, missed_rides = missed, idle_bike_days = idle,
         cost = missed * revenue_per_ride + idle * idle_cost_bike)
}

# margin on Jan-Sep, so Oct-Dec stays an good test
margins <- seq(-0.2, 0.5, by = 0.01)
train_cost <- sapply(margins, function(m)
  evaluate_plan("m", base$lm_train * (1 + m), train$rides)$cost)
margin <- margins[which.min(train_cost)]

# The fixed fleet: best single size picked with hindsight in its favour
grid  <- seq(min(test$rides), max(test$rides), length.out = 200)
fixed <- grid[which.min(sapply(grid, function(k)
  evaluate_plan("f", rep(k, nrow(test)), test$rides)$cost))]

plans <- bind_rows(
  evaluate_plan("Fixed fleet", rep(fixed, nrow(test)), test$rides),
  evaluate_plan("Naive + margin", test$naive * (1 + margin), test$rides),
  evaluate_plan("Linear + margin", base$lm * (1 + margin), test$rides),
  evaluate_plan("Linear + CTA + margin", with_cta$lm * (1 + margin), test$rides))
cat(sprintf("\n--- Q3: margin %+.0f%%, fixed fleet %.0f bikes ---\n",
            100 * margin, fixed / rides_per_bike))
print(as.data.frame(plans), digits = 6)

theme_set(theme_minimal(base_size = 9) +
            theme(legend.position = "top", legend.title = element_blank(),
                  panel.grid.minor = element_blank()))

# the forecast figure : forecast vs actual
tibble(date = test$date, Actual = test$rides, `Linear + CTA` = with_cta$lm,
       `Random forest + CTA` = with_cta$rf, `Naive (last week)` = test$naive) |>
  pivot_longer(-date, names_to = "series", values_to = "rides") |>
  ggplot(aes(date, rides, colour = series)) +
  geom_line(linewidth = 0.5) +
  scale_colour_manual(values = c(Actual = "grey20", `Linear + CTA` = "#257de0",
                                 `Random forest + CTA` = "#f47230",
                                 `Naive (last week)` = "#00b894")) +
  scale_y_continuous(labels = scales::comma) +
  labs(x = "Date, Oct to Dec 2025", y = "Trips per day") +
  guides(colour = guide_legend(nrow = 2))
ggsave("fig7_forecast.png", width = 3.5, height = 2.6, dpi = 300, bg = "white")

#forgot to add code for the margin and cost, adding here
train_c <- filter(train, !is.na(cta_prev)) # get rid of the days without previous day CTA vals
cost <- function(cap, rpb, rev, actual = test$rides)  # using this as the cost rule for everything, remember rev is dollar value of a missed ride
  sum(pmax(actual - cap, 0)) * rev + sum(pmax(cap - actual, 0)) / rpb * idle_cost_bike 
best <- function(x, f) x[which.min(sapply(x, f))]

saving <- function(rpb, rev) {
  m <- best(margins, function(m) cost(with_cta$lm_train * (1 + m), rpb, rev, train_c$rides)) # inflate the jan-sep forecast by margin then price against real, best one stays
  k <- best(seq(min(test$rides), max(test$rides), length.out = 200), # hindsight func for the fixed fleet sizes (trying to 200)
            function(k) cost(rep(k, nrow(test)), rpb, rev))
  100 * (1 - cost(with_cta$lm * (1 + m), rpb, rev) / cost(rep(k, nrow(test)), rpb, rev))
}

range(outer(c(3, 6), c(2, 6), Vectorize(saving)))                # outer runs saving with those vals and we need vectorize so it can take them as vectors
best(margins, function(m) cost(with_cta$lm * (1 + m), 4, 4))     # finally print the cheapest margin for the oct-dec with our baseline