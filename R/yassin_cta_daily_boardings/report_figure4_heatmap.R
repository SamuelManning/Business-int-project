library(tidyverse)
library(lubridate)

dir.create("figures/report", showWarnings = FALSE, recursive = TRUE)


# ---- 1. Read the three hourly tables ----
divvy <- read_csv("data_clean/samuel_chicago_data/Bike_Data/divvy_hourly.csv",
                  show_col_types = FALSE) %>%
  mutate(date = as.Date(date), hour = as.integer(hour))

weather <- read_csv("data_clean/danicka_data/chicago_hourly_weather.csv",
                    skip = 2, show_col_types = FALSE) %>%
  mutate(date = as.Date(time), hour = hour(time)) %>%
  select(date, hour,
         temperature = `temperature_2m (°C)`,
         rain        = `rain (mm)`,
         snowfall    = `snowfall (cm)`)

traffic <- read_csv("data_clean/danicka_data/hourly_traffic.csv",
                    show_col_types = FALSE)

# one citywide speed per hour = simple average of the regions
traffic_hourly <- traffic %>%
  mutate(DATE = as.Date(DATE), HOUR = as.integer(HOUR)) %>%
  group_by(DATE, HOUR) %>%
  summarise(traffic_speed = mean(AVG_SPEED, na.rm = TRUE), .groups = "drop")


# ---- 2. Join everything by date and hour ----
combined_data <- divvy %>%
  inner_join(weather, by = c("date", "hour")) %>%
  inner_join(traffic_hourly, by = c("date" = "DATE", "hour" = "HOUR")) %>%
  drop_na(temperature, rain, snowfall, traffic_speed, total)

nrow(combined_data)   # number of hours used (about 8,675)


# ---- 3. Correlation matrix ----
correlation_matrix <- combined_data %>%
  select(Temperature     = temperature,
         Rainfall        = rain,
         Snowfall        = snowfall,
         `Traffic speed` = traffic_speed,
         `Divvy trips`   = total) %>%
  cor(method = "pearson")

print(round(correlation_matrix, 2))
# expected row "Divvy trips": 0.58, -0.03, -0.10, -0.53, 1


# ---- 4. Heatmap ----
var_order <- colnames(correlation_matrix)

correlation_long <- as.data.frame(as.table(correlation_matrix)) %>%
  rename(Variable1 = Var1, Variable2 = Var2, Correlation = Freq) %>%
  mutate(Variable1 = factor(Variable1, levels = var_order),
         Variable2 = factor(Variable2, levels = rev(var_order)))

fig4 <- ggplot(correlation_long, aes(Variable1, Variable2, fill = Correlation)) +
  geom_tile(colour = "white", linewidth = 0.6) +
  geom_text(aes(label = sprintf("%.2f", Correlation)), size = 2.6) +
  scale_fill_gradient2(low = "#D97757", mid = "white", high = "#4C78A8",
                       midpoint = 0, limits = c(-1, 1), name = "r") +
  labs(x = NULL, y = NULL) +
  theme_minimal(base_size = 9) +
  theme(axis.text.x = element_text(angle = 35, hjust = 1),
        panel.grid = element_blank(),
        legend.key.height = unit(0.5, "cm"))

fig4
ggsave("figures/report/fig4_correlation_heatmap.png", fig4,
       width = 3.5, height = 2.9, dpi = 300, bg = "white")

# Done: figures/report/fig4_correlation_heatmap.png
