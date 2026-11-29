#Temperature vs divvy demand graph
library(tidyverse)
library(lubridate)

divvy <- read_csv(
  "data_clean/samuel_chicago_data/Bike_Data/divvy_hourly.csv"
)
weather <- read_csv(
  "data_clean/danicka_data/chicago_hourly_weather.csv",
  skip = 2
)

#Preparation
divvy <- divvy %>%
  mutate(
    date = as.Date(date),
    hour = as.integer(hour)
  )

weather <- weather %>%
  mutate(
    date = as.Date(time),
    hour = lubridate::hour(time)
  ) %>%
  rename(
    temperature = `temperature_2m (°C)`
  )

# 5. Join datasets using date and hour
temperature_demand <- divvy %>%
  inner_join(weather, by = c("date", "hour")) %>%
  drop_na(temperature, total)


#2D bin plot
ggplot(temperature_demand,
       aes(x = temperature, y = total)) +

  # Display concentration of observations
  geom_bin2d(bins = 40) +

  # Add linear regression trend line
  geom_smooth(
    method = "lm",
    colour = "red",
    linewidth = 1,
    se = TRUE
  ) +

  # Colour gradient
  scale_fill_viridis_c(
    trans = "sqrt",
    name = "Observation\nfrequency"
  ) +

  labs(
    title = "Relationship Between Temperature and Divvy Demand",
    subtitle = "Distribution of hourly Divvy rides across temperature levels",
    x = "Temperature (°C)",
    y = "Hourly Divvy Rides",
    caption = "Source: Divvy and Chicago hourly weather datasets"
  ) +

  coord_cartesian(ylim = c(0, NA)) +

  # Graph styling
  theme_minimal() +

  theme(
    plot.title = element_text(
      face = "bold",
      size = 14
    ),
    plot.subtitle = element_text(size = 11),
    axis.title = element_text(size = 11),
    legend.position = "right"
  )

# Pearson correlation test
cor.test(
  temperature_demand$temperature,
  temperature_demand$total,
  method = "pearson"
)

# Linear regression model
temperature_model <- lm(
  total ~ temperature,
  data = temperature_demand
)

# Display regression results
summary(temperature_model)

ggsave(
  filename = "figures/danicka_question/temperature_vs_divvy_demand.png",
  plot = last_plot(),
  width = 10,
  height = 7,
  dpi = 300
)


#Average Divvy Demand by Rainfall Category

divvy <- read_csv(
  "data_clean/samuel_chicago_data/Bike_Data/divvy_hourly.csv"
)

weather <- read_csv(
  "data_clean/danicka_data/chicago_hourly_weather.csv",
  skip = 2
)

divvy <- divvy %>%
  mutate(
    date = as.Date(date),
    hour = as.integer(hour)
  )

weather <- weather %>%
  mutate(
    date = as.Date(time),
    hour = lubridate::hour(time)
  )


rain_demand <- divvy %>%
  inner_join(weather, by = c("date", "hour")) %>%
  drop_na(`rain (mm)`, total)


rain_demand <- rain_demand %>%
  mutate(
    rainfall_category = case_when(
      `rain (mm)` == 0 ~ "No rain\n(0 mm)",
      `rain (mm)` <= 2 ~ "Light rain\n(>0–2 mm)",
      `rain (mm)` <= 5 ~ "Moderate rain\n(>2–5 mm)",
      `rain (mm)` > 5 ~ "Heavy rain\n(>5 mm)"
    ),

    rainfall_category = factor(
      rainfall_category,
      levels = c(
        "No rain\n(0 mm)",
        "Light rain\n(>0–2 mm)",
        "Moderate rain\n(>2–5 mm)",
        "Heavy rain\n(>5 mm)"
      )
    )
  )


rain_summary <- rain_demand %>%
  group_by(rainfall_category) %>%
  summarise(
    average_rides = mean(total, na.rm = TRUE),
    number_of_hours = n(),
    .groups = "drop"
  )

rain_plot <- ggplot(
  rain_summary,
  aes(
    x = rainfall_category,
    y = average_rides,
    fill = rainfall_category
  )
) +

  # Bars
  geom_col(
    width = 0.65,
    show.legend = FALSE
  ) +

  # Average rides above bars
  geom_text(
    aes(label = round(average_rides)),
    vjust = -0.6,
    fontface = "bold",
    size = 4
  ) +

  # Number of hourly observations
  geom_text(
    aes(label = paste0("n = ", number_of_hours)),
    vjust = -2.1,
    size = 3.2,
    colour = "grey40"
  ) +

  # Category colours
  scale_fill_manual(
    values = c(
      "No rain\n(0 mm)" = "#4C78A8",
      "Light rain\n(>0–2 mm)" = "#72A0C1",
      "Moderate rain\n(>2–5 mm)" = "#F2B66D",
      "Heavy rain\n(>5 mm)" = "#D97757"
    )
  ) +

  # Chart titles and labels
  labs(
    title = "Average Divvy Demand by Rainfall Category",
    subtitle = "Comparing hourly bike rides across different rainfall conditions",
    x = "Rainfall Category",
    y = "Average Hourly Divvy Rides",
    caption = paste(
      "Source: Divvy and Chicago hourly weather datasets (2025)",
      "Values above bars represent average hourly rides;",
      "n indicates the number of hourly observations."
    )
  ) +

  scale_y_continuous(
    expand = expansion(mult = c(0, 0.18))
  ) +

  theme_minimal() +

  theme(
    plot.title = element_text(
      face = "bold",
      size = 14
    ),
    plot.subtitle = element_text(size = 10),
    axis.title = element_text(size = 11),
    axis.text = element_text(size = 10),
    axis.text.x = element_text(
      size = 9,
      lineheight = 1.1
    ),
    panel.grid.major.x = element_blank(),
    panel.grid.minor = element_blank(),
    legend.position = "none",
    plot.caption = element_text(
      size = 8,
      colour = "grey40",
      hjust = 0
    )
  )

dir.create(
  "figures/danicka_question",
  recursive = TRUE,
  showWarnings = FALSE
)

ggsave(
  "figures/danicka_question/rainfall_vs_divvy_demand.png",
  plot = rain_plot,
  width = 11,
  height = 7,
  dpi = 300
)


#Average hourly divvy demand vs snowfall

library(tidyverse)
library(lubridate)


divvy <- read_csv(
  "data_clean/samuel_chicago_data/Bike_Data/divvy_hourly.csv"
)

weather <- read_csv(
  "data_clean/danicka_data/chicago_hourly_weather.csv",
  skip = 2
)

divvy <- divvy %>%
  mutate(
    date = as.Date(date),
    hour = as.integer(hour)
  )

weather <- weather %>%
  mutate(
    date = as.Date(time),
    hour = lubridate::hour(time)
  )

snow_demand <- divvy %>%
  inner_join(weather, by = c("date", "hour")) %>%
  drop_na(`snowfall (cm)`, total)

snow_demand <- snow_demand %>%
  mutate(
    snowfall_category = case_when(
      `snowfall (cm)` == 0 ~ "No snow\n(0 cm)",
      `snowfall (cm)` <= 0.2 ~ "Light snow\n(>0–0.2 cm)",
      `snowfall (cm)` > 0.2 ~ "Moderate/heavy snow\n(>0.2 cm)"
    ),

    snowfall_category = factor(
      snowfall_category,
      levels = c(
        "No snow\n(0 cm)",
        "Light snow\n(>0–0.2 cm)",
        "Moderate/heavy snow\n(>0.2 cm)"
      )
    )
  )

snow_summary <- snow_demand %>%
  group_by(snowfall_category) %>%
  summarise(
    average_rides = mean(total, na.rm = TRUE),
    number_of_hours = n(),
    .groups = "drop"
  )

# View results
print(snow_summary)

snow_plot <- ggplot(
  snow_summary,
  aes(
    x = snowfall_category,
    y = average_rides,
    fill = snowfall_category
  )
) +

  geom_col(
    width = 0.65,
    show.legend = FALSE
  ) +

  # Average rides above bars
  geom_text(
    aes(label = round(average_rides)),
    vjust = -0.6,
    fontface = "bold",
    size = 4
  ) +

  # Number of hourly observations
  geom_text(
    aes(label = paste0("n = ", number_of_hours)),
    vjust = -2.1,
    size = 3.2,
    colour = "grey40"
  ) +

  # Category colours
  scale_fill_manual(
    values = c(
      "No snow\n(0 cm)" = "#4C78A8",
      "Light snow\n(>0–0.2 cm)" = "#72A0C1",
      "Moderate/heavy snow\n(>0.2 cm)" = "#D97757"
    )
  ) +

  labs(
    title = "Average Divvy Demand by Snowfall Category",
    subtitle = "Comparing hourly bike rides across different snowfall conditions",
    x = "Snowfall Category",
    y = "Average Hourly Divvy Rides",
    caption = paste(
      "Source: Divvy and Chicago hourly weather datasets (2025)",
      "Values above bars represent average hourly rides;",
      "n indicates the number of hourly observations."
    )
  ) +

  scale_y_continuous(
    expand = expansion(mult = c(0, 0.18))
  ) +

  theme_minimal() +

  theme(
    plot.title = element_text(
      face = "bold",
      size = 14
    ),
    plot.subtitle = element_text(size = 10),
    axis.title = element_text(size = 11),
    axis.text = element_text(size = 10),
    axis.text.x = element_text(
      size = 9,
      lineheight = 1.1
    ),
    panel.grid.major.x = element_blank(),
    panel.grid.minor = element_blank(),
    legend.position = "none",
    plot.caption = element_text(
      size = 8,
      colour = "grey40",
      hjust = 0
    )
  )

dir.create(
  "figures/danicka_question",
  recursive = TRUE,
  showWarnings = FALSE
)

ggsave(
  "figures/danicka_question/snowfall_vs_divvy_demand.png",
  plot = snow_plot,
  width = 11,
  height = 7,
  dpi = 300
)



#Average hourly Traffic speed (mph) vs hourly divvy demand
# 1. Load packages
library(tidyverse)
library(lubridate)

divvy <- read_csv(
  "data_clean/samuel_chicago_data/Bike_Data/divvy_hourly.csv"
)

traffic <- read_csv(
  "data_clean/danicka_data/hourly_traffic.csv"
)


divvy <- divvy %>%
  mutate(
    date = as.Date(date),
    hour = as.integer(hour)
  )

traffic_hourly <- traffic %>%
  group_by(DATE, HOUR) %>%
  summarise(
    AVG_SPEED = weighted.mean(
      AVG_SPEED,
      w = TOTAL_READINGS,
      na.rm = TRUE
    ),
    TOTAL_READINGS = sum(TOTAL_READINGS, na.rm = TRUE),
    .groups = "drop"
  ) %>%
  mutate(
    DATE = as.Date(DATE),
    HOUR = as.integer(HOUR)
  )

traffic_demand <- divvy %>%
  inner_join(
    traffic_hourly,
    by = c("date" = "DATE", "hour" = "HOUR")
  ) %>%
  drop_na(AVG_SPEED, total)

# Check data
print(head(traffic_demand))
print(nrow(traffic_demand))

traffic_plot <- ggplot(
  traffic_demand,
  aes(
    x = AVG_SPEED,
    y = total
  )
) +

  # Individual hourly observations
  geom_point(
    alpha = 0.25,
    colour = "#4C78A8",
    size = 1.5
  ) +

  # Linear regression line
  geom_smooth(
    method = "lm",
    colour = "#D97757",
    linewidth = 1.1,
    se = TRUE
  ) +

  # Titles and labels
  labs(
    title = "Traffic Speed vs Divvy Demand",
    subtitle = "Relationship between average hourly traffic speed and bike rides",
    x = "Average Hourly Traffic Speed (mph)",
    y = "Hourly Divvy Rides",
    caption = "Source: Divvy and Chicago traffic datasets (2025)"
  ) +

  # Chart styling
  theme_minimal() +

  theme(
    plot.title = element_text(
      face = "bold",
      size = 14
    ),
    plot.subtitle = element_text(size = 10),
    axis.title = element_text(size = 11),
    axis.text = element_text(size = 10),
    panel.grid.minor = element_blank(),
    plot.caption = element_text(
      size = 8,
      colour = "grey40"
    )
  )

dir.create(
  "figures/danicka_question",
  recursive = TRUE,
  showWarnings = FALSE
)

ggsave(
  "figures/danicka_question/traffic_speed_vs_divvy_demand.png",
  plot = traffic_plot,
  width = 10,
  height = 7,
  dpi = 300
)



#Correlation between all the factors

correlation_data <- combined_data %>%
  select(
    temperature,
    rain,
    snowfall,
    AVG_SPEED,
    total
  )


correlation_matrix <- cor(
  correlation_data,
  use = "complete.obs",
  method = "pearson"
)

print(round(correlation_matrix, 2))

# Convert matrix into long format in Heatmap form
correlation_long <- as.data.frame(
  as.table(correlation_matrix)
)

colnames(correlation_long) <- c(
  "Variable1",
  "Variable2",
  "Correlation"
)

correlation_plot <- ggplot(
  correlation_long,
  aes(
    x = Variable1,
    y = Variable2,
    fill = Correlation
  )
) +

  geom_tile(
    colour = "white",
    linewidth = 0.8
  ) +

  geom_text(
    aes(label = round(Correlation, 2)),
    colour = "black",
    size = 4
  ) +

  scale_fill_gradient2(
    low = "#D97757",
    mid = "white",
    high = "#4C78A8",
    midpoint = 0,
    limits = c(-1, 1),
    name = "Correlation"
  ) +

  labs(
    title = "Correlation Between Divvy Demand and External Factors",
    subtitle = "Pearson correlation coefficients for hourly observations",
    x = NULL,
    y = NULL,
    caption = "Source: Divvy, Chicago weather and traffic datasets (2025)"
  ) +

  theme_minimal() +

  theme(
    plot.title = element_text(
      face = "bold",
      size = 14
    ),
    plot.subtitle = element_text(size = 10),
    axis.text.x = element_text(
      angle = 35,
      hjust = 1,
      size = 9
    ),
    axis.text.y = element_text(size = 9),
    panel.grid = element_blank(),
    plot.caption = element_text(
      size = 8,
      colour = "grey40"
    )
  )

correlation_plot

ggsave(
  "figures/danicka_question/correlation_heatmap.png",
  plot = correlation_plot,
  width = 10,
  height = 8,
  dpi = 300
)
