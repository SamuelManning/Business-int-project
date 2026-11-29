library(readr)
library(dplyr)
library(lubridate)

traffic <- read_csv(file.choose(), show_col_types = FALSE)

traffic$TIME <- mdy_hms(traffic$TIME, quiet = TRUE)

traffic_2025 <- traffic %>%
  filter(
    !is.na(TIME),
    year(TIME) == 2025
  )

traffic_2025 <- traffic_2025 %>%
  select(
    TIME,
    REGION_ID,
    SPEED,
    REGION,
    BUS_COUNT,
    NUM_READS,
    HOUR,
    DAY_OF_WEEK,
    MONTH,
    DESCRIPTION
  )
arrange(TIME)

print(head(traffic_2025))

print(range(traffic_2025$TIME, na.rm = TRUE))

print(traffic_2025 %>% count(MONTH))

write_csv(
  traffic_2025,
  "traffic_congestion_2025.csv"
)

# Read traffic data
traffic <- read_csv(
  "data_clean/danicka_data/traffic_congestion_2025.csv"
)

# combining traffic data by day
daily_traffic <- traffic %>%
  mutate(DATE = as.Date(TIME)) %>%
  group_by(DATE) %>%
  summarise(
    AVG_SPEED = mean(SPEED, na.rm = TRUE),
    AVG_BUS_COUNT = mean(BUS_COUNT, na.rm = TRUE),
    AVG_NUM_READS = mean(NUM_READS, na.rm = TRUE),
    .groups = "drop"
  ) %>%
  arrange(DATE)

write_csv(
  daily_traffic,
  "data_clean/danicka_data/daily_traffic.csv"
)

# Checking the avg_speed quantiles
summary(daily_traffic$AVG_SPEED)

quantile(
  daily_traffic$AVG_SPEED,
  probs = c(0.25, 0.50, 0.75),
  na.rm = TRUE
)
# This gave too similar traffic speeds of 25th percentile - 23.52, Median - 23.72, 75th percentile - 23.98

# need to check individual traffic speeds
summary(traffic$SPEED)

quantile(
  traffic$SPEED,
  probs = c(0.25, 0.50, 0.75),
  na.rm = TRUE
) # gave more varied speeds - 25th - 21.82, mediaun - 25.23, 75th - 27.95

# Examine unusually high speeds
traffic %>%
  filter(SPEED > 60) %>%
  select(TIME, SPEED, REGION, DESCRIPTION) %>%
  arrange(desc(SPEED)) %>%
  print(n = 20) # 204 records over 100mph which is unusual

# Count zero-speed observations
sum(traffic$SPEED == 0, na.rm = TRUE) # 103,879 when speed is 0

# which zero speeds actually have traffic readings
traffic %>%
  filter(SPEED == 0) %>%
  summarise(
    TOTAL_ZERO_SPEED = n(),
    AVG_NUM_READS = mean(NUM_READS, na.rm = TRUE),
    MIN_READS = min(NUM_READS, na.rm = TRUE),
    MAX_READS = max(NUM_READS, na.rm = TRUE)
  )

# need to see if the zero speed reads are concentrated in areas
traffic %>%
  filter(SPEED == 0) %>%
  group_by(REGION) %>%
  summarise(
    ZERO_SPEED_COUNT = n(),
    AVG_NUM_READS = mean(NUM_READS, na.rm = TRUE),
    .groups = "drop"
  ) %>%
  arrange(desc(ZERO_SPEED_COUNT))

# calculating the percentage of zero-speed observations per region
traffic %>%
  group_by(REGION) %>%
  summarise(
    TOTAL_RECORDS = n(),
    ZERO_SPEED = sum(SPEED == 0, na.rm = TRUE),
    ZERO_SPEED_PERCENT = round(
      (ZERO_SPEED / TOTAL_RECORDS) * 100, 2
    ),
    .groups = "drop"
  ) %>%
  arrange(desc(ZERO_SPEED_PERCENT))


# improving the daily traffic table to include zero speed observations and moving observations

daily_traffic <- traffic %>%
  mutate(DATE = as.Date(TIME)) %>%
  group_by(DATE) %>%
  summarise(
    AVG_SPEED_ALL = mean(SPEED, na.rm = TRUE),
    AVG_SPEED_MOVING = mean(
      SPEED[SPEED > 0],
      na.rm = TRUE
    ),
    ZERO_SPEED_PERCENT = mean(
      SPEED == 0,
      na.rm = TRUE
    ) * 100,
    .groups = "drop"
  ) %>%
  arrange(DATE)

write_csv(
  daily_traffic,
  "data_clean/danicka_data/daily_traffic.csv"
)

# turning the traffic congestion to hourly
traffic <- read_csv("data_clean/danicka_data/traffic_congestion_2025.csv")

traffic <- traffic %>%
  mutate(TIME = ymd_hms(TIME, tz = "UTC"))

hourly_traffic <- traffic %>%
  mutate(
    DATE = as.Date(TIME),
    DAY_OF_WEEK = wday(TIME, label = TRUE, abbr = FALSE),
    HOUR = hour(TIME)
  ) %>%
  group_by(DATE, DAY_OF_WEEK, HOUR, REGION_ID, REGION) %>%
  summarise(
    AVG_SPEED = mean(SPEED[SPEED > 0 & SPEED <= 60], na.rm = TRUE),
    ZERO_SPEED_PERCENT = mean(SPEED == 0, na.rm = TRUE) * 100,
    TOTAL_READINGS = n(),
    .groups = "drop"
  ) %>%
  arrange(DATE, HOUR, REGION_ID)

write_csv(
  hourly_traffic,
  "data_clean/danicka_data/hourly_traffic.csv"
)


# traffic speed heatmap

library(tidyverse)
hourly_traffic <- read_csv(
  "data_clean/danicka_data/hourly_traffic.csv"
)

speed_heatmap <- hourly_traffic %>%
  group_by(DAY_OF_WEEK, HOUR) %>%
  summarise(
    AVG_SPEED = weighted.mean(
      AVG_SPEED,
      TOTAL_READINGS,
      na.rm = TRUE
    ),
    .groups = "drop"
  )

speed_heatmap$DAY_OF_WEEK <- factor(
  speed_heatmap$DAY_OF_WEEK,
  levels = c(
    "Monday", "Tuesday", "Wednesday",
    "Thursday", "Friday", "Saturday", "Sunday"
  )
)

# Create heatmap
speed_graph <- ggplot(
  speed_heatmap,
  aes(
    x = HOUR,
    y = DAY_OF_WEEK,
    fill = AVG_SPEED
  )
) +
  geom_tile(colour = "white", linewidth = 0.3) +
  scale_x_continuous(
    breaks = seq(0, 23, by = 2)
  ) +
  scale_fill_gradient(
    low = "firebrick",
    high = "lightgreen",
    name = "Average Speed"
  ) +
  labs(
    title = "Chicago Traffic Speed by Day and Hour",
    x = "Hour of Day",
    y = "Day of Week"
  ) +
  theme_minimal() +
  theme(
    plot.title = element_text(
      face = "bold",
      size = 14
    ),
    panel.grid = element_blank()
  )

ggsave(
  "figures/danicka_traffic/traffic_speed_heatmap.png",
  plot = speed_graph,
  width = 12,
  height = 6,
  dpi = 300
)


# daily traffic
daily_traffic <- daily_traffic %>%
  mutate(DATE = dmy(DATE))


congestion_graph <- ggplot(
  daily_traffic,
  aes(x = DATE, y = ZERO_SPEED_PERCENT)
) +
  geom_line(linewidth = 0.6) +
  labs(
    title = "Daily Traffic Congestion in Chicago (2025)",
    x = "Date",
    y = "Zero Speed Readings (%)"
  ) +
  scale_x_date(
    date_breaks = "1 month",
    date_labels = "%b"
  ) +
  theme_minimal() +
  theme(
    plot.title = element_text(
      face = "bold",
      size = 14
    )
  )

print(congestion_graph)

ggsave(
  "figures/danicka_traffic/daily_traffic_congestion.png",
  plot = congestion_graph,
  width = 12,
  height = 6,
  dpi = 300
)
