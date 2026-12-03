
rm(list =ls())
# ============================================================
# MONGOLIA 2026 PIT-TAG ANALYSIS
#
# Four objectives:
# 1. Hourly detection frequency and temperature patterns
# 2. Temperature vs. fish detection activity
# 3. Daily temperature ranges vs. overall detection frequency
# 4. Fish weight vs. detection activity and refuge use
#
# Antenna locations:
# A1 = Warmer area near the refuge entrance
# A2 = Colder area farther inside the refuge
#
# Study period: July 20 - August 5, 2026
# Timestamps: UTC
#
# Color convention:
# A1 = Orange (warmer)
# A2 = Blue (colder)
# ============================================================


# ------------------------------------------------------------
# 1. LOAD PACKAGES AND DATA
# ------------------------------------------------------------

library(dplyr)
library(tidyr)
library(lubridate)
library(ggplot2)
library(patchwork)

study_start <- as.Date("2026-07-20")
study_end <- as.Date("2026-08-05")

# Consistent antenna colors across all graphs
antenna_colors <- c(
  "A1" = "#D17A32",
  "A2" = "#3977A8"
)

temp_data <- read.csv(
  "processed_pit/antenna_temperatures.csv",
  stringsAsFactors = FALSE
)

pit_data <- read.csv(
  "processed_pit/pit_detections_clean.csv",
  stringsAsFactors = FALSE
)

fish_summary <- read.csv(
  "processed_pit/fish_detection_summary.csv",
  stringsAsFactors = FALSE
)


# ------------------------------------------------------------
# 2. PREPARE TEMPERATURE AND PIT DETECTION DATA
# ------------------------------------------------------------

# Keep temperature records from A1 and A2 during the study period
temp_check <- temp_data %>%
  mutate(
    datetime2 = ymd_hms(datetime2, tz = "UTC"),
    date = as.Date(datetime2, tz = "UTC")
  ) %>%
  filter(
    date >= study_start,
    date <= study_end,
    antenna_id %in% c("A1", "A2"),
    !is.na(datetime2),
    !is.na(temp_c)
  )

# Keep PIT detections from A1 and A2 during the study period
pit_check <- pit_data %>%
  mutate(
    datetime2 = ymd_hms(datetime2, tz = "UTC"),
    date = as.Date(datetime2, tz = "UTC"),
    hour = hour(datetime2)
  ) %>%
  filter(
    date >= study_start,
    date <= study_end,
    antenna_id %in% c("A1", "A2"),
    !is.na(datetime2)
  )


# ============================================================
# OBJECTIVE 1
# HOURLY DETECTION FREQUENCY AND TEMPERATURE
# ============================================================

# Average daily detection records for each hour of the day.
# This counts raw PIT records, including repeated reads.

pit_hourly_plot <- pit_check %>%
  group_by(date, hour) %>%
  summarise(
    detection_frequency = n(),
    .groups = "drop"
  ) %>%
  group_by(hour) %>%
  summarise(
    mean_detections = mean(detection_frequency),
    .groups = "drop"
  )

# Calculate average temperature for each hour.
# First average within each date, then across dates.

temp_hourly_plot <- temp_check %>%
  mutate(hour = hour(datetime2)) %>%
  group_by(date, hour, antenna_id) %>%
  summarise(
    daily_hourly_temp = mean(temp_c, na.rm = TRUE),
    .groups = "drop"
  ) %>%
  group_by(hour, antenna_id) %>%
  summarise(
    mean_temp = mean(daily_hourly_temp, na.rm = TRUE),
    .groups = "drop"
  )

# Graph: average detection frequency by hour

detection_hourly_graph <- ggplot(
  pit_hourly_plot,
  aes(x = hour, y = mean_detections)
) +
  geom_line(linewidth = 1, color = "#555555") +
  geom_point(size = 2, color = "#555555") +
  scale_x_continuous(
    breaks = 0:24,
    limits = c(0, 24)
  ) +
  labs(
    title = "Average Daily Detection Frequency by Hour",
    x = NULL,
    y = "Mean detection records"
  ) +
  theme_minimal(base_size = 12) +
  theme(
    plot.title = element_text(face = "bold"),
    axis.text.x = element_blank(),
    axis.ticks.x = element_blank()
  )

# Graph: average temperature by hour at each antenna

temperature_hourly_graph <- ggplot(
  temp_hourly_plot,
  aes(
    x = hour,
    y = mean_temp,
    color = antenna_id
  )
) +
  geom_line(linewidth = 1) +
  geom_point(size = 2) +
  scale_x_continuous(
    breaks = 0:24,
    limits = c(0, 24)
  ) +
  scale_color_manual(
    values = antenna_colors,
    labels = c(
      "A1" = "Warmer (A1)",
      "A2" = "Colder (A2)"
    )
  ) +
  labs(
    title = "Average Temperature by Hour",
    x = "Hour of Day",
    y = "Mean temperature (°C)",
    color = "Antenna"
  ) +
  theme_minimal(base_size = 12) +
  theme(
    plot.title = element_text(face = "bold")
  )

# Combine detection and temperature graphs

hourly_combined_graph <- detection_hourly_graph /
  temperature_hourly_graph +
  plot_layout(heights = c(1, 1))

print(hourly_combined_graph)


# ============================================================
# OBJECTIVE 2
# TEMPERATURE VS. FISH DETECTION ACTIVITY
# ============================================================

# Count unique fish detected during each hour at each antenna

pit_hourly <- pit_check %>%
  group_by(date, hour, antenna_id) %>%
  summarise(
    unique_fish = n_distinct(tag_id),
    total_reads = n(),
    .groups = "drop"
  )

# Calculate mean temperature during each hour at each antenna

temp_date_hourly <- temp_check %>%
  mutate(hour = hour(datetime2)) %>%
  group_by(date, hour, antenna_id) %>%
  summarise(
    mean_temp = mean(temp_c, na.rm = TRUE),
    temp_records = n(),
    .groups = "drop"
  )

# Match hourly fish detections with hourly temperatures

detection_temp <- inner_join(
  pit_hourly,
  temp_date_hourly,
  by = c("date", "hour", "antenna_id")
)

# Compare all dates with the period beginning July 24

plot_data <- bind_rows(
  detection_temp %>%
    mutate(period = "All dates (July 20 onward)"),

  detection_temp %>%
    filter(date >= as.Date("2026-07-24")) %>%
    mutate(period = "July 24 onward")
) %>%
  filter(
    !is.na(mean_temp),
    !is.na(unique_fish)
  ) %>%
  mutate(
    period = factor(
      period,
      levels = c(
        "All dates (July 20 onward)",
        "July 24 onward"
      )
    )
  )

# Calculate correlations between temperature and unique fish detected

correlation_results <- plot_data %>%
  group_by(period, antenna_id) %>%
  summarise(
    observations = n(),
    correlation = cor(mean_temp, unique_fish),
    .groups = "drop"
  )

print(correlation_results)

# Calculate regression results for each period and antenna

regression_results <- plot_data %>%
  group_by(period, antenna_id) %>%
  group_modify(~ {
    model <- lm(unique_fish ~ mean_temp, data = .x)
    model_summary <- summary(model)

    tibble(
      observations = nrow(.x),
      intercept = coef(model)[1],
      slope = coef(model)[2],
      R_squared = model_summary$r.squared,
      p_value = coef(model_summary)[2, 4]
    )
  }) %>%
  ungroup()

print(regression_results)

# Calculate regression lines manually for the graph

temperature_regression_lines <- plot_data %>%
  group_by(period, antenna_id) %>%
  group_modify(~ {
    model <- lm(unique_fish ~ mean_temp, data = .x)

    new_data <- data.frame(
      mean_temp = seq(
        min(.x$mean_temp),
        max(.x$mean_temp),
        length.out = 100
      )
    )

    tibble(
      mean_temp = new_data$mean_temp,
      predicted_detections = predict(
        model,
        newdata = new_data
      )
    )
  }) %>%
  ungroup()

# Graph: temperature vs. unique fish detected per hour

temperature_detection_graph <- ggplot(
  plot_data,
  aes(
    x = mean_temp,
    y = unique_fish,
    color = antenna_id
  )
) +
  geom_point(alpha = 0.45, size = 1.8) +
  geom_line(
    data = temperature_regression_lines,
    aes(
      x = mean_temp,
      y = predicted_detections,
      color = antenna_id
    ),
    linewidth = 1,
    inherit.aes = FALSE
  ) +
  facet_grid(period ~ antenna_id) +
  scale_color_manual(
    values = antenna_colors,
    guide = "none"
  ) +
  labs(
    title = "Temperature vs. Fish Detection Activity",
    x = "Mean temperature (°C)",
    y = "Unique fish detected per hour"
  ) +
  theme_minimal(base_size = 12) +
  theme(
    plot.title = element_text(face = "bold"),
    strip.text = element_text(face = "bold")
  )

print(temperature_detection_graph)



# ============================================================
# OBJECTIVE 3: DAILY DETECTION FREQUENCY AND TEMPERATURE RANGES
# ============================================================
# Compare daily raw PIT detection counts with daily temperature
# ranges for A1 and A2.
#
# A1 = warmer antenna (orange)
# A2 = colder antenna (blue)
#
# Detection counts include repeated PIT reads.

# ------------------------------------------------------------
# 1. Calculate daily detection frequency
# ------------------------------------------------------------

# Raw daily detections for each antenna
detection_daily_by_antenna <- pit_check %>%
  group_by(date, antenna_id) %>%
  summarise(
    detections = n(),
    .groups = "drop"
  )

# Combined daily detections across both antennas
detection_daily <- detection_daily_by_antenna %>%
  group_by(date) %>%
  summarise(
    detections = sum(detections),
    .groups = "drop"
  )

# Separate detection datasets
a1_detection_daily <- detection_daily_by_antenna %>%
  filter(antenna_id == "A1")

a2_detection_daily <- detection_daily_by_antenna %>%
  filter(antenna_id == "A2")


# ------------------------------------------------------------
# 2. Calculate daily minimum and maximum temperatures
# ------------------------------------------------------------

daily_temp_range <- temp_check %>%
  group_by(date, antenna_id) %>%
  summarise(
    min_temp = min(temp_c, na.rm = TRUE),
    max_temp = max(temp_c, na.rm = TRUE),
    .groups = "drop"
  )

# Separate temperature datasets
a1_temp_range <- daily_temp_range %>%
  filter(antenna_id == "A1")

a2_temp_range <- daily_temp_range %>%
  filter(antenna_id == "A2")


# ------------------------------------------------------------
# 3. Create overall daily detection graph
# ------------------------------------------------------------

detection_daily_graph <- ggplot(
  detection_daily,
  aes(x = date, y = detections)
) +
  geom_line(color = "grey40", linewidth = 0.7) +
  geom_point(color = "grey40", size = 1.5) +
  labs(
    title = "Daily Detection Frequency",
    x = NULL,
    y = "Total detections"
  ) +
  theme_bw() +
  theme(
    axis.text.x = element_blank(),
    axis.ticks.x = element_blank()
  )


# ------------------------------------------------------------
# 4. Create A1 and A2 daily temperature range graphs
# ------------------------------------------------------------

# A1: warmer antenna
a1_range_graph <- ggplot(
  a1_temp_range,
  aes(x = date)
) +
  geom_ribbon(
    aes(ymin = min_temp, ymax = max_temp),
    fill = "#D17A32",
    alpha = 0.2
  ) +
  geom_line(
    aes(y = min_temp),
    color = "#D17A32",
    linewidth = 0.7
  ) +
  geom_line(
    aes(y = max_temp),
    color = "#D17A32",
    linewidth = 0.7,
    linetype = "dashed"
  ) +
  labs(
    title = "A1 Daily Temperature Range",
    x = NULL,
    y = "Temperature (°C)"
  ) +
  theme_bw() +
  theme(
    axis.text.x = element_blank(),
    axis.ticks.x = element_blank()
  )

# A2: colder antenna
a2_range_graph <- ggplot(
  a2_temp_range,
  aes(x = date)
) +
  geom_ribbon(
    aes(ymin = min_temp, ymax = max_temp),
    fill = "#3977A8",
    alpha = 0.2
  ) +
  geom_line(
    aes(y = min_temp),
    color = "#3977A8",
    linewidth = 0.7
  ) +
  geom_line(
    aes(y = max_temp),
    color = "#3977A8",
    linewidth = 0.7,
    linetype = "dashed"
  ) +
  labs(
    title = "A2 Daily Temperature Range",
    x = "Date",
    y = "Temperature (°C)"
  ) +
  theme_bw()


# ------------------------------------------------------------
# 5. Combine overall detections and both temperature ranges
# ------------------------------------------------------------

combined_range_graph <-
  detection_daily_graph /
  a1_range_graph /
  a2_range_graph +
  plot_layout(heights = c(1, 1, 1))

print(combined_range_graph)


# ------------------------------------------------------------
# 6. Create separate A1 detection + temperature graph
# ------------------------------------------------------------

a1_detection_graph <- ggplot(
  a1_detection_daily,
  aes(x = date, y = detections)
) +
  geom_line(color = "#D17A32", linewidth = 0.7) +
  geom_point(color = "#D17A32", size = 1.5) +
  labs(
    title = "A1 Daily Detection Frequency",
    x = NULL,
    y = "Total detections"
  ) +
  theme_bw() +
  theme(
    axis.text.x = element_blank(),
    axis.ticks.x = element_blank()
  )

a1_combined_graph <-
  a1_detection_graph /
  a1_range_graph +
  plot_layout(heights = c(1, 1))

print(a1_combined_graph)


# ------------------------------------------------------------
# 7. Create separate A2 detection + temperature graph
# ------------------------------------------------------------

a2_detection_graph <- ggplot(
  a2_detection_daily,
  aes(x = date, y = detections)
) +
  geom_line(color = "#3977A8", linewidth = 0.7) +
  geom_point(color = "#3977A8", size = 1.5) +
  labs(
    title = "A2 Daily Detection Frequency",
    x = NULL,
    y = "Total detections"
  ) +
  theme_bw() +
  theme(
    axis.text.x = element_blank(),
    axis.ticks.x = element_blank()
  )

a2_combined_graph <-
  a2_detection_graph /
  a2_range_graph +
  plot_layout(heights = c(1, 1))

print(a2_combined_graph)


# ============================================================
# OBJECTIVE 4
# FISH WEIGHT VS. DETECTION ACTIVITY AND REFUGE USE
# ============================================================

# Keep fish with recorded weights.
# Calculate the proportion of detections at A2.

weight_data <- fish_summary %>%
  filter(!is.na(weight_g)) %>%
  mutate(
    A2_proportion = ifelse(
      A1_detections + A2_detections > 0,
      A2_detections / (A1_detections + A2_detections),
      NA_real_
    )
  )

# Graph 1: fish weight vs. total detection records

weight_detection_graph <- ggplot(
  weight_data,
  aes(x = weight_g, y = total_detections)
) +
  geom_point(size = 2.5, alpha = 0.8) +
  geom_smooth(method = "lm", se = TRUE) +
  labs(
    title = "Fish Weight vs. Overall Detection Frequency",
    x = "Fish weight (g)",
    y = "Total detection records"
  ) +
  theme_minimal(base_size = 12)

print(weight_detection_graph)

# Graph 2: fish weight vs. number of days detected

weight_days_graph <- ggplot(
  weight_data,
  aes(x = weight_g, y = days_detected)
) +
  geom_point(size = 2.5, alpha = 0.8) +
  geom_smooth(method = "lm", se = TRUE) +
  labs(
    title = "Fish Weight vs. Number of Days Detected",
    x = "Fish weight (g)",
    y = "Number of days detected"
  ) +
  theme_minimal(base_size = 12)

print(weight_days_graph)

# Graph 3: fish weight vs. proportion of detections at A2.
# This describes the distribution of detections, not time spent there.

weight_refuge_graph <- ggplot(
  filter(weight_data, !is.na(A2_proportion)),
  aes(x = weight_g, y = A2_proportion)
) +
  geom_point(size = 2.5, alpha = 0.8) +
  geom_smooth(method = "lm", se = TRUE) +
  coord_cartesian(ylim = c(0, 1)) +
  labs(
    title = "Fish Weight vs. Proportion of A2 Detections",
    x = "Fish weight (g)",
    y = "Proportion of detections at A2"
  ) +
  theme_minimal(base_size = 12)

print(weight_refuge_graph)

#############
# ============================================================
# OBJECTIVE 4B: WEIGHT RELATIONSHIPS, JULY 25 ONWARD
# ============================================================

# Get fish detection activity from July 25 onward
pit_july25_summary <- pit_check %>%
  filter(date >= as.Date("2026-07-25")) %>%
  group_by(tag_id) %>%
  summarise(
    total_detections_july25 = n(),
    days_detected_july25 = n_distinct(date),
    A1_detections_july25 = sum(antenna_id == "A1"),
    A2_detections_july25 = sum(antenna_id == "A2"),
    .groups = "drop"
  )

# Match detection activity with fish weights
weight_data_july25 <- fish_summary %>%
  select(tag_id, weight_g) %>%
  filter(!is.na(weight_g)) %>%
  inner_join(pit_july25_summary, by = "tag_id") %>%
  mutate(
    A2_proportion_july25 = ifelse(
      A1_detections_july25 + A2_detections_july25 > 0,
      A2_detections_july25 /
        (A1_detections_july25 + A2_detections_july25),
      NA_real_
    )
  )


# ------------------------------------------------------------
# 1. Weight vs. total detections
# ------------------------------------------------------------

weight_total_graph_july25 <- ggplot(
  weight_data_july25,
  aes(x = weight_g, y = total_detections_july25)
) +
  geom_point(size = 2) +
  geom_smooth(method = "lm", se = TRUE) +
  labs(
    title = "Fish Weight vs. Total Detections (July 25 Onward)",
    x = "Weight (g)",
    y = "Total detections"
  ) +
  theme_bw()

print(weight_total_graph_july25)


# ------------------------------------------------------------
# 2. Weight vs. days detected
# ------------------------------------------------------------

weight_days_graph_july25 <- ggplot(
  weight_data_july25,
  aes(x = weight_g, y = days_detected_july25)
) +
  geom_point(size = 2) +
  geom_smooth(method = "lm", se = TRUE) +
  labs(
    title = "Fish Weight vs. Days Detected (July 25 Onward)",
    x = "Weight (g)",
    y = "Days detected"
  ) +
  theme_bw()

print(weight_days_graph_july25)


# ------------------------------------------------------------
# 3. Weight vs. proportion of detections at A2
# ------------------------------------------------------------

weight_a2_graph_july25 <- ggplot(
  weight_data_july25,
  aes(x = weight_g, y = A2_proportion_july25)
) +
  geom_point(size = 2) +
  geom_smooth(method = "lm", se = TRUE) +
  labs(
    title = "Fish Weight vs. Proportion of A2 Detections (July 25 Onward)",
    x = "Weight (g)",
    y = "Proportion of detections at A2"
  ) +
  theme_bw()

print(weight_a2_graph_july25)


# ------------------------------------------------------------
# 4. Check sample size
# ------------------------------------------------------------

cat(
  "\nNumber of fish included:",
  nrow(weight_data_july25),
  "\n"
)

print(weight_data_july25)
)
# ============================================================
# END OF ANALYSIS
# ============================================================
