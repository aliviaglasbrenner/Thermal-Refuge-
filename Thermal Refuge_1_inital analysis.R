rm(list = ls())
# MONGOLIA 2026 PIT ANALYSIS: WARMER VS. COLDER WATER
# ============================================================
# A1 = WARMER region
# A2 = COLDER region / cold-water refuge
#
# This script analyzes July 20-August 5, 2026 only.
#
# IMPORTANT: The GRAPH CODE IS WRITTEN DIRECTLY BELOW EACH
# ANALYSIS. Each graph uses print(ggplot(...) + ...), so when
# you click Source in RStudio, it is drawn in the Plots pane.
#
# Non-graph results are combined into one final CSV table.
#
# Detection counts are not the same as separate visits or time
# spent in the refuge. Interpret them as detection patterns.
# ============================================================

library(dplyr)
library(tidyr)
library(lubridate)
library(ggplot2)
library(scales)

study_start <- as.Date("2026-07-20")
study_end   <- as.Date("2026-08-05")
study_dates <- seq(study_start, study_end, by = "day")

# Load the cleaned detections.
pit_clean <- read.csv(
  "processed_pit/pit_detections_clean.csv",
  stringsAsFactors = FALSE,
  check.names = FALSE
)

# Check required fields before proceeding.
required <- c("datetime2", "tag_id", "antenna_id")
missing_required <- setdiff(required, names(pit_clean))
if (length(missing_required) > 0) {
  stop("Missing required column(s): ",
       paste(missing_required, collapse = ", "))
}

# Parse timestamps and restrict to the confirmed field period.
pit_clean$datetime2 <- lubridate::ymd_hms(
  as.character(pit_clean$datetime2),
  tz = "UTC",
  quiet = TRUE
)

pit <- pit_clean %>%
  mutate(
    tag_id = as.character(tag_id),
    antenna_id = as.character(antenna_id)
  ) %>%
  filter(
    !is.na(datetime2),
    !is.na(tag_id), tag_id != "",
    as.Date(datetime2, tz = "UTC") >= study_start,
    as.Date(datetime2, tz = "UTC") <= study_end
  ) %>%
  mutate(
    date = as.Date(datetime2, tz = "UTC"),
    hour = lubridate::hour(datetime2),
    region = case_when(
      antenna_id == "A1" ~ "Warmer water (A1)",
      antenna_id == "A2" ~ "Colder water (A2)",
      TRUE ~ paste0("Other (", antenna_id, ")")
    )
  )

if (nrow(pit) == 0) {
  stop("No detections found between July 20 and August 5, 2026. Check datetime2.")
}

# Store all non-graph outputs for one final table.
results <- list()

to_long <- function(x, section, result_name) {
  x <- as.data.frame(x)
  x$row_in_result <- seq_len(nrow(x))
  tidyr::pivot_longer(
    tibble::as_tibble(x),
    cols = -row_in_result,
    names_to = "variable",
    values_to = "value",
    values_transform = list(value = as.character)
  ) %>%
    mutate(
      section = section,
      result = result_name,
      .before = 1
    ) %>%
    select(section, result, row_in_result, variable, value)
}

# ------------------------------------------------------------
# 1. BASIC DATA CHECKS
# ------------------------------------------------------------

data_check <- data.frame(
  records_in_analysis = nrow(pit),
  unique_fish = n_distinct(pit$tag_id),
  first_detection = as.character(min(pit$datetime2)),
  last_detection = as.character(max(pit$datetime2)),
  study_start = as.character(study_start),
  study_end = as.character(study_end)
)
results[[length(results) + 1]] <- to_long(
  data_check, "Data checks", "Study-period overview"
)

antenna_check <- pit %>%
  count(antenna_id, region, name = "records")
results[[length(results) + 1]] <- to_long(
  antenna_check, "Data checks", "Records by antenna"
)

# ------------------------------------------------------------
# 2. DAILY DETECTION PATTERNS
# ------------------------------------------------------------

daily <- pit %>%
  group_by(date) %>%
  summarise(
    detection_records = n(),
    unique_fish = n_distinct(tag_id),
    .groups = "drop"
  ) %>%
  complete(
    date = study_dates,
    fill = list(detection_records = 0L, unique_fish = 0L)
  ) %>%
  arrange(date)

results[[length(results) + 1]] <- to_long(
  daily, "Daily patterns", "Daily records and unique fish"
)

# GRAPH 1: Daily detection records.
print(
  ggplot(daily, aes(x = date, y = detection_records)) +
    geom_col(fill = "#3977A8", width = 0.8) +
    scale_x_date(
      limits = c(study_start, study_end),
      date_breaks = "2 days",
      date_labels = "%b %d"
    ) +
    scale_y_continuous(labels = comma) +
    labs(
      title = "Daily PIT Detection Records",
      subtitle = "July 20-August 5, 2026",
      x = "Date",
      y = "Detection records"
    ) +
    theme_minimal(base_size = 12) +
    theme(
      plot.title = element_text(face = "bold"),
      axis.text.x = element_text(angle = 45, hjust = 1)
    )
)

# GRAPH 2: Number of unique fish detected each day.
print(
  ggplot(daily, aes(x = date, y = unique_fish)) +
    geom_line(color = "#23856D", linewidth = 1) +
    geom_point(color = "#17634F", size = 2.5) +
    scale_x_date(
      limits = c(study_start, study_end),
      date_breaks = "2 days",
      date_labels = "%b %d"
    ) +
    scale_y_continuous(breaks = breaks_pretty()) +
    labs(
      title = "Unique Fish Detected Each Day",
      subtitle = "Each fish is counted once per day",
      x = "Date",
      y = "Unique fish"
    ) +
    theme_minimal(base_size = 12) +
    theme(
      plot.title = element_text(face = "bold"),
      axis.text.x = element_text(angle = 45, hjust = 1)
    )
)

#######################
# Daily unique fish at each antenna
daily_unique_by_antenna <- pit_clean %>%
  filter(
    datetime2 >= as.POSIXct("2026-07-20", tz = "UTC"),
    datetime2 < as.POSIXct("2026-08-06", tz = "UTC")
  ) %>%
  mutate(date = as.Date(datetime2)) %>%
  group_by(date, antenna_id) %>%
  summarise(
    unique_fish = n_distinct(tag_id),
    .groups = "drop"
  )

print(daily_unique_by_antenna)

# Graph: Daily unique fish at A1 vs A2
print(
  ggplot(daily_unique_by_antenna,
         aes(x = date, y = unique_fish, color = antenna_id)) +
    geom_line(linewidth = 1) +
    geom_point(size = 2) +
    scale_x_date(date_labels = "%b %d", date_breaks = "2 days") +
    labs(
      title = "Daily Unique Fish Detected at Each Antenna",
      x = "Date",
      y = "Number of Unique Fish",
      color = "Antenna"
    ) +
    theme_minimal()
)
# ------------------------------------------------------------
# 3. HOURLY DETECTION PATTERNS
# ------------------------------------------------------------

hourly <- pit %>%
  group_by(hour) %>%
  summarise(
    detection_records = n(),
    unique_fish = n_distinct(tag_id),
    .groups = "drop"
  ) %>%
  complete(
    hour = 0:23,
    fill = list(detection_records = 0L, unique_fish = 0L)
  ) %>%
  arrange(hour)

results[[length(results) + 1]] <- to_long(
  hourly, "Hourly patterns", "Records and fish by hour"
)

# GRAPH 3: Detection records by hour (UTC).
print(
  ggplot(hourly, aes(x = hour, y = detection_records)) +
    geom_col(fill = "#3977A8", width = 0.8) +
    scale_x_continuous(
      breaks = seq(0, 22, by = 2),
      limits = c(-0.5, 23.5)
    ) +
    scale_y_continuous(labels = comma) +
    labs(
      title = "PIT Detection Records by Hour",
      subtitle = "Time shown in UTC",
      x = "Hour of day (UTC)",
      y = "Detection records"
    ) +
    theme_minimal(base_size = 12) +
    theme(plot.title = element_text(face = "bold"))
)

# ------------------------------------------------------------
# 4. COMPARE WARMER A1 WITH COLDER A2
# ------------------------------------------------------------

antenna_observed <- pit %>%
  filter(antenna_id %in% c("A1", "A2")) %>%
  group_by(antenna_id, date) %>%
  summarise(
    detection_records = n(),
    unique_fish = n_distinct(tag_id),
    .groups = "drop"
  )

antenna_daily <- tidyr::expand_grid(
  antenna_id = c("A1", "A2"),
  date = study_dates
) %>%
  left_join(antenna_observed, by = c("antenna_id", "date")) %>%
  mutate(
    detection_records = coalesce(detection_records, 0L),
    unique_fish = coalesce(unique_fish, 0L),
    region = if_else(
      antenna_id == "A1",
      "Warmer water (A1)",
      "Colder water (A2)"
    )
  )

antenna_overall <- pit %>%
  filter(antenna_id %in% c("A1", "A2")) %>%
  group_by(antenna_id) %>%
  summarise(
    detection_records = n(),
    unique_fish = n_distinct(tag_id),
    days_with_detections = n_distinct(date),
    .groups = "drop"
  ) %>%
  mutate(
    region = if_else(
      antenna_id == "A1",
      "Warmer water (A1)",
      "Colder water (A2)"
    )
  )

results[[length(results) + 1]] <- to_long(
  antenna_overall, "Antenna comparison",
  "Overall warmer A1 versus colder A2"
)

# GRAPH 4: Daily records at warmer A1 and colder A2.
print(
  ggplot(
    antenna_daily,
    aes(x = date, y = detection_records, color = region, group = region)
  ) +
    geom_line(linewidth = 1) +
    geom_point(size = 1.8) +
    scale_color_manual(values = c(
      "Warmer water (A1)" = "#3977A8",
      "Colder water (A2)" = "#D17A32"
    )) +
    scale_x_date(
      limits = c(study_start, study_end),
      date_breaks = "2 days",
      date_labels = "%b %d"
    ) +
    scale_y_continuous(labels = comma) +
    labs(
      title = "Daily Detections: Warmer vs. Colder Water",
      x = "Date",
      y = "Detection records",
      color = "Antenna location"
    ) +
    theme_minimal(base_size = 12) +
    theme(
      plot.title = element_text(face = "bold"),
      axis.text.x = element_text(angle = 45, hjust = 1)
    )
)

# GRAPH 5: Unique fish at each antenna per day.
print(
  ggplot(
    antenna_daily,
    aes(x = date, y = unique_fish, color = region, group = region)
  ) +
    geom_line(linewidth = 1) +
    geom_point(size = 1.8) +
    scale_color_manual(values = c(
      "Warmer water (A1)" = "#3977A8",
      "Colder water (A2)" = "#D17A32"
    )) +
    scale_x_date(
      limits = c(study_start, study_end),
      date_breaks = "2 days",
      date_labels = "%b %d"
    ) +
    scale_y_continuous(breaks = breaks_pretty()) +
    labs(
      title = "Unique Fish Detected at Each Antenna",
      subtitle = "Each fish counted once per antenna per day",
      x = "Date",
      y = "Unique fish",
      color = "Antenna location"
    ) +
    theme_minimal(base_size = 12) +
    theme(
      plot.title = element_text(face = "bold"),
      axis.text.x = element_text(angle = 45, hjust = 1)
    )
)

# ------------------------------------------------------------
# 5. INDIVIDUAL FISH USE OF WARMER A1 AND COLDER A2
# ------------------------------------------------------------

fish_use <- pit %>%
  filter(antenna_id %in% c("A1", "A2")) %>%
  group_by(tag_id, antenna_id) %>%
  summarise(
    records = n(),
    days_detected = n_distinct(date),
    .groups = "drop"
  ) %>%
  pivot_wider(
    names_from = antenna_id,
    values_from = c(records, days_detected),
    names_glue = "{.value}_{antenna_id}",
    values_fill = 0
  )

# Add absent antenna columns if all detections came from one antenna.
for (nm in c("records_A1", "records_A2",
             "days_detected_A1", "days_detected_A2")) {
  if (!nm %in% names(fish_use)) fish_use[[nm]] <- 0L
}

fish_use <- fish_use %>%
  mutate(
    total_records_A1_A2 = records_A1 + records_A2,
    proportion_records_A2 = if_else(
      total_records_A1_A2 > 0,
      records_A2 / total_records_A1_A2,
      NA_real_
    ),
    proportion_records_A1 = if_else(
      total_records_A1_A2 > 0,
      records_A1 / total_records_A1_A2,
      NA_real_
    ),
    relative_detection = case_when(
      proportion_records_A2 > 0.5 ~ "More records at colder A2",
      proportion_records_A2 < 0.5 ~ "More records at warmer A1",
      proportion_records_A2 == 0.5 ~ "Equal A1 and A2 records",
      TRUE ~ "No A1/A2 detections"
    )
  ) %>%
  arrange(desc(proportion_records_A2), desc(total_records_A1_A2))

results[[length(results) + 1]] <- to_long(
  fish_use, "Individual fish",
  "Per-fish detections at warmer A1 and colder A2"
)

# GRAPH 6: For each fish, what proportion of A1/A2 records were at A2?
fish_a2_graph <- fish_use %>%
  filter(total_records_A1_A2 > 0) %>%
  arrange(proportion_records_A2) %>%
  mutate(tag_id = factor(tag_id, levels = tag_id))

print(
  ggplot(fish_a2_graph, aes(x = tag_id, y = proportion_records_A2)) +
    geom_col(fill = "#D17A32") +
    coord_flip() +
    scale_y_continuous(
      limits = c(0, 1),
      breaks = seq(0, 1, by = 0.25),
      labels = percent
    ) +
    labs(
      title = "Relative Detection Frequency at Colder A2",
      subtitle = "One bar per fish; based on A1 and A2 records",
      x = "PIT tag ID",
      y = "Proportion of records at A2"
    ) +
    theme_minimal(base_size = 11) +
    theme(plot.title = element_text(face = "bold"))
)

# ------------------------------------------------------------
# 6. TRANSITIONS BETWEEN WARMER A1 AND COLDER A2
# ------------------------------------------------------------

# Collapse same-fish reads at the exact same timestamp, then compare
# consecutive antenna locations for each fish.
sequence <- pit %>%
  filter(antenna_id %in% c("A1", "A2")) %>%
  group_by(tag_id, datetime2) %>%
  summarise(
    antenna = paste(sort(unique(antenna_id)), collapse = "+"),
    .groups = "drop"
  ) %>%
  arrange(tag_id, datetime2) %>%
  group_by(tag_id) %>%
  mutate(
    previous_antenna = lag(antenna),
    minutes_between = as.numeric(
      difftime(datetime2, lag(datetime2), units = "mins")
    )
  ) %>%
  ungroup()

transitions <- sequence %>%
  filter(
    previous_antenna %in% c("A1", "A2"),
    antenna %in% c("A1", "A2"),
    previous_antenna != antenna
  ) %>%
  mutate(
    transition = case_when(
      previous_antenna == "A1" & antenna == "A2" ~
        "Warmer A1 to colder A2",
      previous_antenna == "A2" & antenna == "A1" ~
        "Colder A2 to warmer A1"
    )
  )

transition_summary <- transitions %>%
  group_by(transition) %>%
  summarise(
    number_of_transitions = n(),
    median_minutes_between_detections =
      median(minutes_between, na.rm = TRUE),
    mean_minutes_between_detections =
      mean(minutes_between, na.rm = TRUE),
    minimum_minutes = min(minutes_between, na.rm = TRUE),
    maximum_minutes = max(minutes_between, na.rm = TRUE),
    .groups = "drop"
  )

results[[length(results) + 1]] <- to_long(
  transition_summary, "Transitions",
  "Intervals between consecutive A1/A2 detections"
)

# GRAPH 7: Distribution of short intervals between antenna changes.
# The 60-minute display limit makes the graph readable; the final
# results table reports summary statistics for all observed intervals.
short_transitions <- transitions %>%
  filter(
    is.finite(minutes_between),
    minutes_between >= 0,
    minutes_between <= 60
  )

if (nrow(short_transitions) > 0) {
  print(
    ggplot(short_transitions, aes(x = minutes_between)) +
      geom_histogram(
        binwidth = 1,
        fill = "#3977A8",
        color = "white",
        boundary = 0
      ) +
      facet_wrap(~ transition, ncol = 1) +
      labs(
        title = "Time Between Consecutive A1/A2 Detections",
        subtitle = "Intervals up to 60 minutes; time is not refuge residence time",
        x = "Minutes between detections",
        y = "Number of transitions"
      ) +
      theme_minimal(base_size = 12) +
      theme(plot.title = element_text(face = "bold"))
  )
}


# END
# ============================================================
