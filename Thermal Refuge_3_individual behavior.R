# ============================================================
# MONGOLIA 2026 PIT-TAG THERMAL REFUGE ANALYSIS
#
# Purpose
#   Relate PIT-tagged fish detections at a cold-water refuge to mainstem
#   stream temperature. A1 = warmer refuge entrance, A2 = cooler refuge
#   interior.
#
# Inputs (paths set in section 0)
#   processed_pit/pit_detections_clean.csv    PIT reads (datetime2, antenna_id, tag_id)
#   processed_pit/fish_detection_summary.csv  fish metadata (tag_id, species, weight_g, ...)
#   eg_mainstem.csv                           mainstem temperature logger (10-min)
#
# Outputs
#   Graphs and tables are printed to the session; no files are written.
#
# Key assumptions
#   * Timing: every clock assumption lives in section 0 and is applied
#     once, in section 2. Section 1 prints diagnostics on the RAW clock
#     faces so offsets can be checked before time-of-day graphs are trusted.
#   * PIT records are recorded tag reads, not confirmed visits, and A1/A2
#     proportions are proportions of reads, not time spent at an antenna.
#   * Temperature summaries use complete logger days only (section 2).
# ============================================================

rm(list = ls())

library(dplyr)
library(tidyr)
library(lubridate)
library(ggplot2)
library(patchwork)
library(scales)

# ------------------------------------------------------------
# 0. SETTINGS
# ------------------------------------------------------------

input_files <- c(
  pit    = "processed_pit/pit_detections_clean.csv",
  fish   = "processed_pit/fish_detection_summary.csv",
  logger = "eg_mainstem.csv"
)
stopifnot(all(file.exists(input_files)))

# Clock offsets: hours a dataset's clock face is ahead of true UTC.
# Current best-supported reading, NOT yet confirmed by an independent anchor
# (tag release time, reader pull time, reader clock settings).
pit_clock_offset_h    <- 8    # datetime2 face = Mongolia local time (UTC+8);
                              # the "Z" suffix is treated as misleading. Use 0
                              # if the reader clock was truly UTC.
logger_clock_offset_h <- -6   # logger header: GMT-06:00
analysis_offset_h     <- 8    # clock for ALL graphs (0 = midnight on it);
                              # 8 = Mongolia local time. With these values the
                              # PIT face is plotted unshifted and the logger
                              # moves +14 h onto the same clock.
site_lon <- 100.5             # approx. longitude (deg E); solar check only

fish_start       <- as.Date("2026-07-20")
comparison_start <- as.Date("2026-07-26")   # logger overlap begins
study_end        <- as.Date("2026-08-05")

detection_bin_min <- 5      # bin width (min) for detection-frequency graphs
min_day_coverage  <- 0.95   # fraction of expected logger readings for a day
                            # to count as "complete"
run_timing_diagnostics <- TRUE

# Shared plotting objects
a1_color   <- "#D17A32"     # antenna A1
a2_color   <- "#3977A8"     # antenna A2
temp_color <- "#B2182B"     # mainstem temperature (distinct from antennas)
read_color <- "#777777"     # detection counts

clock_tz    <- "UTC"        # container only: times are stored as clock faces
                            # on the analysis clock, so hour() and as.Date()
                            # read them directly
clock_label <- paste0("UTC", ifelse(analysis_offset_h >= 0, "+", ""),
                      analysis_offset_h)
clock_xlab  <- paste0("Local time (24-hour clock, ", clock_label, ")")

scale_x_hours <- scale_x_continuous(breaks = 0:24, limits = c(0, 24),
                                    expand = c(0, 0))
theme_pit <- theme_bw() +
  theme(plot.title = element_text(face = "bold"),
        panel.grid.minor = element_blank())
angled_x <- theme(axis.text.x = element_text(angle = 45, hjust = 1))

# ------------------------------------------------------------
# 1. IMPORT RAW DATA AND TIMING DIAGNOSTICS (no conversion yet)
# ------------------------------------------------------------

pit_raw <- read.csv(input_files[["pit"]], stringsAsFactors = FALSE) %>%
  as_tibble()   # tibbles so print(n = ...) works on downstream tables
stopifnot(all(c("datetime2", "antenna_id", "tag_id") %in% names(pit_raw)))

# face_time = the clock face exactly as written (any "Z" is ignored here)
pit_face <- pit_raw %>%
  mutate(face_time = ymd_hms(datetime2, tz = clock_tz, quiet = TRUE)) %>%
  filter(!is.na(face_time), antenna_id %in% c("A1", "A2"))

# Logger file: two header lines; column 2 = timestamp, column 3 = temperature.
# Rows with missing temperature or event text (e.g. "Logged") are dropped.
logger_face <- read.csv(input_files[["logger"]], skip = 2, header = FALSE,
                        fill = TRUE, stringsAsFactors = FALSE) %>%
  as_tibble() %>%
  transmute(
    face_time = mdy_hms(as.character(V2), tz = clock_tz, quiet = TRUE),
    temp_c = suppressWarnings(as.numeric(V3))
  ) %>%
  filter(!is.na(face_time), !is.na(temp_c))

if (run_timing_diagnostics) {
  # 1a. Raw header lines and timestamp strings
  print(readLines(input_files[["logger"]], n = 4))
  print(head(pit_raw$datetime2, 3))

  # 1b. Hour of day on the RAW faces: PIT reads and logger temperature
  # (PIT restricted to the logger's dates so the two are comparable)
  raw_hours <- pit_face %>%
    filter(as.Date(face_time) >= as.Date(min(logger_face$face_time))) %>%
    count(hour = hour(face_time), name = "pit_reads") %>%
    full_join(
      logger_face %>%
        group_by(d = as.Date(face_time), hour = hour(face_time)) %>%
        summarise(t = mean(temp_c), .groups = "drop") %>%
        group_by(hour) %>%
        summarise(mean_temp_c = round(mean(t), 2), .groups = "drop"),
      by = "hour"
    ) %>%
    complete(hour = 0:23) %>%
    arrange(hour)
  print(raw_hours, n = 24)

  # 1c. PIT reader gaps over 1 h (raw faces): compare with known on/off times
  pit_face %>%
    arrange(face_time) %>%
    mutate(gap_start = lag(face_time),
           gap_h = as.numeric(difftime(face_time, gap_start, units = "hours"))) %>%
    filter(gap_h > 1) %>%
    select(gap_start, gap_end = face_time, gap_h) %>%
    print(n = 50)

  # 1d. First/last PIT read (raw face): compare with install/removal times
  print(range(pit_face$face_time))

  # 1e. Solar plausibility check of the logger clock (NOT a correction).
  # Stream temperature typically peaks ~15-17 h solar time, and solar time is
  # about UTC + lon/15; this prints the logger offset that the peak implies
  # (+/- ~2 h).
  peak_hour <- raw_hours$hour[which.max(raw_hours$mean_temp_c)]
  implied_logger_offset <- ((peak_hour + 0.5 - (16 - site_lon / 15)) + 12) %% 24 - 12
  cat("\nLogger peak (raw face) at hour", peak_hour,
      "-> implied logger offset about", round(implied_logger_offset),
      "h; file states", logger_clock_offset_h, "\n")

  # 1f. Shift scan: share of PIT reads inside an expected daytime window
  # (05:30-20:30) for each candidate shift. shift_h = hours added to the raw
  # datetime2 face (= analysis_offset_h - pit_clock_offset_h). Corroboration
  # only; confirm with an independent anchor.
  active_window <- c(5.5, 20.5)
  face_h <- hour(pit_face$face_time) + minute(pit_face$face_time) / 60
  shift_scan <- tibble(
    shift_h = 0:23,
    share_in_window = sapply(0:23, function(s) {
      h <- (face_h + s) %% 24
      mean(h >= active_window[1] & h < active_window[2])
    })
  ) %>% arrange(desc(share_in_window))
  print(head(shift_scan, 4))
}

# ------------------------------------------------------------
# 2. APPLY THE CLOCK SETTINGS ONCE; RESTRICT TEMPERATURE TO COMPLETE DAYS
# ------------------------------------------------------------

# new face = old face + (analysis offset - the dataset's own offset)
pit_local <- pit_face %>%
  mutate(
    datetime_local = face_time + dhours(analysis_offset_h - pit_clock_offset_h),
    local_date = as.Date(datetime_local),
    local_hour = hour(datetime_local),
    local_minute = minute(datetime_local)
  )

pit_full_period <- pit_local %>%
  filter(local_date >= fish_start, local_date <= study_end)
pit_comparison_period <- pit_local %>%
  filter(local_date >= comparison_start, local_date <= study_end)

logger_interval_min <- median(diff(as.numeric(sort(logger_face$face_time)))) / 60

stream_temp_all <- logger_face %>%
  mutate(
    datetime_local = face_time + dhours(analysis_offset_h - logger_clock_offset_h),
    local_date = as.Date(datetime_local),
    local_hour = hour(datetime_local),
    local_minute = minute(datetime_local)
  ) %>%
  filter(local_date >= comparison_start, local_date <= study_end)

# The logger starts and ends mid-day. Partial days bias daily ranges and make
# hourly means average different sets of days, so only days with near-complete
# coverage are retained for every temperature summary.
complete_days <- stream_temp_all %>%
  count(local_date) %>%
  filter(n >= min_day_coverage * 1440 / logger_interval_min) %>%
  pull(local_date)

stream_temp <- stream_temp_all %>% filter(local_date %in% complete_days)

cat("\nAnalysis clock:", clock_label, "\n")
cat("PIT reads (A1 + A2):", nrow(pit_local), "| first:",
    format(min(pit_local$datetime_local)), "| last:",
    format(max(pit_local$datetime_local)), "\n")
cat("Logger:", length(complete_days), "complete days retained;",
    n_distinct(stream_temp_all$local_date) - length(complete_days),
    "partial day(s) excluded | range",
    round(min(stream_temp$temp_c), 2), "to",
    round(max(stream_temp$temp_c), 2), "\u00B0C\n")

# ------------------------------------------------------------
# 3. PIT DETECTION FREQUENCY (all A1 + A2 reads, including untagged reads)
# ------------------------------------------------------------

hourly_full <- pit_full_period %>%
  count(local_hour, name = "detections") %>%
  complete(local_hour = 0:23, fill = list(detections = 0)) %>%
  mutate(period = "July 20 - August 5")

hourly_comparison <- pit_comparison_period %>%
  count(local_hour, name = "detections") %>%
  complete(local_hour = 0:23, fill = list(detections = 0)) %>%
  mutate(period = "July 26 - August 5")

hourly_all <- bind_rows(hourly_full, hourly_comparison)
print(hourly_all %>% arrange(period, local_hour), n = 48)

print(
  hourly_all %>%
    filter(local_hour >= 15) %>%
    group_by(period) %>%
    summarise(detections_from_15 = sum(detections), .groups = "drop")
)

# Graphs use fine time-of-day bins summed across dates; tables above are hourly.
make_detection_graph <- function(data, graph_title) {
  n_bins <- 1440 / detection_bin_min
  data %>%
    count(bin = floor((local_hour * 60 + local_minute) / detection_bin_min),
          name = "detections") %>%
    complete(bin = 0:(n_bins - 1), fill = list(detections = 0)) %>%
    ggplot(aes(x = (bin + 0.5) * detection_bin_min / 60, y = detections)) +
    geom_col(fill = read_color, width = detection_bin_min / 60) +
    scale_x_hours +
    labs(
      title = graph_title,
      subtitle = paste0("Combined recorded detections from A1 and A2, ",
                        detection_bin_min, "-minute bins"),
      x = clock_xlab,
      y = "Number of PIT detection records"
    ) +
    theme_pit
}

hourly_full_graph <- make_detection_graph(
  pit_full_period, "PIT Detection Frequency: July 20 - August 5")
print(hourly_full_graph)

hourly_comparison_graph <- make_detection_graph(
  pit_comparison_period, "PIT Detection Frequency: July 26 - August 5")
print(hourly_comparison_graph)

# ------------------------------------------------------------
# 4. AVERAGE MAINSTEM TEMPERATURE BY HOUR (complete days)
# ------------------------------------------------------------

# Average within each date-hour first, then across dates, so no day
# contributes more than any other.
stream_daily_hourly <- stream_temp %>%
  group_by(local_date, local_hour) %>%
  summarise(daily_hourly_temp = mean(temp_c), .groups = "drop")

temperature_summary <- stream_daily_hourly %>%
  group_by(local_hour) %>%
  summarise(mean_temp = mean(daily_hourly_temp),
            days_observed = n(), .groups = "drop") %>%
  complete(local_hour = 0:23) %>%
  arrange(local_hour)
print(temperature_summary, n = 24)

temperature_graph <- ggplot(temperature_summary,
                            aes(x = local_hour + 0.5, y = mean_temp)) +
  geom_line(color = temp_color, linewidth = 1) +
  geom_point(color = temp_color, size = 2) +
  scale_x_hours +
  labs(
    title = "Average Mainstem Temperature by Hour",
    subtitle = "Mean of daily hourly averages, complete logger days only",
    x = clock_xlab,
    y = "Mean temperature (\u00B0C)"
  ) +
  theme_pit + angled_x
print(temperature_graph)

# ------------------------------------------------------------
# 5. PIT DETECTIONS VS MAINSTEM TEMPERATURE (same clock, same days)
# ------------------------------------------------------------

# Mainstem temperature (not A1/A2 temperature) is rescaled onto the count
# axis; the secondary axis converts it back. PIT reads are restricted to the
# same complete days as the temperature so both series cover identical dates.
pit_overlay_period <- pit_comparison_period %>%
  filter(local_date %in% complete_days)

pit_minute_summary <- pit_overlay_period %>%
  count(minute_bin = local_hour * 60 + local_minute, name = "detections") %>%
  complete(minute_bin = 0:1439, fill = list(detections = 0)) %>%
  mutate(time_hours = (minute_bin + 0.5) / 60)

temp_overlay <- temperature_summary %>%
  filter(!is.na(mean_temp)) %>%
  mutate(time_hours = local_hour + 0.5)

count_range <- range(pit_minute_summary$detections, finite = TRUE)
temp_range  <- range(temp_overlay$mean_temp, finite = TRUE)

temp_scale <- if (diff(temp_range) == 0 || diff(count_range) == 0) {
  1
} else {
  diff(count_range) / diff(temp_range)
}
temp_offset <- count_range[1] - temp_range[1] * temp_scale

combined_minute_graph <- ggplot() +
  geom_col(data = pit_minute_summary,
           aes(x = time_hours, y = detections),
           fill = read_color, width = 1 / 60) +
  geom_line(data = temp_overlay,
            aes(x = time_hours, y = mean_temp * temp_scale + temp_offset),
            color = temp_color, linewidth = 1) +
  geom_point(data = temp_overlay,
             aes(x = time_hours, y = mean_temp * temp_scale + temp_offset),
             color = temp_color, size = 1.7) +
  scale_x_hours +
  scale_y_continuous(
    name = "PIT detection records per minute (summed across dates)",
    sec.axis = sec_axis(~ (. - temp_offset) / temp_scale,
                        name = "Mean mainstem temperature (\u00B0C)")
  ) +
  labs(
    title = "PIT Detection Frequency and Mainstem Temperature",
    subtitle = paste0("Complete logger days only; both datasets on one clock (",
                      clock_label, ")"),
    x = "Local time (24-hour clock)"
  ) +
  theme_pit + angled_x +
  theme(axis.title.y.left = element_text(color = "#555555"),
        axis.title.y.right = element_text(color = temp_color))
print(combined_minute_graph)

hourly_combined_graph <- hourly_comparison_graph / temperature_graph +
  plot_layout(heights = c(1, 1))
print(hourly_combined_graph)

# ------------------------------------------------------------
# 6. INDIVIDUAL DAILY MAINSTEM TEMPERATURE CURVES (complete days)
# ------------------------------------------------------------

daily_temp_graph <- stream_temp %>%
  mutate(time_of_day = local_hour + local_minute / 60 +
           second(datetime_local) / 3600) %>%
  ggplot(aes(x = time_of_day, y = temp_c, group = local_date,
             color = local_date)) +
  geom_line(linewidth = 0.7) +
  scale_x_hours +
  labs(
    title = "Daily Mainstem Stream Temperature Patterns",
    subtitle = paste0("Individual complete days on the analysis clock (",
                      clock_label, ")"),
    x = "Time of day (24-hour clock)",
    y = "Stream temperature (\u00B0C)",
    color = "Date"
  ) +
  theme_pit + angled_x
print(daily_temp_graph)

# ------------------------------------------------------------
# 7. INDIVIDUAL FISH DATA (reads with a tag ID)
# ------------------------------------------------------------

pit_fish <- pit_full_period %>%
  filter(!is.na(tag_id)) %>%
  mutate(tag_id = as.character(tag_id))

cat("\nIndividual fish:", n_distinct(pit_fish$tag_id),
    "| recorded reads:", nrow(pit_fish), "\n")

# ------------------------------------------------------------
# 8. INDIVIDUAL FISH DETECTION TIMELINE
# ------------------------------------------------------------

fish_order <- pit_fish %>%
  count(tag_id, name = "total_detections") %>%
  arrange(total_detections)

individual_timeline <- pit_fish %>%
  mutate(tag_id = factor(tag_id, levels = fish_order$tag_id),
         antenna_id = factor(antenna_id, levels = c("A1", "A2"))) %>%
  ggplot(aes(x = datetime_local, y = tag_id, color = antenna_id)) +
  geom_point(alpha = 0.65, size = 0.8) +
  scale_color_manual(values = c("A1" = a1_color, "A2" = a2_color)) +
  scale_x_datetime(date_breaks = "2 days", date_labels = "%b %d",
                   timezone = clock_tz) +
  labs(
    title = "Individual Fish Detection Histories",
    subtitle = "Chronological recorded detections at both refuge antennas",
    x = "Local date (2026)",
    y = "Individual fish (PIT tag)",
    color = "Antenna"
  ) +
  theme_pit + angled_x +
  theme(axis.text.y = element_text(size = 7))
print(individual_timeline)

# ------------------------------------------------------------
# 9. INDIVIDUAL FISH BEHAVIOR SUMMARY
# ------------------------------------------------------------

fish_behavior <- pit_fish %>%
  group_by(tag_id) %>%
  summarise(
    total_detections = n(),
    A1_detections = sum(antenna_id == "A1"),
    A2_detections = sum(antenna_id == "A2"),
    days_detected = n_distinct(local_date),
    first_detection = min(datetime_local),
    last_detection = max(datetime_local),
    antenna_pattern = case_when(
      A1_detections > 0 & A2_detections > 0 ~ "Both antennas",
      A1_detections > 0 ~ "A1 only",
      A2_detections > 0 ~ "A2 only"
    ),
    .groups = "drop"
  ) %>%
  arrange(desc(days_detected))

print(fish_behavior, n = Inf)
print(fish_behavior %>% count(antenna_pattern))

# ------------------------------------------------------------
# 10. NUMBER OF DAYS EACH FISH WAS DETECTED
# ------------------------------------------------------------

days_detected_graph <- ggplot(fish_behavior,
                              aes(x = reorder(tag_id, days_detected),
                                  y = days_detected, fill = antenna_pattern)) +
  geom_col() +
  coord_flip() +
  labs(
    title = "Number of Days Each Fish Was Detected",
    subtitle = "Days with at least one recorded PIT detection",
    x = "Individual fish (PIT tag)",
    y = "Number of days detected",
    fill = "Antenna pattern"
  ) +
  theme_pit
print(days_detected_graph)

# ------------------------------------------------------------
# 11. PROPORTION OF RECORDED DETECTIONS AT EACH ANTENNA
# ------------------------------------------------------------

# Proportions of recorded reads, not time spent at either antenna.
fish_proportions <- fish_behavior %>%
  mutate(A1_proportion = A1_detections / total_detections,
         A2_proportion = A2_detections / total_detections) %>%
  arrange(A2_proportion)

print(fish_proportions %>%
        select(tag_id, total_detections, A1_proportion, A2_proportion),
      n = Inf)

fish_proportion_graph <- fish_proportions %>%
  select(tag_id, A1_proportion, A2_proportion) %>%
  pivot_longer(c(A1_proportion, A2_proportion),
               names_to = "antenna", values_to = "proportion") %>%
  mutate(antenna = sub("_proportion$", "", antenna),
         tag_id = factor(tag_id, levels = fish_proportions$tag_id)) %>%
  ggplot(aes(x = tag_id, y = proportion, fill = antenna)) +
  geom_col() +
  coord_flip() +
  scale_fill_manual(values = c("A1" = a1_color, "A2" = a2_color)) +
  scale_y_continuous(labels = percent, limits = c(0, 1)) +
  labs(
    title = "Individual Fish Antenna-Use Proportions",
    subtitle = "Relative frequency of recorded detections at A1 and A2",
    x = "Individual fish (PIT tag)",
    y = "Proportion of recorded detections",
    fill = "Antenna"
  ) +
  theme_pit +
  theme(axis.text.y = element_text(size = 7))
print(fish_proportion_graph)

# ------------------------------------------------------------
# 12. MOST- AND LEAST-DETECTED FISH
# ------------------------------------------------------------

top_fish_id <- fish_behavior %>%
  slice_max(total_detections, n = 1, with_ties = FALSE) %>% pull(tag_id)
least_fish_id <- fish_behavior %>%
  slice_min(total_detections, n = 1, with_ties = FALSE) %>% pull(tag_id)

print(fish_behavior %>% filter(tag_id %in% c(top_fish_id, least_fish_id)))

extreme_daily_graph <- pit_fish %>%
  filter(tag_id %in% c(top_fish_id, least_fish_id)) %>%
  count(tag_id, local_date, antenna_id, name = "detections") %>%
  ggplot(aes(x = local_date, y = detections, color = antenna_id)) +
  geom_line(linewidth = 0.8) +
  geom_point(size = 2) +
  facet_wrap(~tag_id, scales = "free_y") +
  scale_color_manual(values = c("A1" = a1_color, "A2" = a2_color)) +
  scale_x_date(date_breaks = "2 days", date_labels = "%b %d") +
  labs(
    title = "Daily Detection Patterns of the Most and Least Detected Fish",
    x = "Local date", y = "Recorded PIT detections", color = "Antenna"
  ) +
  theme_pit + angled_x
print(extreme_daily_graph)

# ------------------------------------------------------------
# 13. MOST-DETECTED FISH: SPECIES AND WEIGHT
# ------------------------------------------------------------

fish_info_all <- read.csv(input_files[["fish"]], stringsAsFactors = FALSE) %>%
  as_tibble() %>%
  mutate(tag_id = as.character(tag_id)) %>%
  distinct(tag_id, .keep_all = TRUE)

fish_info <- fish_info_all %>% filter(tag_id == top_fish_id)

fish_species <- if (nrow(fish_info) == 0 || is.na(fish_info$species[1])) {
  "Unknown"
} else as.character(fish_info$species[1])

fish_weight <- if (nrow(fish_info) == 0 || is.na(fish_info$weight_g[1])) {
  "Unknown"
} else paste(fish_info$weight_g[1], "g")

top_fish_total <- fish_behavior %>%
  filter(tag_id == top_fish_id) %>% pull(total_detections)

fish_subtitle <- paste("Species:", fish_species, "| Weight:", fish_weight,
                       "| Recorded detections:", top_fish_total)

cat("\nMost-detected fish:", top_fish_id, "|", fish_subtitle, "\n")

# ------------------------------------------------------------
# 14. MOST-DETECTED FISH: HOURLY DETECTION PATTERN
# ------------------------------------------------------------

top_fish_hourly <- pit_fish %>%
  filter(tag_id == top_fish_id) %>%
  count(local_hour, antenna_id, name = "detections") %>%
  complete(local_hour = 0:23, antenna_id = c("A1", "A2"),
           fill = list(detections = 0))
print(top_fish_hourly, n = 48)

top_fish_hourly_graph <- ggplot(top_fish_hourly,
                                aes(x = local_hour + 0.5, y = detections,
                                    fill = antenna_id)) +
  geom_col(width = 1) +
  scale_fill_manual(values = c("A1" = a1_color, "A2" = a2_color)) +
  scale_x_hours +
  labs(
    title = paste("Hourly Detection Pattern:", top_fish_id),
    subtitle = fish_subtitle,
    x = clock_xlab,
    y = "Recorded PIT detections",
    fill = "Antenna"
  ) +
  theme_pit + angled_x
print(top_fish_hourly_graph)

# ------------------------------------------------------------
# 15. MOST-DETECTED FISH: DAILY DETECTION PATTERN
# ------------------------------------------------------------

top_fish_daily <- pit_fish %>%
  filter(tag_id == top_fish_id) %>%
  count(local_date, antenna_id, name = "detections")

top_fish_daily_graph <- ggplot(top_fish_daily,
                               aes(x = local_date, y = detections,
                                   fill = antenna_id)) +
  geom_col() +
  scale_fill_manual(values = c("A1" = a1_color, "A2" = a2_color)) +
  scale_x_date(date_breaks = "1 day", date_labels = "%b %d") +
  labs(
    title = paste("Daily Detection History:", top_fish_id),
    subtitle = fish_subtitle,
    x = "Local date (2026)", y = "Recorded PIT detections", fill = "Antenna"
  ) +
  theme_pit + angled_x
print(top_fish_daily_graph)

top_fish_daily_totals <- top_fish_daily %>%
  group_by(local_date) %>%
  summarise(total_detections = sum(detections),
            antennas_detected = paste(sort(unique(antenna_id)), collapse = ", "),
            .groups = "drop") %>%
  arrange(local_date)
print(top_fish_daily_totals, n = Inf)

# ------------------------------------------------------------
# 16. MAINSTEM DAILY TEMPERATURE RANGE AND MOST-DETECTED FISH
# ------------------------------------------------------------

# Daily range on complete logger days (local clock days).
mainstem_daily_range <- stream_temp %>%
  group_by(local_date) %>%
  summarise(mainstem_min = min(temp_c), mainstem_max = max(temp_c),
            mainstem_mean = mean(temp_c), temperature_records = n(),
            .groups = "drop")

# Fish days matched to temperature; NA where there is no complete logger day
# (no temperature is imputed).
top_fish_temperature <- top_fish_daily_totals %>%
  left_join(mainstem_daily_range, by = "local_date") %>%
  arrange(desc(total_detections))
print(top_fish_temperature, n = Inf)

# Every complete logger day, with this fish's detections where it was detected
# (NA = not detected that day).
daily_range_plot <- mainstem_daily_range %>%
  left_join(select(top_fish_daily_totals, local_date, total_detections),
            by = "local_date")

peak_day <- daily_range_plot %>%
  filter(!is.na(total_detections)) %>%
  slice_max(total_detections, n = 1, with_ties = FALSE)

top_fish_range_graph <- ggplot(daily_range_plot, aes(x = local_date)) +
  # black outline behind the day with the most detections
  geom_linerange(data = peak_day,
                 aes(ymin = mainstem_min, ymax = mainstem_max),
                 linewidth = 7, colour = "black", lineend = "butt") +
  geom_linerange(aes(ymin = mainstem_min, ymax = mainstem_max,
                     colour = total_detections),
                 linewidth = 5, lineend = "butt") +
  geom_point(aes(y = mainstem_mean), shape = 21, fill = "white",
             colour = "black", size = 2) +
  geom_text(data = peak_day,
            aes(y = mainstem_max, label = "Most detections"),
            vjust = -1, size = 3) +
  scale_colour_viridis_c(direction = -1, na.value = "grey80",
                         name = "Detections\nby this fish") +
  scale_x_date(date_breaks = "1 day", date_labels = "%b %d") +
  scale_y_continuous(expand = expansion(mult = c(0.05, 0.12))) +
  labs(
    title = "Daily Mainstem Temperature Range and Fish Detections",
    subtitle = fish_subtitle,
    x = "Local date (2026)",
    y = "Mainstem temperature (\u00B0C)",
    caption = paste("Bars span the daily minimum to maximum; white point = daily mean.",
                    "Grey = fish not detected that day.",
                    "Only complete logger days are shown.", sep = "\n")
  ) +
  theme_pit + angled_x
print(top_fish_range_graph)
