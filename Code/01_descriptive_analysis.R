# ============================================================
# DSCI 726: DESCRIPTIVE ANALYSIS
# Seoul Bike Sharing Demand
# ============================================================
# Purpose: Import, clean, summarize, visualize, and export results

# 1. LOAD REQUIRED PACKAGES####
library(tidyverse)
library(lubridate)
library(janitor)

# 2. DEFINE PROJECT AND OUTPUT FOLDERS####
raw_file <- "D:/Semester 5/Operational Analytics/Project Github/data/raw/SeoulBikeData.csv"

clean_folder <- "D:/Semester 5/Operational Analytics/Project Github/data/cleaned"

result_folder <- "D:/Semester 5/Operational Analytics/Project Github/Result"
table_folder  <- file.path(result_folder, "descriptive", "tables")
chart_folder  <- file.path(result_folder, "descriptive", "charts")
report_folder <- file.path(result_folder, "descriptive", "reports")

dir.create(clean_folder, recursive = TRUE, showWarnings = FALSE)
dir.create(table_folder, recursive = TRUE, showWarnings = FALSE)
dir.create(chart_folder, recursive = TRUE, showWarnings = FALSE)
dir.create(report_folder, recursive = TRUE, showWarnings = FALSE)

if (!file.exists(raw_file)) {
  stop(paste("The raw data file was not found at:", raw_file))
}

# 3. IMPORT AND CLEAN THE DATA####
# Latin1 is used because the original file may contain symbols such as degree signs.
bike_data <- read_csv(
  raw_file,
  locale = locale(encoding = "Latin1"),
  show_col_types = FALSE
) |>
  clean_names() |>
  mutate(
    date = dmy(date),
    day_of_week = wday(
      date,
      label = TRUE,
      abbr = FALSE,
      week_start = 1
    ),
    month = month(
      date,
      label = TRUE,
      abbr = FALSE
    ),
    seasons = factor(
      seasons,
      levels = c("Spring", "Summer", "Autumn", "Winter")
    ),
    holiday = factor(holiday),
    functioning_day = factor(
      functioning_day,
      levels = c("No", "Yes")
    )
  )

# 4. VERIFY DATA QUALITY AND STRUCTURE####
data_quality <- tibble(
  measure = c(
    "Number of rows",
    "Number of columns",
    "Total missing values",
    "Duplicate rows",
    "Earliest date",
    "Latest date",
    "Number of zero-rental observations"
  ),
  result = c(
    as.character(nrow(bike_data)),
    as.character(ncol(bike_data)),
    as.character(sum(is.na(bike_data))),
    as.character(sum(duplicated(bike_data))),
    as.character(min(bike_data$date, na.rm = TRUE)),
    as.character(max(bike_data$date, na.rm = TRUE)),
    as.character(sum(bike_data$rented_bike_count == 0, na.rm = TRUE))
  )
)

missing_by_variable <- tibble(
  variable = names(bike_data),
  missing_values = colSums(is.na(bike_data))
) |>
  mutate(missing_percent = round(100 * missing_values / nrow(bike_data), 2))

print(data_quality)
print(missing_by_variable)
glimpse(bike_data)

## 4.1 Save the cleaned 16-column dataset####
write_csv(
  bike_data,
  file.path(clean_folder, "SeoulBikeData_Cleaned.csv")
)

# 5. NUMERIC DESCRIPTIVE STATISTICS####
numeric_summary <- bike_data |>
  select(where(is.numeric)) |>
  pivot_longer(
    cols = everything(),
    names_to = "variable",
    values_to = "value"
  ) |>
  group_by(variable) |>
  summarise(
    observations = sum(!is.na(value)),
    missing = sum(is.na(value)),
    mean = mean(value, na.rm = TRUE),
    standard_deviation = sd(value, na.rm = TRUE),
    minimum = min(value, na.rm = TRUE),
    first_quartile = quantile(value, 0.25, na.rm = TRUE),
    median = median(value, na.rm = TRUE),
    third_quartile = quantile(value, 0.75, na.rm = TRUE),
    maximum = max(value, na.rm = TRUE),
    .groups = "drop"
  ) |>
  mutate(across(where(is.numeric), ~ round(.x, 3)))

print(numeric_summary)

# 6. CATEGORICAL FREQUENCY TABLES####
frequency_table <- function(data, variable) {
  data |>
    count({{ variable }}, name = "observations") |>
    mutate(percent = round(100 * observations / sum(observations), 2))
}

season_frequency <- frequency_table(bike_data, seasons)
holiday_frequency <- frequency_table(bike_data, holiday)
functioning_frequency <- frequency_table(bike_data, functioning_day)
weekday_frequency <- frequency_table(bike_data, day_of_week)
month_frequency <- frequency_table(bike_data, month)

print(season_frequency)
print(holiday_frequency)
print(functioning_frequency)

# 7. INVESTIGATE ZERO RENTALS####
zero_rental_summary <- bike_data |>
  mutate(zero_rentals = if_else(
    rented_bike_count == 0,
    "Zero rentals",
    "More than zero"
  )) |>
  count(functioning_day, zero_rentals, name = "observations") |>
  group_by(functioning_day) |>
  mutate(percent_within_status = round(100 * observations / sum(observations), 2)) |>
  ungroup()

print(zero_rental_summary)

## 7.1 Use functioning periods for normal demand patterns####
functioning_data <- bike_data |>
  filter(functioning_day == "Yes")

# 8. DEMAND-PATTERN SUMMARY TABLES####
hourly_summary <- functioning_data |>
  group_by(hour) |>
  summarise(
    observations = n(),
    average_rentals = mean(rented_bike_count),
    median_rentals = median(rented_bike_count),
    standard_deviation = sd(rented_bike_count),
    minimum_rentals = min(rented_bike_count),
    maximum_rentals = max(rented_bike_count),
    .groups = "drop"
  ) |>
  mutate(across(where(is.numeric), ~ round(.x, 2)))

weekday_summary <- functioning_data |>
  group_by(day_of_week) |>
  summarise(
    observations = n(),
    average_rentals = mean(rented_bike_count),
    median_rentals = median(rented_bike_count),
    .groups = "drop"
  ) |>
  mutate(across(where(is.numeric), ~ round(.x, 2)))

monthly_summary <- functioning_data |>
  group_by(month) |>
  summarise(
    observations = n(),
    average_rentals = mean(rented_bike_count),
    median_rentals = median(rented_bike_count),
    .groups = "drop"
  ) |>
  mutate(across(where(is.numeric), ~ round(.x, 2)))

season_summary <- functioning_data |>
  group_by(seasons) |>
  summarise(
    observations = n(),
    average_rentals = mean(rented_bike_count),
    median_rentals = median(rented_bike_count),
    standard_deviation = sd(rented_bike_count),
    maximum_rentals = max(rented_bike_count),
    .groups = "drop"
  ) |>
  mutate(across(where(is.numeric), ~ round(.x, 2)))

holiday_summary <- functioning_data |>
  group_by(holiday) |>
  summarise(
    observations = n(),
    average_rentals = mean(rented_bike_count),
    median_rentals = median(rented_bike_count),
    .groups = "drop"
  ) |>
  mutate(across(where(is.numeric), ~ round(.x, 2)))

rainfall_summary <- functioning_data |>
  mutate(rainfall_status = if_else(rainfall_mm > 0, "Rain", "No rain")) |>
  group_by(rainfall_status) |>
  summarise(
    observations = n(),
    average_rentals = mean(rented_bike_count),
    median_rentals = median(rented_bike_count),
    .groups = "drop"
  ) |>
  mutate(across(where(is.numeric), ~ round(.x, 2)))

snowfall_summary <- functioning_data |>
  mutate(snowfall_status = if_else(snowfall_cm > 0, "Snow", "No snow")) |>
  group_by(snowfall_status) |>
  summarise(
    observations = n(),
    average_rentals = mean(rented_bike_count),
    median_rentals = median(rented_bike_count),
    .groups = "drop"
  ) |>
  mutate(across(where(is.numeric), ~ round(.x, 2)))

# 9. CORRELATION ANALYSIS####
numeric_data <- functioning_data |>
  select(where(is.numeric))

correlation_matrix <- cor(
  numeric_data,
  use = "complete.obs",
  method = "pearson"
)

correlation_table <- as.data.frame(correlation_matrix) |>
  rownames_to_column("variable") |>
  mutate(across(where(is.numeric), ~ round(.x, 3)))

rental_correlations <- tibble(
  variable = rownames(correlation_matrix),
  correlation_with_rentals = correlation_matrix[, "rented_bike_count"]
) |>
  filter(variable != "rented_bike_count") |>
  arrange(desc(abs(correlation_with_rentals))) |>
  mutate(correlation_with_rentals = round(correlation_with_rentals, 3))

print(correlation_table)
print(rental_correlations)

# 10. OUTLIER ANALYSIS USING THE IQR RULE####
q1 <- quantile(functioning_data$rented_bike_count, 0.25, na.rm = TRUE)
q3 <- quantile(functioning_data$rented_bike_count, 0.75, na.rm = TRUE)
rental_iqr <- q3 - q1
lower_limit <- q1 - 1.5 * rental_iqr
upper_limit <- q3 + 1.5 * rental_iqr

outlier_data <- functioning_data |>
  filter(
    rented_bike_count < lower_limit |
      rented_bike_count > upper_limit
  )

outlier_summary <- tibble(
  q1 = q1,
  median = median(functioning_data$rented_bike_count, na.rm = TRUE),
  q3 = q3,
  iqr = rental_iqr,
  lower_limit = lower_limit,
  upper_limit = upper_limit,
  number_of_outliers = nrow(outlier_data),
  outlier_percent = round(100 * nrow(outlier_data) / nrow(functioning_data), 2)
)

print(outlier_summary)

# 11. CREATE VISUALIZATIONS####
theme_set(theme_minimal(base_size = 12))

rental_histogram <- ggplot(functioning_data, aes(x = rented_bike_count)) +
  geom_histogram(bins = 30, fill = "#2C7FB8", color = "white") +
  labs(
    title = "Distribution of Hourly Bike Rentals",
    x = "Hourly rented-bike count",
    y = "Frequency"
  )

rental_boxplot <- ggplot(functioning_data, aes(y = rented_bike_count)) +
  geom_boxplot(fill = "#9ECAE1", color = "#08519C") +
  labs(
    title = "Boxplot of Hourly Bike Rentals",
    x = NULL,
    y = "Hourly rented-bike count"
  )

hourly_chart <- ggplot(hourly_summary, aes(x = hour, y = average_rentals)) +
  geom_line(linewidth = 1.1, color = "#D95F0E") +
  geom_point(size = 2, color = "#D95F0E") +
  scale_x_continuous(breaks = 0:23) +
  labs(
    title = "Average Bike Rentals by Hour",
    x = "Hour",
    y = "Average rented-bike count"
  )

weekday_chart <- ggplot(
  weekday_summary,
  aes(x = day_of_week, y = average_rentals)
) +
  geom_col(fill = "#41AB5D") +
  labs(
    title = "Average Bike Rentals by Day of Week",
    x = "Day of week",
    y = "Average rented-bike count"
  )

monthly_chart <- ggplot(
  monthly_summary,
  aes(x = month, y = average_rentals, group = 1)
) +
  geom_line(linewidth = 1.1, color = "#756BB1") +
  geom_point(size = 2, color = "#756BB1") +
  labs(
    title = "Average Bike Rentals by Month",
    x = "Month",
    y = "Average rented-bike count"
  )

season_chart <- ggplot(
  functioning_data,
  aes(x = seasons, y = rented_bike_count, fill = seasons)
) +
  geom_boxplot(show.legend = FALSE) +
  labs(
    title = "Hourly Bike Rentals by Season",
    x = "Season",
    y = "Rented-bike count"
  )

holiday_chart <- ggplot(
  holiday_summary,
  aes(x = holiday, y = average_rentals, fill = holiday)
) +
  geom_col(show.legend = FALSE) +
  labs(
    title = "Average Bike Rentals by Holiday Status",
    x = "Holiday status",
    y = "Average rented-bike count"
  )

rainfall_chart <- ggplot(
  rainfall_summary,
  aes(x = rainfall_status, y = average_rentals, fill = rainfall_status)
) +
  geom_col(show.legend = FALSE) +
  labs(
    title = "Average Bike Rentals by Rainfall Status",
    x = "Rainfall status",
    y = "Average rented-bike count"
  )

temperature_chart <- ggplot(
  functioning_data,
  aes(
    x = temperature_c,
    y = rented_bike_count
  )
) +
  geom_point(
    alpha = 0.25,
    color = "#2C7FB8"
  ) +
  geom_smooth(
    method = "loess",
    se = TRUE,
    color = "#E66101",
    linewidth = 1
  ) +
  labs(
    title = "Temperature and Hourly Bike Rentals",
    x = "Temperature (°C)",
    y = "Hourly rented-bike count"
  ) +
  theme_minimal(base_size = 12)

correlation_chart <- ggplot(
  rental_correlations,
  aes(
    x = reorder(variable, correlation_with_rentals),
    y = correlation_with_rentals,
    fill = correlation_with_rentals > 0
  )
) +
  geom_col(show.legend = FALSE) +
  coord_flip() +
  scale_fill_manual(values = c("TRUE" = "#2C7FB8", "FALSE" = "#D7301F")) +
  labs(
    title = "Numeric Correlations with Hourly Bike Rentals",
    x = "Variable",
    y = "Pearson correlation"
  )

## 11.1 Cumulative-frequency data and chart####
median_rentals <- median(
  functioning_data$rented_bike_count,
  na.rm = TRUE
)

cumulative_rental_data <- functioning_data |>
  arrange(rented_bike_count) |>
  mutate(
    cumulative_percentage =
      row_number() / n() * 100
  )

cumulative_chart <- ggplot(
  cumulative_rental_data,
  aes(
    x = rented_bike_count,
    y = cumulative_percentage
  )
) +
  geom_line(
    color = "#2C7FB8",
    linewidth = 1
  ) +
  geom_vline(
    xintercept = median_rentals,
    color = "#E66101",
    linetype = "dashed",
    linewidth = 0.7
  ) +
  geom_hline(
    yintercept = 50,
    color = "#E66101",
    linetype = "dashed",
    linewidth = 0.7
  ) +
  scale_y_continuous(
    breaks = seq(0, 100, 20),
    limits = c(0, 100)
  ) +
  labs(
    title = "Cumulative Distribution of Hourly Bike Rentals",
    x = "Hourly rented-bike count",
    y = "Cumulative percentage"
  ) +
  theme_minimal(base_size = 12)

## 11.2 Display charts in RStudio####
print(rental_histogram)
print(rental_boxplot)
print(cumulative_chart)
print(hourly_chart)
print(weekday_chart)
print(monthly_chart)
print(season_chart)
print(holiday_chart)
print(rainfall_chart)
print(temperature_chart)
print(correlation_chart)

# 12. SAVE ALL RESULT TABLES####
tables_to_save <- list(
  data_quality = data_quality,
  missing_by_variable = missing_by_variable,
  numeric_summary = numeric_summary,
  season_frequency = season_frequency,
  holiday_frequency = holiday_frequency,
  functioning_frequency = functioning_frequency,
  weekday_frequency = weekday_frequency,
  month_frequency = month_frequency,
  zero_rental_summary = zero_rental_summary,
  hourly_summary = hourly_summary,
  weekday_summary = weekday_summary,
  monthly_summary = monthly_summary,
  season_summary = season_summary,
  holiday_summary = holiday_summary,
  rainfall_summary = rainfall_summary,
  snowfall_summary = snowfall_summary,
  correlation_matrix = correlation_table,
  rental_correlations = rental_correlations,
  outlier_summary = outlier_summary,
  outlier_observations = outlier_data
)

iwalk(
  tables_to_save,
  ~ write_csv(.x, file.path(table_folder, paste0(.y, ".csv")))
)


# 13. SAVE ALL CHARTS####
ggsave(file.path(chart_folder, "rental_histogram.png"), rental_histogram, width = 8, height = 5, dpi = 300, bg = "white")
ggsave(file.path(chart_folder, "rental_boxplot.png"), rental_boxplot, width = 8, height = 5, dpi = 300, bg = "white")
ggsave(file.path(chart_folder, "cumulative_rental_distribution.png"), cumulative_chart, width = 8, height = 5, dpi = 300, bg = "white")
ggsave(file.path(chart_folder, "hourly_demand.png"), hourly_chart, width = 8, height = 5, dpi = 300, bg = "white")
ggsave(file.path(chart_folder, "weekday_demand.png"), weekday_chart, width = 8, height = 5, dpi = 300, bg = "white")
ggsave(file.path(chart_folder, "monthly_demand.png"), monthly_chart, width = 8, height = 5, dpi = 300, bg = "white")
ggsave(file.path(chart_folder, "seasonal_demand.png"), season_chart, width = 8, height = 5, dpi = 300, bg = "white")
ggsave(file.path(chart_folder, "holiday_demand.png"), holiday_chart, width = 8, height = 5, dpi = 300, bg = "white")
ggsave(file.path(chart_folder, "rainfall_demand.png"), rainfall_chart, width = 8, height = 5, dpi = 300, bg = "white")
ggsave(file.path(chart_folder, "temperature_demand.png"), temperature_chart, width = 8, height = 5, dpi = 300, bg = "white")
ggsave(file.path(chart_folder, "rental_correlations.png"), correlation_chart, width = 8, height = 5, dpi = 300, bg = "white")

# 14. SAVE A TEXT RECORD OF IMPORTANT CONSOLE RESULTS####
sink(file.path(report_folder, "descriptive_analysis_console_results.txt"))
cat("SEOUL BIKE SHARING DEMAND: DESCRIPTIVE ANALYSIS\n")
cat("=================================================\n\n")
cat("DATA STRUCTURE\n");              print(data_quality)
cat("\nMISSING VALUES BY VARIABLE\n"); print(missing_by_variable)
cat("\nNUMERIC SUMMARY\n");           print(numeric_summary)
cat("\nZERO-RENTAL SUMMARY\n");       print(zero_rental_summary)
cat("\nCORRELATIONS WITH RENTALS\n"); print(rental_correlations)
cat("\nOUTLIER SUMMARY\n");           print(outlier_summary)
cat("\nSESSION INFORMATION\n");       print(sessionInfo())
sink()

# 15. FINAL VERIFICATION####
cat("\nDESCRIPTIVE ANALYSIS COMPLETED SUCCESSFULLY\n")
cat("Rows and columns:", nrow(bike_data), "rows and", ncol(bike_data), "columns\n")
cat("Cleaned dataset saved in:", clean_folder, "\n")
cat("Tables saved in:", table_folder, "\n")
cat("Charts saved in:", chart_folder, "\n")
cat("Console report saved in:", report_folder, "\n")
cat("Number of table files:", length(list.files(table_folder, pattern = "[.]csv$")), "\n")
cat("Number of chart files:", length(list.files(chart_folder, pattern = "[.]png$")), "\n")