# ============================================================
# DSCI 726: CORRECTED PREDICTIVE ANALYSIS
# Predicting Hourly Seoul Bike Rental Demand
# ============================================================

# 1. LOAD REQUIRED PACKAGES####
library(tidyverse)
library(lubridate)
library(janitor)
library(broom)
library(car)
library(rpart)
library(rpart.plot)
library(randomForest)

# 2. DEFINE PROJECT AND OUTPUT FOLDERS####
cleaned_data_folder <- "D:/Semester 5/Operational Analytics/Project Github/data/cleaned"

result_folder <- "D:/Semester 5/Operational Analytics/Project Github/Result"
output_folder <- file.path(result_folder, "predictive")
table_folder  <- file.path(output_folder, "tables")
plot_folder   <- file.path(output_folder, "plots")

dir.create(output_folder, recursive = TRUE, showWarnings = FALSE)
dir.create(table_folder, recursive = TRUE, showWarnings = FALSE)
dir.create(plot_folder, recursive = TRUE, showWarnings = FALSE)

# 3. IMPORT THE CLEANED DATASET####
cleaned_file <- file.path(cleaned_data_folder, "SeoulBikeData_Cleaned.csv")

if (!file.exists(cleaned_file)) {
  stop(paste("The cleaned dataset was not found at:", cleaned_file,
             "- run the descriptive script first."))
}

bike_data <- read_csv(cleaned_file, show_col_types = FALSE)

cat(
  "Original observations:", nrow(bike_data), "\n",
  "Original variables:", ncol(bike_data), "\n",
  "Missing values:", sum(is.na(bike_data)), "\n",
  "Duplicate rows:", sum(duplicated(bike_data)), "\n"
)

# 4. PREPARE VARIABLES####
bike_data <- bike_data |>
  mutate(
    date = as.Date(date),
    hour = as.integer(hour),
    hour_factor = factor(hour, levels = 0:23),
    seasons = factor(seasons, levels = c("Spring", "Summer", "Autumn", "Winter")),
    holiday = factor(holiday, levels = c("No Holiday", "Holiday")),
    functioning_day = factor(functioning_day, levels = c("No", "Yes")),
    day_of_week = factor(
      day_of_week,
      levels = c("Monday", "Tuesday", "Wednesday", "Thursday",
                 "Friday", "Saturday", "Sunday")
    )
  ) |>
  arrange(date, hour)

# 5. CREATE THE MODELING DATASET####
# Nonfunctioning periods are excluded because their zero rentals
# represent system closure rather than normal customer demand.
# Dew-point temperature is excluded because it is strongly
# correlated with temperature.
# Month is excluded because chronological partitions can produce
# month categories not observed in the training period.
model_data <- bike_data |>
  filter(functioning_day == "Yes") |>
  select(
    date, hour, rented_bike_count, hour_factor, temperature_c,
    humidity_percent, wind_speed_m_s, visibility_10m,
    solar_radiation_mj_m2, rainfall_mm, snowfall_cm,
    seasons, holiday, day_of_week
  ) |>
  drop_na() |>
  arrange(date, hour)

cat(
  "\nModeling observations:", nrow(model_data), "\n",
  "Modeling variables:", ncol(model_data), "\n",
  "Modeling missing values:", sum(is.na(model_data)), "\n",
  "First date:", as.character(min(model_data$date)), "\n",
  "Last date:", as.character(max(model_data$date)), "\n"
)

# 6. CREATE AN 80-10-10 CHRONOLOGICAL PARTITION####
unique_dates <- sort(unique(model_data$date))
number_of_dates <- length(unique_dates)

training_end_position <- floor(0.80 * number_of_dates)
validation_end_position <- floor(0.90 * number_of_dates)

training_dates <- unique_dates[1:training_end_position]
validation_dates <- unique_dates[(training_end_position + 1):validation_end_position]
testing_dates <- unique_dates[(validation_end_position + 1):number_of_dates]

training_full <- model_data |> filter(date %in% training_dates)
validation_full <- model_data |> filter(date %in% validation_dates)
testing_full <- model_data |> filter(date %in% testing_dates)

stopifnot(nrow(training_full) + nrow(validation_full) + nrow(testing_full) == nrow(model_data))
stopifnot(max(training_full$date) < min(validation_full$date))
stopifnot(max(validation_full$date) < min(testing_full$date))

partition_summary <- tibble(
  partition = c("Training", "Validation", "Final test"),
  purpose = c(
    "Fit and internally tune candidate models",
    "Compare models and select the final method",
    "Evaluate the selected model once"
  ),
  observations = c(nrow(training_full), nrow(validation_full), nrow(testing_full)),
  operating_dates = c(
    n_distinct(training_full$date),
    n_distinct(validation_full$date),
    n_distinct(testing_full$date)
  ),
  first_date = c(min(training_full$date), min(validation_full$date), min(testing_full$date)),
  last_date = c(max(training_full$date), max(validation_full$date), max(testing_full$date)),
  percentage = round(100 * observations / nrow(model_data), 2)
)

print(partition_summary, width = Inf)

write_csv(partition_summary, file.path(table_folder, "chronological_partition_summary.csv"))

# 7. PREPARE MODEL-FITTING TABLES####
modeling_variables <- c(
  "rented_bike_count", "hour_factor", "temperature_c", "humidity_percent",
  "wind_speed_m_s", "visibility_10m", "solar_radiation_mj_m2",
  "rainfall_mm", "snowfall_cm", "seasons", "holiday", "day_of_week"
)

training_data <- training_full |> select(all_of(modeling_variables))
validation_data <- validation_full |> select(all_of(modeling_variables))
testing_data <- testing_full |> select(all_of(modeling_variables))

prediction_formula <- rented_bike_count ~
  hour_factor + temperature_c + humidity_percent + wind_speed_m_s +
  visibility_10m + solar_radiation_mj_m2 + rainfall_mm + snowfall_cm +
  seasons + holiday + day_of_week

# 8. DEFINE PERFORMANCE FUNCTION####
calculate_metrics <- function(actual, predicted, model_name, evaluation_period) {
  residual_values <- actual - predicted
  tibble(
    model = model_name,
    evaluation_period = evaluation_period,
    RMSE = sqrt(mean(residual_values^2)),
    MAE = mean(abs(residual_values)),
    R_squared = 1 - sum(residual_values^2) / sum((actual - mean(actual))^2),
    mean_prediction_error = mean(predicted - actual),
    underprediction_percent = 100 * mean(predicted < actual)
  )
}

# 9. FIT THE BASELINE MODEL####
training_mean <- mean(training_data$rented_bike_count)

baseline_validation_predictions <- rep(training_mean, nrow(validation_data))

baseline_validation_metrics <- calculate_metrics(
  actual = validation_data$rented_bike_count,
  predicted = baseline_validation_predictions,
  model_name = "Baseline mean model",
  evaluation_period = "Validation"
)

# 10. FIT MULTIPLE LINEAR REGRESSION####
linear_model <- lm(formula = prediction_formula, data = training_data)

linear_validation_predictions <- predict(linear_model, newdata = validation_data)
linear_validation_predictions <- pmax(linear_validation_predictions, 0)

linear_validation_metrics <- calculate_metrics(
  actual = validation_data$rented_bike_count,
  predicted = linear_validation_predictions,
  model_name = "Multiple linear regression",
  evaluation_period = "Validation"
)

capture.output(
  summary(linear_model),
  file = file.path(table_folder, "linear_regression_summary.txt")
)

write_csv(
  broom::tidy(linear_model, conf.int = TRUE),
  file.path(table_folder, "linear_regression_coefficients.csv")
)

# 11. CHECK MULTICOLLINEARITY####
vif_results <- car::vif(linear_model)

if (is.matrix(vif_results)) {
  vif_table <- tibble(
    predictor = rownames(vif_results),
    GVIF = vif_results[, "GVIF"],
    degrees_of_freedom = vif_results[, "Df"],
    adjusted_GVIF = vif_results[, "GVIF"]^(1 / (2 * vif_results[, "Df"]))
  )
} else {
  vif_table <- tibble(
    predictor = names(vif_results),
    GVIF = as.numeric(vif_results),
    degrees_of_freedom = 1,
    adjusted_GVIF = sqrt(as.numeric(vif_results))
  )
}

vif_table <- vif_table |> arrange(desc(adjusted_GVIF))

write_csv(vif_table, file.path(table_folder, "linear_model_GVIF.csv"))

# 12. CHECK LINEAR-MODEL INFLUENCE####
linear_diagnostics <- tibble(
  observation = seq_len(nrow(training_data)),
  actual = training_data$rented_bike_count,
  predicted = fitted(linear_model),
  residual = residuals(linear_model),
  standardized_residual = rstandard(linear_model),
  leverage = hatvalues(linear_model),
  cooks_distance = cooks.distance(linear_model)
)

number_of_coefficients <- length(coef(linear_model))
leverage_threshold <- 2 * number_of_coefficients / nrow(training_data)
cooks_threshold <- 4 / nrow(training_data)

influence_summary <- tibble(
  diagnostic = c(
    "Absolute standardized residual",
    "High leverage",
    "Cook's distance screening threshold",
    "Cook's distance strong-warning threshold"
  ),
  threshold = c(3, leverage_threshold, cooks_threshold, 1),
  flagged_observations = c(
    sum(abs(linear_diagnostics$standardized_residual) > 3),
    sum(linear_diagnostics$leverage > leverage_threshold),
    sum(linear_diagnostics$cooks_distance > cooks_threshold),
    sum(linear_diagnostics$cooks_distance > 1)
  )
) |>
  mutate(percent_of_training_data = 100 * flagged_observations / nrow(training_data))

write_csv(linear_diagnostics, file.path(table_folder, "linear_model_training_diagnostics.csv"))
write_csv(influence_summary, file.path(table_folder, "linear_model_influence_summary.csv"))

# 13. CREATE LINEAR-MODEL DIAGNOSTIC PLOTS####
linear_residual_chart <- ggplot(linear_diagnostics, aes(x = predicted, y = residual)) +
  geom_point(alpha = 0.30, color = "#2C7FB8") +
  geom_smooth(method = "loess", se = FALSE, color = "#D95F02") +
  geom_hline(yintercept = 0, linetype = "dashed") +
  labs(
    title = "Multiple Linear Regression Residuals",
    x = "Fitted hourly rentals",
    y = "Residual"
  ) +
  theme_minimal(base_size = 12)

ggsave(
  file.path(plot_folder, "linear_model_residuals_corrected.png"),
  linear_residual_chart, width = 8, height = 6, dpi = 300
)

linear_qq_chart <- ggplot(linear_diagnostics, aes(sample = standardized_residual)) +
  stat_qq(alpha = 0.35, color = "#2C7FB8") +
  stat_qq_line(color = "#D95F02") +
  labs(
    title = "Normal Q-Q Plot of Linear-Model Residuals",
    x = "Theoretical quantiles",
    y = "Observed standardized residuals"
  ) +
  theme_minimal(base_size = 12)

ggsave(
  file.path(plot_folder, "linear_model_qq_plot_corrected.png"),
  linear_qq_chart, width = 8, height = 6, dpi = 300
)

# 14. FIT AND PRUNE THE REGRESSION TREE####
set.seed(726)

initial_tree <- rpart(
  formula = prediction_formula,
  data = training_data,
  method = "anova",
  control = rpart.control(cp = 0.001, minsplit = 30, minbucket = 10, maxdepth = 30, xval = 10)
)

tree_cp_table <- as.data.frame(initial_tree$cptable) |>
  rownames_to_column(var = "tree_size") |>
  as_tibble()

minimum_xerror_row <- which.min(tree_cp_table$xerror)

one_standard_error_limit <-
  tree_cp_table$xerror[minimum_xerror_row] + tree_cp_table$xstd[minimum_xerror_row]

selected_tree_row <- tree_cp_table |>
  filter(xerror <= one_standard_error_limit) |>
  slice_max(order_by = CP, n = 1, with_ties = FALSE)

selected_cp <- selected_tree_row$CP

pruned_tree <- prune(initial_tree, cp = selected_cp)

tree_validation_predictions <- predict(pruned_tree, newdata = validation_data)
tree_validation_predictions <- pmax(tree_validation_predictions, 0)

tree_validation_metrics <- calculate_metrics(
  actual = validation_data$rented_bike_count,
  predicted = tree_validation_predictions,
  model_name = "Pruned regression tree",
  evaluation_period = "Validation"
)

write_csv(tree_cp_table, file.path(table_folder, "regression_tree_cp_table.csv"))
write_csv(tree_validation_metrics, file.path(table_folder, "regression_tree_validation_metrics.csv"))

# 15. CREATE A SIMPLIFIED TREE VISUALIZATION####
display_tree_row <- tree_cp_table |>
  filter(nsplit <= 8) |>
  slice_max(order_by = nsplit, n = 1, with_ties = FALSE)

display_tree <- prune(initial_tree, cp = display_tree_row$CP)

png(
  filename = file.path(plot_folder, "regression_tree_simplified_display.png"),
  width = 3000, height = 1800, res = 250
)

rpart.plot(
  display_tree,
  type = 2, extra = 101, under = TRUE, fallen.leaves = TRUE,
  faclen = 0, varlen = 0, tweak = 1.15, box.palette = "Blues",
  shadow.col = "gray", branch.lty = 3,
  main = "Simplified Regression Tree for Display"
)

dev.off()

# 16. TUNE THE RANDOM FOREST####
candidate_mtry_values <- 2:11
tuning_trees <- 200
number_of_trees <- 500

random_forest_tuning <- map_dfr(
  candidate_mtry_values,
  function(current_mtry) {
    cat("Testing mtry =", current_mtry, "...\n")
    flush.console()
    
    set.seed(726 + current_mtry)
    
    current_forest <- randomForest(
      formula = prediction_formula,
      data = training_data,
      ntree = tuning_trees,
      mtry = current_mtry,
      nodesize = 5,
      importance = FALSE
    )
    
    current_OOB_RMSE <- sqrt(tail(current_forest$mse, 1))
    
    cat("Completed mtry =", current_mtry, "| OOB RMSE =", round(current_OOB_RMSE, 3), "\n")
    flush.console()
    
    tibble(mtry = current_mtry, OOB_RMSE = current_OOB_RMSE)
  }
) |>
  arrange(OOB_RMSE)

selected_mtry <- random_forest_tuning |>
  slice_min(order_by = OOB_RMSE, n = 1, with_ties = FALSE) |>
  pull(mtry)

cat("\nRandom-forest tuning completed.\n", "Selected mtry:", selected_mtry, "\n")
print(random_forest_tuning, n = Inf, width = Inf)

write_csv(random_forest_tuning, file.path(table_folder, "random_forest_tuning_results.csv"))

# 17. FIT THE TUNED RANDOM FOREST####
set.seed(726)

random_forest_model <- randomForest(
  formula = prediction_formula,
  data = training_data,
  ntree = number_of_trees,
  mtry = selected_mtry,
  nodesize = 5,
  importance = TRUE
)

random_forest_validation_predictions <- predict(random_forest_model, newdata = validation_data)
random_forest_validation_predictions <- pmax(random_forest_validation_predictions, 0)

random_forest_validation_metrics <- calculate_metrics(
  actual = validation_data$rented_bike_count,
  predicted = random_forest_validation_predictions,
  model_name = "Tuned random forest",
  evaluation_period = "Validation"
)

# 18. SAVE RANDOM-FOREST IMPORTANCE####
importance_values <- randomForest::importance(random_forest_model)

random_forest_importance <- tibble(
  variable = rownames(importance_values),
  permutation_importance = importance_values[, "%IncMSE"],
  increase_in_node_purity = importance_values[, "IncNodePurity"]
) |>
  arrange(desc(permutation_importance))

print(random_forest_importance, n = Inf, width = Inf)

write_csv(random_forest_importance, file.path(table_folder, "random_forest_variable_importance.csv"))

# dplyr::recode is specified because car::recode masks it.
importance_plot_data <- random_forest_importance |>
  mutate(
    variable_label = dplyr::recode(
      variable,
      hour_factor = "Hour of day",
      temperature_c = "Temperature",
      humidity_percent = "Humidity",
      wind_speed_m_s = "Wind speed",
      visibility_10m = "Visibility",
      solar_radiation_mj_m2 = "Solar radiation",
      rainfall_mm = "Rainfall",
      snowfall_cm = "Snowfall",
      seasons = "Season",
      holiday = "Holiday",
      day_of_week = "Day of week"
    ),
    variable_label = reorder(variable_label, permutation_importance)
  )

importance_chart <- ggplot(importance_plot_data, aes(x = permutation_importance, y = variable_label)) +
  geom_col(fill = "#2C7FB8", width = 0.72) +
  labs(
    title = "Random-Forest Predictor Importance",
    subtitle = "Permutation importance based on increase in prediction error",
    x = "Increase in mean squared error (%)",
    y = NULL
  ) +
  theme_minimal(base_size = 13) +
  theme(
    plot.title = element_text(face = "bold"),
    panel.grid.major.y = element_blank()
  )

print(importance_chart)

ggsave(
  filename = file.path(plot_folder, "random_forest_importance_corrected.png"),
  plot = importance_chart, width = 9, height = 6.5, dpi = 300
)

# 19. COMPARE MODELS USING VALIDATION DATA####
validation_metrics <- bind_rows(
  baseline_validation_metrics,
  linear_validation_metrics,
  tree_validation_metrics,
  random_forest_validation_metrics
) |>
  arrange(RMSE) |>
  mutate(rank = row_number(), .before = model)

print(validation_metrics, width = Inf)

write_csv(validation_metrics, file.path(table_folder, "validation_model_comparison.csv"))

selected_model_name <- validation_metrics |> slice(1) |> pull(model)

cat("\nModel selected using validation RMSE:", selected_model_name, "\n")

validation_comparison_chart <- validation_metrics |>
  select(model, RMSE, MAE) |>
  pivot_longer(cols = c(RMSE, MAE), names_to = "metric", values_to = "value") |>
  ggplot(aes(x = reorder(model, value), y = value, fill = metric)) +
  geom_col(position = "dodge") +
  coord_flip() +
  labs(
    title = "Validation Performance of Candidate Models",
    x = NULL,
    y = "Prediction error",
    fill = "Metric"
  ) +
  scale_fill_manual(values = c(RMSE = "#2C7FB8", MAE = "#F28E2B")) +
  theme_minimal(base_size = 12)

ggsave(
  file.path(plot_folder, "validation_model_comparison.png"),
  validation_comparison_chart, width = 9, height = 6, dpi = 300
)

# 20. COMBINE TRAINING AND VALIDATION DATA####
development_data <- bind_rows(training_data, validation_data)

development_full <- bind_rows(training_full, validation_full) |>
  arrange(date, hour)

# 21. REFIT THE SELECTED MODEL####
if (selected_model_name == "Baseline mean model") {
  
  final_model <- mean(development_data$rented_bike_count)
  final_test_predictions <- rep(final_model, nrow(testing_data))
  
} else if (selected_model_name == "Multiple linear regression") {
  
  final_model <- lm(formula = prediction_formula, data = development_data)
  final_test_predictions <- predict(final_model, newdata = testing_data)
  
} else if (selected_model_name == "Pruned regression tree") {
  
  set.seed(726)
  final_initial_tree <- rpart(
    formula = prediction_formula,
    data = development_data,
    method = "anova",
    control = rpart.control(cp = 0.001, minsplit = 30, minbucket = 10, maxdepth = 30, xval = 10)
  )
  final_model <- prune(final_initial_tree, cp = selected_cp)
  final_test_predictions <- predict(final_model, newdata = testing_data)
  
} else if (selected_model_name == "Tuned random forest") {
  
  set.seed(726)
  final_model <- randomForest(
    formula = prediction_formula,
    data = development_data,
    ntree = number_of_trees,
    mtry = selected_mtry,
    nodesize = 5,
    importance = TRUE
  )
  final_test_predictions <- predict(final_model, newdata = testing_data)
  
} else {
  stop("The selected model name was not recognized.")
}

final_test_predictions <- pmax(final_test_predictions, 0)

if (any(is.na(final_test_predictions))) {
  stop("The final model produced missing test predictions.")
}

# 22. EVALUATE THE FINAL MODEL ONCE####
# The final test set is used only after model selection.
# Mean prediction error measures systematic bias;
# a negative value indicates average underprediction.
final_test_metrics <- calculate_metrics(
  actual = testing_data$rented_bike_count,
  predicted = final_test_predictions,
  model_name = selected_model_name,
  evaluation_period = "Final independent test"
)

print(final_test_metrics, width = Inf)

write_csv(final_test_metrics, file.path(table_folder, "final_independent_test_metrics.csv"))

# 23. SAVE FINAL TEST PREDICTIONS####
final_test_results <- testing_full |>
  transmute(
    date,
    hour,
    actual_rentals = rented_bike_count,
    predicted_rentals = as.numeric(final_test_predictions),
    prediction_error = predicted_rentals - actual_rentals,
    absolute_error = abs(prediction_error),
    underprediction = predicted_rentals < actual_rentals
  )

write_csv(final_test_results, file.path(output_folder, "final_test_predictions.csv"))

saveRDS(final_model, file.path(output_folder, "final_selected_predictive_model.rds"))

# 24. CREATE ACTUAL-VERSUS-PREDICTED PLOT####
actual_predicted_chart <- ggplot(final_test_results, aes(x = actual_rentals, y = predicted_rentals)) +
  geom_point(alpha = 0.40, color = "#2C7FB8") +
  geom_abline(intercept = 0, slope = 1, color = "#D95F02", linetype = "dashed", linewidth = 1) +
  labs(
    title = "Actual versus Predicted Hourly Bike Rentals",
    subtitle = paste("Final independent test:", selected_model_name),
    x = "Actual hourly rentals",
    y = "Predicted hourly rentals"
  ) +
  theme_minimal(base_size = 13)

ggsave(
  file.path(plot_folder, "final_actual_vs_predicted.png"),
  actual_predicted_chart, width = 8, height = 6, dpi = 300
)

# 25. CREATE HOURLY FORECAST FOR PRESCRIPTIVE ANALYSIS####
hourly_forecast_for_optimization <- final_test_results |>
  group_by(hour) |>
  summarise(
    mean_predicted_rentals = mean(predicted_rentals),
    median_predicted_rentals = median(predicted_rentals),
    mean_actual_rentals = mean(actual_rentals),
    .groups = "drop"
  )

write_csv(
  hourly_forecast_for_optimization,
  file.path(output_folder, "hourly_forecast_for_optimization.csv")
)

# 26. SAVE VALIDATION PREDICTIONS####
validation_predictions <- validation_full |>
  transmute(
    date,
    hour,
    actual_rentals = rented_bike_count,
    baseline_prediction = baseline_validation_predictions,
    linear_prediction = linear_validation_predictions,
    tree_prediction = tree_validation_predictions,
    random_forest_prediction = random_forest_validation_predictions
  )

write_csv(validation_predictions, file.path(table_folder, "all_validation_predictions.csv"))

# 27. SAVE MODEL INFORMATION####
model_information <- tibble(
  item = c(
    "Selected model", "Selection metric", "Selected mtry",
    "Number of random-forest trees", "Selected tree CP",
    "Training observations", "Validation observations", "Final-test observations"
  ),
  value = c(
    selected_model_name,
    "Validation RMSE",
    as.character(selected_mtry),
    as.character(number_of_trees),
    as.character(selected_cp),
    as.character(nrow(training_data)),
    as.character(nrow(validation_data)),
    as.character(nrow(testing_data))
  )
)

write_csv(model_information, file.path(table_folder, "final_model_information.csv"))

# 28. SAVE R SESSION INFORMATION####
capture.output(sessionInfo(), file = file.path(output_folder, "R_session_information.txt"))

# 29. FINAL VERIFICATION####
cat(
  "\n============================================\n",
  "CORRECTED PREDICTIVE ANALYSIS COMPLETED\n",
  "============================================\n",
  "Selected model:", selected_model_name, "\n",
  "Selected random-forest mtry:", selected_mtry, "\n",
  "Selected regression-tree CP:", selected_cp, "\n",
  "Number of table files:", length(list.files(table_folder)), "\n",
  "Number of plot files:", length(list.files(plot_folder, pattern = "[.]png$")), "\n",
  "Output folder:", output_folder, "\n"
)

cat("\nVALIDATION MODEL COMPARISON\n")
print(validation_metrics, width = Inf)

cat("\nFINAL INDEPENDENT TEST PERFORMANCE\n")
print(final_test_metrics, width = Inf)