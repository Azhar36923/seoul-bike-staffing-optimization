# ============================================================
# DSCI 726: CORRECTED PRESCRIPTIVE ANALYSIS
# Seoul Bike Sharing Staffing Optimization
# ============================================================
# Run this file only after the predictive analysis has produced
# final_test_predictions.csv, hourly_forecast_for_optimization.csv,
# and final_independent_test_metrics.csv.

# 1. LOAD PACKAGES####
library(tidyverse)
library(lpSolve)

# 2. DEFINE FOLDERS####
result_folder <- "D:/Semester 5/Operational Analytics/Project Github/Result"

predictive_folder   <- file.path(result_folder, "predictive")
prescriptive_folder <- file.path(result_folder, "prescriptive")

table_folder <- file.path(prescriptive_folder, "tables")
plot_folder  <- file.path(prescriptive_folder, "plots")
model_folder <- file.path(prescriptive_folder, "models")

dir.create(prescriptive_folder, recursive = TRUE, showWarnings = FALSE)
dir.create(table_folder, recursive = TRUE, showWarnings = FALSE)
dir.create(plot_folder, recursive = TRUE, showWarnings = FALSE)
dir.create(model_folder, recursive = TRUE, showWarnings = FALSE)

# 3. IMPORT CORRECTED PREDICTIVE OUTPUTS####
forecast_file        <- file.path(predictive_folder, "hourly_forecast_for_optimization.csv")
test_prediction_file <- file.path(predictive_folder, "final_test_predictions.csv")
test_metrics_file    <- file.path(predictive_folder, "tables", "final_independent_test_metrics.csv")

for (f in c(forecast_file, test_prediction_file, test_metrics_file)) {
  if (!file.exists(f)) stop(paste("File not found:", f, "- run the predictive script first."))
}

hourly_forecast <- read_csv(forecast_file, show_col_types = FALSE) |>
  mutate(hour = as.integer(hour)) |>
  arrange(hour)

final_test_results <- read_csv(test_prediction_file, show_col_types = FALSE) |>
  mutate(date = as.Date(date), hour = as.integer(hour)) |>
  arrange(date, hour)

if (!all(c("hour", "mean_predicted_rentals") %in% names(hourly_forecast))) {
  stop("The hourly forecast file does not contain the required columns.")
}

if (!all(c("date", "hour", "actual_rentals", "predicted_rentals") %in% names(final_test_results))) {
  stop("The final-test file does not contain the required columns.")
}

if (!identical(sort(unique(hourly_forecast$hour)), 0:23)) {
  stop("The hourly forecast must contain one record for every hour from 0 to 23.")
}

# 4. DOCUMENT BASE-CASE ASSUMPTIONS####
base_hourly_wage         <- 20
base_productivity        <- 100   # rentals per employee-hour (combined workload)
base_demand_buffer       <- 0.10
base_short_shift_premium <- 0.10
base_minimum_staff       <- 1
base_maximum_starts      <- 20
base_shift_lengths       <- c(4, 8)

# Mean prediction error is predicted minus actual, read from the
# final independent test. A negative value (-56.25) means the
# model underpredicts on average.
final_test_metrics    <- read_csv(test_metrics_file, show_col_types = FALSE)
mean_prediction_error <- round(final_test_metrics$mean_prediction_error[1], 2)
bias_correction       <- abs(mean_prediction_error)
bias_label            <- format(bias_correction, nsmall = 2)

model_assumptions <- tribble(
  ~assumption, ~base_value, ~treatment,
  "Hourly wage", "$20 per employee-hour", "Scenario assumption",
  "Productivity", "100 rentals per employee-hour", "Scenario assumption",
  "Demand buffer", "10%", "Tested against 0% and 20%",
  "Shift lengths", "4 hours and 8 hours", "Integer decision variables",
  "Four-hour premium", "10%", "Scenario assumption",
  "Eight-hour break", "One paid hour", "Break after hour 3 or 4",
  "Availability", "Maximum 20 starts per hour", "Aggregate availability bound",
  "Minimum coverage", "One employee per hour", "Service requirement",
  "Mean prediction error", paste(format(mean_prediction_error, nsmall = 2), "rentals"), "Predicted minus actual",
  "Bias correction", paste0("+", bias_label, " rentals"), "Sensitivity scenario"
)

write_csv(model_assumptions, file.path(table_folder, "prescriptive_model_assumptions.csv"))

# 5. CREATE SHIFT DEFINITIONS AND COVERAGE####
# Four-hour shifts have no modeled break. Eight-hour shifts have
# one paid break, which may occur after three or four work hours.
create_shift_structure <- function(shift_lengths, maximum_starts = 20) {
  
  shift_definitions <- map_dfr(
    shift_lengths,
    function(length_value) {
      break_values <- if (length_value == 8) c(3L, 4L) else NA_integer_
      crossing(start_hour = 0:23, shift_length = length_value, break_offset = break_values)
    }
  ) |>
    arrange(start_hour, shift_length, break_offset) |>
    mutate(
      shift_id = row_number(),
      shift_name = paste0(
        "start_", str_pad(start_hour, 2, pad = "0"), "_", shift_length, "h",
        if_else(is.na(break_offset), "_no_break", paste0("_break_", break_offset))
      )
    )
  
  coverage_matrix <- map_dfc(
    seq_len(nrow(shift_definitions)),
    function(i) {
      start_value  <- shift_definitions$start_hour[i]
      length_value <- shift_definitions$shift_length[i]
      break_value  <- shift_definitions$break_offset[i]
      
      work_offsets <- 0:(length_value - 1)
      if (!is.na(break_value)) work_offsets <- work_offsets[work_offsets != break_value]
      
      covered_hours <- (start_value + work_offsets) %% 24
      as.integer(0:23 %in% covered_hours)
    }
  ) |>
    as.matrix()
  
  start_matrix <- map_dfc(
    seq_len(nrow(shift_definitions)),
    function(i) as.integer(0:23 == shift_definitions$start_hour[i])
  ) |>
    as.matrix()
  
  colnames(coverage_matrix) <- shift_definitions$shift_name
  colnames(start_matrix)    <- shift_definitions$shift_name
  
  list(
    definitions  = shift_definitions,
    coverage     = coverage_matrix,
    starts       = start_matrix,
    availability = rep(maximum_starts, 24)
  )
}

# 6. DEFINE AND SOLVE THE INTEGER PROGRAM####
solve_staffing_model <- function(
    hourly_predictions,
    hourly_wage,
    productivity,
    demand_buffer,
    shift_lengths = c(4, 8),
    short_shift_premium = 0.10,
    minimum_staff = 1,
    maximum_starts = 20) {
  
  required_staff <- ceiling(hourly_predictions * (1 + demand_buffer) / productivity) |>
    pmax(minimum_staff)
  
  structure   <- create_shift_structure(shift_lengths = shift_lengths, maximum_starts = maximum_starts)
  definitions <- structure$definitions
  
  cost_per_employee <- if_else(
    definitions$shift_length == 4,
    definitions$shift_length * hourly_wage * (1 + short_shift_premium),
    definitions$shift_length * hourly_wage
  )
  
  constraint_matrix    <- rbind(structure$coverage, structure$starts)
  constraint_direction <- c(rep(">=", 24), rep("<=", 24))
  constraint_rhs       <- c(required_staff, structure$availability)
  
  solution <- lp(
    direction    = "min",
    objective.in = cost_per_employee,
    const.mat    = constraint_matrix,
    const.dir    = constraint_direction,
    const.rhs    = constraint_rhs,
    all.int      = TRUE
  )
  
  if (solution$status != 0) {
    stop(paste("No optimal staffing solution. lpSolve status:", solution$status))
  }
  
  decision_values <- round(solution$solution)
  scheduled_staff <- as.numeric(structure$coverage %*% decision_values)
  
  decision_table <- definitions |>
    mutate(
      employees_starting = decision_values,
      cost_per_employee  = cost_per_employee,
      total_shift_cost   = employees_starting * cost_per_employee
    )
  
  coverage_table <- tibble(
    hour              = 0:23,
    predicted_rentals = hourly_predictions,
    required_staff    = required_staff,
    scheduled_staff   = scheduled_staff,
    excess_staff      = scheduled_staff - required_staff
  )
  
  list(
    solution                = solution,
    decision_table          = decision_table,
    coverage_table          = coverage_table,
    total_cost              = sum(decision_table$total_shift_cost),
    total_starts            = sum(decision_table$employees_starting),
    paid_employee_hours     = sum(decision_table$employees_starting * decision_table$shift_length),
    covered_employee_hours  = sum(scheduled_staff),
    required_employee_hours = sum(required_staff)
  )
}

# 7. SOLVE THE BASE CASE####
base_model <- solve_staffing_model(
  hourly_predictions  = hourly_forecast$mean_predicted_rentals,
  hourly_wage         = base_hourly_wage,
  productivity        = base_productivity,
  demand_buffer       = base_demand_buffer,
  shift_lengths       = base_shift_lengths,
  short_shift_premium = base_short_shift_premium,
  minimum_staff       = base_minimum_staff,
  maximum_starts      = base_maximum_starts
)

base_coverage  <- base_model$coverage_table
base_decisions <- base_model$decision_table

optimal_shift_schedule <- base_decisions |> filter(employees_starting > 0)

base_summary <- tibble(
  measure = c(
    "Minimum daily cost",
    "Employee shift starts",
    "Paid employee-hours",
    "Covered employee-hours after breaks",
    "Required employee-hours",
    "Excess covered employee-hours"
  ),
  value = c(
    base_model$total_cost,
    base_model$total_starts,
    base_model$paid_employee_hours,
    base_model$covered_employee_hours,
    base_model$required_employee_hours,
    sum(base_coverage$excess_staff)
  )
)

write_csv(base_summary, file.path(table_folder, "optimal_staffing_summary.csv"))
write_csv(base_coverage, file.path(table_folder, "hourly_staffing_coverage.csv"))
write_csv(base_decisions, file.path(table_folder, "all_shift_decision_variables.csv"))
write_csv(optimal_shift_schedule, file.path(table_folder, "optimal_shift_schedule.csv"))
saveRDS(base_model, file.path(model_folder, "base_staffing_optimization.rds"))

# 8. VALIDATE BASE-CASE FEASIBILITY####
base_validation <- tibble(
  test = c(
    "Optimal solver status",
    "Every hour meets required coverage",
    "Decision variables are nonnegative integers",
    "Hourly start limits are satisfied"
  ),
  passed = c(
    base_model$solution$status == 0,
    all(base_coverage$scheduled_staff >= base_coverage$required_staff),
    all(base_decisions$employees_starting >= 0) &&
      all(base_decisions$employees_starting %% 1 == 0),
    all(
      base_decisions |>
        group_by(start_hour) |>
        summarise(starts = sum(employees_starting), .groups = "drop") |>
        pull(starts) <= base_maximum_starts
    )
  )
)

write_csv(base_validation, file.path(table_folder, "optimization_validation.csv"))

# 9. TEST BUFFERS AGAINST INDIVIDUAL TEST-DAY DEMAND####
# (Professor's feedback: how often would the schedule be understaffed
# on individual days, and is the 20% buffer worth the extra cost?)
# Each buffer creates one representative schedule, which is compared
# with actual demand in every hour of every final-test day.
evaluate_buffer <- function(buffer_value) {
  model <- solve_staffing_model(
    hourly_predictions  = hourly_forecast$mean_predicted_rentals,
    hourly_wage         = base_hourly_wage,
    productivity        = base_productivity,
    demand_buffer       = buffer_value,
    shift_lengths       = base_shift_lengths,
    short_shift_premium = base_short_shift_premium,
    minimum_staff       = base_minimum_staff,
    maximum_starts      = base_maximum_starts
  )
  
  hourly_evaluation <- final_test_results |>
    left_join(model$coverage_table |> select(hour, scheduled_staff), by = "hour") |>
    mutate(
      actual_required_staff = pmax(ceiling(actual_rentals / base_productivity), base_minimum_staff),
      understaffed   = scheduled_staff < actual_required_staff,
      staff_shortage = pmax(actual_required_staff - scheduled_staff, 0),
      demand_buffer  = buffer_value
    )
  
  daily_evaluation <- hourly_evaluation |>
    group_by(date, demand_buffer) |>
    summarise(
      understaffed_hours     = sum(understaffed),
      maximum_staff_shortage = max(staff_shortage),
      any_understaffing      = any(understaffed),
      .groups = "drop"
    )
  
  summary <- tibble(
    demand_buffer             = buffer_value,
    daily_cost                = model$total_cost,
    test_hours                = nrow(hourly_evaluation),
    understaffed_hours        = sum(hourly_evaluation$understaffed),
    understaffed_hour_percent = mean(hourly_evaluation$understaffed) * 100,
    test_days                 = n_distinct(hourly_evaluation$date),
    days_with_understaffing   = sum(daily_evaluation$any_understaffing),
    understaffed_day_percent  = mean(daily_evaluation$any_understaffing) * 100,
    maximum_staff_shortage    = max(hourly_evaluation$staff_shortage)
  )
  
  list(hourly = hourly_evaluation, daily = daily_evaluation, summary = summary)
}

buffer_values  <- c(0, 0.10, 0.20)
buffer_results <- map(buffer_values, evaluate_buffer)

buffer_hourly_results <- map_dfr(buffer_results, "hourly")
buffer_daily_results  <- map_dfr(buffer_results, "daily")
buffer_summary        <- map_dfr(buffer_results, "summary")

write_csv(buffer_hourly_results, file.path(table_folder, "buffer_test_hourly.csv"))
write_csv(buffer_daily_results, file.path(table_folder, "buffer_test_daily.csv"))
write_csv(buffer_summary, file.path(table_folder, "buffer_test_summary.csv"))

# 10. COMPARE OPTIMIZED, EIGHT-HOUR-ONLY, AND FIXED STAFFING####
# (Professor's feedback: compare with a simple fixed-staffing plan.)
eight_hour_model <- solve_staffing_model(
  hourly_predictions  = hourly_forecast$mean_predicted_rentals,
  hourly_wage         = base_hourly_wage,
  productivity        = base_productivity,
  demand_buffer       = base_demand_buffer,
  shift_lengths       = 8,
  short_shift_premium = base_short_shift_premium,
  minimum_staff       = base_minimum_staff,
  maximum_starts      = base_maximum_starts
)

fixed_staff_count <- max(base_coverage$required_staff)
fixed_staff_hours <- fixed_staff_count * 24
fixed_staff_cost  <- fixed_staff_hours * base_hourly_wage

staffing_plan_comparison <- tibble(
  staffing_plan = c(
    "Optimized mixed 4-hour and 8-hour shifts",
    "Optimized 8-hour shifts only",
    "Simple fixed staffing at daily peak"
  ),
  daily_cost = c(base_model$total_cost, eight_hour_model$total_cost, fixed_staff_cost),
  paid_employee_hours = c(base_model$paid_employee_hours, eight_hour_model$paid_employee_hours, fixed_staff_hours),
  required_employee_hours = base_model$required_employee_hours,
  excess_paid_hours = c(
    base_model$paid_employee_hours,
    eight_hour_model$paid_employee_hours,
    fixed_staff_hours
  ) - base_model$required_employee_hours
) |>
  arrange(daily_cost)

write_csv(staffing_plan_comparison, file.path(table_folder, "staffing_plan_comparison.csv"))

# 11. RUN SENSITIVITY ANALYSIS####
# (Professor's feedback: test different productivity assumptions
# and demand buffers.)
run_sensitivity_scenario <- function(hourly_wage, productivity, demand_buffer, bias_adjustment, shift_plan) {
  
  adjusted_forecast <- pmax(hourly_forecast$mean_predicted_rentals + bias_adjustment, 0)
  
  selected_lengths <- if (shift_plan == "Mixed 4-hour and 8-hour") c(4, 8) else 8
  
  model <- solve_staffing_model(
    hourly_predictions  = adjusted_forecast,
    hourly_wage         = hourly_wage,
    productivity        = productivity,
    demand_buffer       = demand_buffer,
    shift_lengths       = selected_lengths,
    short_shift_premium = base_short_shift_premium,
    minimum_staff       = base_minimum_staff,
    maximum_starts      = base_maximum_starts
  )
  
  tibble(
    hourly_wage     = hourly_wage,
    productivity    = productivity,
    demand_buffer   = demand_buffer,
    bias_adjustment = bias_adjustment,
    forecast_case   = if_else(
      bias_adjustment == 0,
      "Original corrected forecast",
      paste("Forecast plus", bias_label, "rentals")
    ),
    shift_plan              = shift_plan,
    daily_cost              = model$total_cost,
    employee_starts         = model$total_starts,
    paid_employee_hours     = model$paid_employee_hours,
    required_employee_hours = model$required_employee_hours
  )
}

sensitivity_design <- crossing(
  hourly_wage     = c(18, 20, 22),
  productivity    = c(75, 100, 125),
  demand_buffer   = c(0, 0.10, 0.20),
  bias_adjustment = c(0, bias_correction),
  shift_plan      = c("Mixed 4-hour and 8-hour", "8-hour only")
)

sensitivity_results <- pmap_dfr(sensitivity_design, run_sensitivity_scenario) |>
  arrange(daily_cost)

write_csv(sensitivity_results, file.path(table_folder, "sensitivity_analysis.csv"))

# 12. CREATE VISUALIZATIONS####
coverage_chart <- base_coverage |>
  select(hour, required_staff, scheduled_staff) |>
  pivot_longer(cols = c(required_staff, scheduled_staff), names_to = "series", values_to = "employees") |>
  mutate(
    series = factor(
      series,
      levels = c("required_staff", "scheduled_staff"),
      labels = c("Required staff", "Scheduled staff")
    )
  ) |>
  ggplot(aes(hour, employees, color = series)) +
  geom_step(linewidth = 1.1) +
  geom_point(size = 2) +
  scale_x_continuous(breaks = 0:23) +
  labs(
    title = "Required and Optimally Scheduled Employees",
    subtitle = "Corrected base-case integer-programming solution",
    x = "Hour of day",
    y = "Employees",
    color = NULL
  ) +
  theme_minimal(base_size = 12) +
  theme(legend.position = "bottom")

shift_start_chart <- optimal_shift_schedule |>
  mutate(
    shift_type = if_else(
      shift_length == 4,
      "4-hour shift",
      paste0("8-hour shift, break offset ", break_offset)
    )
  ) |>
  ggplot(aes(start_hour, employees_starting, fill = shift_type)) +
  geom_col(position = "dodge") +
  scale_x_continuous(breaks = 0:23) +
  labs(
    title = "Optimal Employee Shift Starts",
    x = "Starting hour",
    y = "Employees beginning shift",
    fill = NULL
  ) +
  theme_minimal(base_size = 12) +
  theme(legend.position = "bottom")

buffer_chart <- buffer_summary |>
  mutate(buffer = paste0(round(demand_buffer * 100), "%")) |>
  ggplot(aes(buffer, understaffed_hour_percent)) +
  geom_col(fill = "#D95F02") +
  geom_text(aes(label = paste0(round(understaffed_hour_percent, 1), "%")), vjust = -0.3) +
  labs(
    title = "Understaffing on Individual Final-Test Days",
    subtitle = "Actual hourly demand compared with representative schedules",
    x = "Demand buffer",
    y = "Understaffed test hours (%)"
  ) +
  theme_minimal(base_size = 12)

plan_chart <- staffing_plan_comparison |>
  ggplot(aes(reorder(staffing_plan, daily_cost), daily_cost)) +
  geom_col(fill = "#1B9E77") +
  geom_text(aes(label = scales::dollar(daily_cost, accuracy = 1)), hjust = -0.1) +
  coord_flip() +
  labs(
    title = "Daily Cost of Alternative Staffing Plans",
    x = NULL,
    y = "Minimum daily staffing cost"
  ) +
  theme_minimal(base_size = 12) +
  expand_limits(y = max(staffing_plan_comparison$daily_cost) * 1.15)

sensitivity_chart <- sensitivity_results |>
  filter(hourly_wage == base_hourly_wage, shift_plan == "Mixed 4-hour and 8-hour") |>
  mutate(
    buffer = paste0(round(demand_buffer * 100), "%"),
    productivity = paste0(productivity, " rentals per employee-hour")
  ) |>
  ggplot(aes(buffer, daily_cost, color = forecast_case, group = forecast_case)) +
  geom_line(linewidth = 1) +
  geom_point(size = 2.5) +
  facet_wrap(~ productivity) +
  scale_y_continuous(labels = scales::dollar) +
  labs(
    title = "Sensitivity of Daily Staffing Cost",
    subtitle = "Effects of productivity, demand buffer, and bias correction",
    x = "Demand buffer",
    y = "Minimum daily staffing cost",
    color = NULL
  ) +
  theme_minimal(base_size = 11) +
  theme(legend.position = "bottom")

# Save each plot with its own line
ggsave(file.path(plot_folder, "required_vs_scheduled_staff.png"), coverage_chart, width = 10, height = 6, dpi = 300)
ggsave(file.path(plot_folder, "optimal_shift_starts.png"), shift_start_chart, width = 10, height = 6, dpi = 300)
ggsave(file.path(plot_folder, "buffer_understaffing_test.png"), buffer_chart, width = 10, height = 6, dpi = 300)
ggsave(file.path(plot_folder, "staffing_plan_cost_comparison.png"), plan_chart, width = 10, height = 6, dpi = 300)
ggsave(file.path(plot_folder, "sensitivity_total_cost.png"), sensitivity_chart, width = 10, height = 6, dpi = 300)

# 13. DOCUMENT THE MATHEMATICAL FORMULATION####
model_formulation <- tribble(
  ~component, ~specification,
  "Decision variables", "Employees beginning each permitted shift at each hour",
  "Variable type", "Nonnegative integer",
  "Objective", "Minimize total paid daily labor cost",
  "Coverage constraints", "Scheduled working employees must meet or exceed hourly requirements",
  "Availability constraints", "Total shift starts at each hour cannot exceed 20",
  "Break constraints", "Each eight-hour shift has one paid break after hour 3 or 4",
  "Shift lengths", "Four-hour and eight-hour shifts",
  "Solution method", "Integer linear programming using lpSolve"
)

write_csv(model_formulation, file.path(table_folder, "model_formulation.csv"))

# 14. SAVE SESSION INFORMATION AND OUTPUT INVENTORY####
capture.output(sessionInfo(), file = file.path(prescriptive_folder, "R_session_information.txt"))

output_inventory <- tibble(
  saved_file = list.files(prescriptive_folder, recursive = TRUE, full.names = FALSE)
)

write_csv(output_inventory, file.path(prescriptive_folder, "prescriptive_output_inventory.csv"))

# 15. FINAL VERIFICATION####
cat(
  "\n============================================\n",
  "CORRECTED PRESCRIPTIVE ANALYSIS COMPLETED\n",
  "============================================\n",
  "Base-case minimum daily cost:", scales::dollar(base_model$total_cost), "\n",
  "All base-case constraints satisfied:", all(base_validation$passed), "\n",
  "Number of table files:", length(list.files(table_folder)), "\n",
  "Number of plot files:", length(list.files(plot_folder, pattern = "[.]png$")), "\n",
  "Output folder:", prescriptive_folder, "\n"
)

cat("\nSTAFFING PLAN COMPARISON\n")
print(staffing_plan_comparison, width = Inf)

cat("\nBUFFER TEST ON INDIVIDUAL DAYS\n")
print(buffer_summary, width = Inf)