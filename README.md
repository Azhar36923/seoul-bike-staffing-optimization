# Predicting Hourly Bike Rental Demand and Optimizing Staff Schedules

**Authors:** Azharul Islam and Khatuna Jannat

This project forecasts hourly demand for Seoul's public bike-sharing system and converts that forecast into a minimum-cost staff schedule. It combines three stages of analytics:

1. **Descriptive analysis:** cleans the data, separates system closures from real demand, and identifies hourly, seasonal, and weather patterns.
2. **Predictive analysis:** compares four models on a chronological validation period and evaluates the selected model once on unseen data.
3. **Prescriptive analysis:** uses integer programming to choose four-hour and eight-hour shift starts that cover every hourly staffing requirement at the lowest labor cost.

## Key Results

| Stage | Result |
|---|---|
| Data | 8,760 hourly records (Dec 2017 – Nov 2018); 8,465 functioning hours used for modeling |
| Demand pattern | Peaks at 8 a.m. (~1,050 rentals) and 6 p.m. (~1,554 rentals); summer demand is about 4.6 times winter demand |
| Selected model | Tuned random forest (mtry = 10, 500 trees), lowest validation RMSE (316.41) |
| Final test performance | RMSE 222.07, MAE 143.63, R² 0.786, mean prediction error −56.25 rentals |
| Optimal schedule | $4,360 per day with 43 shift starts; every hour fully covered |
| Compared with 8-hour shifts only | Saves $280 per day (6.03%) |
| Compared with fixed peak staffing | Saves $2,360 per day (35.12%) |
| Demand buffer test | 10% buffer: 35.5% of test hours understaffed; 20% buffer: 26.4% for $392 more per day |

## Key Figures

### Descriptive analysis

**Average rentals by hour:** two commuting peaks, at 8 a.m. and 6 p.m.

<img src="Result/descriptive/charts/hourly_demand.png" width="700">

**Hourly rentals by season:** winter demand is far lower than the other seasons.

<img src="Result/descriptive/charts/seasonal_demand.png" width="700">

### Predictive analysis

**Validation comparison of candidate models:** the tuned random forest has the lowest error.

<img src="Result/predictive/plots/validation_model_comparison.png" width="700">

**Random-forest predictor importance:** hour of day is the strongest predictor, followed by temperature and day of week.

<img src="Result/predictive/plots/random_forest_importance_corrected.png" width="700">

**Actual vs. predicted rentals on the final test period:** R² = 0.786.

<img src="Result/predictive/plots/final_actual_vs_predicted.png" width="700">

### Prescriptive analysis

**Required vs. scheduled staff:** the optimal schedule meets the requirement in every hour.

<img src="Result/prescriptive/plots/required_vs_scheduled_staff.png" width="700">

**Optimal shift starts:** four-hour shifts cover the afternoon and evening peak; eight-hour shifts cover the morning.

<img src="Result/prescriptive/plots/optimal_shift_starts.png" width="700">

**Daily cost of alternative staffing plans:** the optimized mix is the lowest-cost plan.

<img src="Result/prescriptive/plots/staffing_plan_cost_comparison.png" width="700">

**Understaffing on individual test days by demand buffer:** larger buffers reduce, but do not remove, understaffing.

<img src="Result/prescriptive/plots/buffer_understaffing_test.png" width="700">

The final report shows the key figures. All other plots and tables in `Result/` are supporting results produced by the code.

## Repository Structure

```
├── Code/
│   ├── 01_descriptive_analysis.R
│   ├── 02_predictive_analysis.R
│   └── 03_prescriptive_analysis.R
├── data/
│   ├── raw/          SeoulBikeData.csv (original dataset)
│   └── cleaned/      SeoulBikeData_Cleaned.csv (created by the descriptive script)
├── Result/
│   ├── descriptive/  tables, charts, reports
│   ├── predictive/   tables, plots, test predictions, hourly forecast, final model
│   └── prescriptive/ tables, plots, models
└── Report/           Proposal, work plan, stage reports, final analysis, executive summary (PDF)
```

## How to Run

1. Install R and RStudio.
2. Install the required packages:

   ```r
   install.packages(c("tidyverse", "lubridate", "janitor", "broom", "car",
                      "rpart", "rpart.plot", "randomForest", "lpSolve"))
   ```

3. Update the folder paths in **section 2** of each script to match the location on your computer.
4. Run the scripts in this order:
   1. `Code/01_descriptive_analysis.R`
   2. `Code/02_predictive_analysis.R` (takes about 5–8 minutes because of random-forest tuning)
   3. `Code/03_prescriptive_analysis.R`

Each script uses the outputs of the previous one. Random steps use fixed seeds, so the results are reproducible.

## Methods Summary

- **No data leakage:** observations are kept in time order. Training (first 6,768 hours) fits and tunes the models, validation (next 833 hours) selects the model, and the final test (last 864 hours) is used once.
- **Tuning:** random-forest `mtry` selected by out-of-bag RMSE; regression tree pruned with 10-fold cross-validation and the one-standard-error rule.
- **Staffing requirement:** required staff per hour = predicted rentals × (1 + buffer) ÷ 100, rounded up, with at least one employee. The rate of 100 rentals per employee-hour represents the combined workload of bike redistribution, station monitoring, customer help, inspection, and minor maintenance.
- **Integer program:** minimizes daily labor cost ($20 per hour, 10% premium on four-hour shifts, one paid break in each eight-hour shift) subject to hourly coverage and at most 20 shift starts per hour.
- **Sensitivity analysis:** 108 scenarios across wages, productivity, demand buffers, forecast-bias correction, and shift structure.

Wage, productivity, and buffer values are planning assumptions, not measured operating data.

## Reports

- [Final Analysis](Report/06_Final_Analysis.pdf)
- [Executive Summary](Report/07_Executive_Summary.pdf)
- [Descriptive Analysis](Report/03_Descriptive_Analysis.pdf)
- [Predictive Analysis](Report/04_Predictive_Analysis.pdf)
- [Prescriptive Analysis](Report/05_Prescriptive_Analysis.pdf)
- [Project Proposal](Report/01_Project_Proposal.pdf)
- [Work Plan](Report/02_Work_Plan.pdf)

## Data Source

Seoul Bike Sharing Demand [Dataset]. (2020). UCI Machine Learning Repository. https://doi.org/10.24432/C5F62R

Sathishkumar, V. E., & Cho, Y. (2020). A rule-based model for Seoul Bike sharing demand prediction using weather data. *European Journal of Remote Sensing, 53*(sup1), 166–183. https://doi.org/10.1080/22797254.2020.1725789
