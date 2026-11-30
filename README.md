# Seoul Bike Sharing: Demand Forecasting and Staff Schedule Optimization

**Author:** Azharul Islam

How many staff does a bike-sharing system need each hour, and how should their shifts be arranged to cover that need as cheaply as possible? This project answers both questions for Seoul's public bike-sharing system. A machine-learning model forecasts hourly rentals, the forecast becomes an hourly staffing requirement, and an integer program picks the lowest-cost mix of 4-hour and 8-hour shifts that covers every hour.

The work has three stages:

| Stage | Question | Approach |
|---|---|---|
| **Descriptive** | What drives demand? | Data cleaning, separating system closures from real zero demand, hourly, seasonal and weather patterns |
| **Predictive** | How many rentals will there be each hour? | Four candidate models compared on a chronological validation period; the winner is tested once on unseen data |
| **Prescriptive** | How should staff be scheduled? | Integer programming over shift start times to minimize daily labor cost |

## Key Results

| Area | Result |
|---|---|
| Data | 8,760 hourly records (Dec 2017 – Nov 2018); 8,465 functioning hours used for modeling |
| Demand pattern | Commuter peaks at 8 a.m. (~1,050 rentals) and 6 p.m. (~1,554 rentals); summer demand is about 4.6× winter demand |
| Selected model | Tuned random forest (`mtry` = 10, 500 trees), lowest validation RMSE (316.41) |
| Final test performance | RMSE 222.07 · MAE 143.63 · R² 0.786 · mean error −56.25 rentals (tends to under-predict) |
| Optimal schedule | **$4,360 per day**, 43 shift starts, every hour fully covered with zero excess coverage |
| vs. 8-hour shifts only | Saves $280 per day (6.0%) |
| vs. fixed staffing at the daily peak | Saves $2,360 per day (35.1%) |
| Demand buffer test | 10% buffer leaves 35.5% of test hours understaffed; a 20% buffer cuts that to 26.4% for $392 more per day |

## Model Comparison

Validation period (Sep 11 – Oct 22, 2018):

| Rank | Model | RMSE | MAE | R² |
|---|---|---|---|---|
| 1 | Tuned random forest | 316.41 | 232.44 | 0.776 |
| 2 | Pruned regression tree | 374.30 | 267.58 | 0.686 |
| 3 | Multiple linear regression | 395.54 | 297.45 | 0.650 |
| 4 | Baseline mean model | 758.55 | 610.69 | −0.289 |

## Key Figures

### Descriptive analysis

**Average rentals by hour:** two commuting peaks, at 8 a.m. and 6 p.m.

<img src="Result/descriptive/charts/hourly_demand.png" width="700">

**Hourly rentals by season:** winter demand is far lower than in the other seasons.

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

**Optimal shift starts:** 4-hour shifts cover the afternoon and evening peak; 8-hour shifts cover the morning.

<img src="Result/prescriptive/plots/optimal_shift_starts.png" width="700">

**Daily cost of alternative staffing plans:** the optimized mix is the cheapest plan.

<img src="Result/prescriptive/plots/staffing_plan_cost_comparison.png" width="700">

**Understaffing on test days by demand buffer:** larger buffers reduce understaffing but do not remove it.

<img src="Result/prescriptive/plots/buffer_understaffing_test.png" width="700">

All other plots and tables in `Result/` are supporting outputs produced by the code.

## Methods

**Avoiding data leakage.** Observations stay in time order, with no random shuffling:

| Partition | Hours | Dates | Purpose |
|---|---|---|---|
| Training | 6,768 | Dec 1, 2017 – Sep 10, 2018 | Fit and tune models |
| Validation | 833 | Sep 11 – Oct 22, 2018 | Select the model |
| Final test | 864 | Oct 23 – Nov 30, 2018 | Evaluate once |

**Tuning.** Random-forest `mtry` is chosen by out-of-bag RMSE. The regression tree is pruned with 10-fold cross-validation and the one-standard-error rule. The selected model is refit on training + validation data before the final test.

**Staffing requirement.**

```
required staff per hour = ceiling( predicted rentals × (1 + buffer) ÷ 100 ),  minimum 1
```

The rate of 100 rentals per employee-hour stands for the combined workload of bike redistribution, station monitoring, customer help, inspection and minor maintenance.

**Integer program.** Decision variables are the number of 4-hour and 8-hour shifts starting at each hour. The objective minimizes daily labor cost, subject to:

- $20 per employee-hour, with a 10% premium on 4-hour shifts
- one paid break in each 8-hour shift (after hour 3 or 4)
- every hour's requirement covered, with at least one employee on duty
- at most 20 shift starts per hour

**Sensitivity analysis.** 108 scenarios vary wages, productivity, demand buffer (0%, 10%, 20%), forecast-bias correction (+56.25 rentals) and shift structure.

> Wage, productivity and buffer values are planning assumptions, not measured operating data.

## Repository Structure

```
├── Code/
│   ├── 01_descriptive_analysis.R    Cleans data, summary tables, charts
│   ├── 02_predictive_analysis.R     Model training, validation, final test, hourly forecast
│   └── 03_prescriptive_analysis.R   Integer program, plan comparison, buffer and sensitivity tests
├── data/
│   ├── raw/          SeoulBikeData.csv (original dataset)
│   └── cleaned/      SeoulBikeData_Cleaned.csv (created by script 01)
├── Result/
│   ├── descriptive/  tables, charts, console report
│   ├── predictive/   tables, plots, test predictions, hourly forecast, saved model (.rds)
│   └── prescriptive/ tables, plots, saved optimization model (.rds)
└── Report/           Proposal, work plan, stage reports, executive summary, final analysis (PDF)
```

## How to Run

1. Install [R](https://cran.r-project.org/) (RStudio recommended).
2. Install the required packages:

   ```r
   install.packages(c("tidyverse", "lubridate", "janitor", "broom", "car",
                      "rpart", "rpart.plot", "randomForest", "lpSolve", "scales"))
   ```

3. Clone the repository:

   ```bash
   git clone https://github.com/Azhar36923/seoul-bike-staffing-optimization.git
   ```

4. Update the folder paths in **section 2** of each script. They currently point to `D:/Semester 5/Operational Analytics/Project Github/`; replace that part with the location of your clone.
5. Run the scripts in order. Each one uses the outputs of the one before it.
   1. `Code/01_descriptive_analysis.R`
   2. `Code/02_predictive_analysis.R` (about 5–8 minutes because of random-forest tuning)
   3. `Code/03_prescriptive_analysis.R`

Random steps use fixed seeds, so results are reproducible. R session details for each run are saved in `Result/predictive/R_session_information.txt` and `Result/prescriptive/R_session_information.txt`.

## Reports

- [Final Analysis](Report/07%20Final%20Analysis.pdf)
- [Executive Summary](Report/06%20Executive%20Summary.pdf)
- [Descriptive Analysis](Report/03%20Descriptive%20Analysis.pdf)
- [Predictive Analysis](Report/04%20Predictive%20Analysis.pdf)
- [Prescriptive Analysis](Report/05%20Prescriptive%20Analysis.pdf)
- [Project Proposal](Report/01%20Project%20Proposal.pdf)
- [Work Plan](Report/02%20Work%20Plan.pdf)

## Data Source

Seoul Bike Sharing Demand [Dataset]. (2020). UCI Machine Learning Repository. https://doi.org/10.24432/C5F62R

Sathishkumar, V. E., & Cho, Y. (2020). A rule-based model for Seoul Bike sharing demand prediction using weather data. *European Journal of Remote Sensing, 53*(sup1), 166–183. https://doi.org/10.1080/22797254.2020.1725789
