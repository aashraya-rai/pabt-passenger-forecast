# Port Authority Bus Terminal: Passenger Forecast to 2030

**Group project, BANL 6430 Database Management, Fall 2026**

**My role:** team lead and Q1, forecasting terminal passengers to 2030 (R + Power BI)

## The question
The Port Authority Bus Terminal (PABT) in Manhattan is being rebuilt at a cost of about $10 billion.
To plan its size, management needs to know: **how many passengers will use the terminal by 2030?**

## Data
- Weekly average weekday passengers at PABT, Nov 2020 – Jul 2025 (244 weeks)
- Source: Port Authority of NY & NJ public ridership reports
- File: `PABT_Final_Dataset.xlsx` (tab `Terminal_Week`)

## Approach (R)
1. Trained four models on 2020–2024 and tested them on the 30 weeks of 2025:

| Model | 2025 error (MAPE) | 2030 forecast |
|---|---|---|
| ARIMA + holiday | 2.8% | 177,345 (141% of 2019): not realistic |
| **Gompertz growth curve** | **3.6%** | **104,529 (83% of 2019): chosen** |
| ETS (damped) | 6.2% | 104,413 |
| Naive benchmark | 6.6% | 101,824 |

![2025 model test](fig1_holdout_2025.png)

2. **Why not the most accurate model?** ARIMA scored best on 2025 but keeps growing forever,
   while real growth was slowing (+51.5% in 2022, down to +3.8% in 2025).
   The Gompertz curve fits that slowdown: fast recovery that levels off.
3. Added a federal-holiday effect (about −2,200 passengers in holiday weeks) and
   80% / 95% prediction intervals through simulation.

## Result
- About **104,500 weekday passengers per day by 2030**, which is **83% of the 2019 level** (125,500)
- Ridership is leveling off near about 105,000, so a full return to pre-pandemic levels is unlikely without new factors
- 29 of the 30 test weeks in 2025 fell inside the 95% range

![Forecast](fig2_forecast_2026_2030.png)

## Power BI dashboard (Q1 page)
I built the Q1 page of our team's Power BI dashboard to present the forecast to management:
- **KPI cards:** 2026 forecast (102,689), 2030 forecast (104,529) and 2030 vs 2019 (83%)
- **Model comparison table:** each model's 2025 error, 2030 forecast and why it was chosen or not
- **Line chart:** weekly passengers, actual to 2025 and forecast to 2030 with the 95% range
- **Bar chart:** average weekday passengers by year, actual (2021–2025) vs forecast (2026–2030)

![Power BI – Q1 page](dashboard_q1.PNG)

## How to run
1. Put `q1_forecast.R` and `PABT_Final_Dataset.xlsx` in the same folder
2. In R: `install.packages(c("readxl","dplyr","forecast","ggplot2","MASS","scales"))`
3. Run `q1_forecast.R`. It saves the forecast CSVs and charts in that folder
4. To explore the dashboard, open `Dashboard.pbix` in Power BI Desktop

## Files
| File | What it is |
|---|---|
| `q1_forecast.R` | My Q1 forecasting code |
| `PABT_Final_Dataset.xlsx` | Input data |
| `Dashboard.pbix` | My Q1 Power BI page (open in Power BI Desktop) |
| `Final_Report.pdf` | Full group report (all five questions) |
| `fig1_holdout_2025.png` | 2025 model test chart |
| `fig2_forecast_2026_2030.png` | Forecast chart |
| `dashboard_q1.PNG` | Screenshot of my Q1 Power BI page |

## Team
Ash Rai (lead, Q1 forecast and Q1 dashboard page) · Barsha (Q2) · Mcleod (Q3) · Hannah (Q4 and Power BI dashboard) · Chiratidzo (Q5)

**Tools:** R (forecast, ggplot2) · Power BI · Excel
