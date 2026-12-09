
# =====================================================================
# Q1: Terminal passenger forecast, 2026-2030
# Port Authority Bus Terminal | BANL 6430-01 | Group 3 | Ash Rai
#
# Tool: R | Technique: time series forecasting (ETS, ARIMA, Gompertz)
# Input:  PABT_Final_Dataset.xlsx, tab Terminal_Week (put it in the
#         same folder as this script, or change DATA_FILE below)
# Packages: readxl, dplyr, forecast, ggplot2, MASS, scales
# Output: forecast_2026_2030.csv       weekly forecast 2025-2030
#         holdout_2025_predictions.csv each model's 2025 predictions
#         model_comparison_2025.csv    MAPE / RMSE on the 2025 test
#         yearly_summary_2026_2030.csv yearly averages and planning range
#         fig1_holdout_2025.png, fig2_forecast_2026_2030.png
# =====================================================================

suppressPackageStartupMessages({
  library(readxl)    # read the Excel workbook
  library(dplyr)     # data handling
  library(forecast)  # ets(), auto.arima(), forecast(), accuracy()
  library(ggplot2)   # charts
})

DATA_FILE <- "PABT_Final_Dataset.xlsx"
set.seed(42)

# ---------------------------------------------------------------------
# 1. Load the weekly terminal series
# ---------------------------------------------------------------------
tw <- read_excel(DATA_FILE, sheet = "Terminal_Week") %>%
  mutate(week_start = as.Date(week_start)) %>%
  arrange(week_start) %>%
  select(week_start, passengers = total_passengers_model,
         holiday_week, congestion_pricing, model_passengers_estimated_flag)

# total_passengers_model = average weekday passengers for the whole
# terminal, with the 7 weeks that had no source report filled in, so the
# weekly series has no gaps (244 Mondays, 30 Nov 2020 - 28 Jul 2025).
stopifnot(nrow(tw) == 244, !anyNA(tw$passengers),
          all(diff(tw$week_start) == 7))

# ---------------------------------------------------------------------
# 2. Federal holiday flag for any week (needed for future weeks)
#    Same rule as the dataset: 1 if a federal holiday (observed date)
#    falls Monday-Friday in that week.
# ---------------------------------------------------------------------
nth_weekday <- function(year, month, wday, n) {   # wday: 1 = Monday
  d <- seq(as.Date(sprintf("%d-%02d-01", year, month)), by = "day", length.out = 31)
  d <- d[as.integer(format(d, "%m")) == month & as.integer(format(d, "%u")) == wday]
  if (n > 0) d[n] else tail(d, 1)
}
observed <- function(d) {                          # Sat -> Fri, Sun -> Mon
  w <- as.integer(format(d, "%u"))
  d - (w == 6) + (w == 7)
}
federal_holidays <- function(years) {
  do.call(c, lapply(years, function(y) c(
    observed(as.Date(sprintf("%d-01-01", y))),     # New Year's Day
    nth_weekday(y, 1, 1, 3),                       # MLK Day
    nth_weekday(y, 2, 1, 3),                       # Presidents Day
    nth_weekday(y, 5, 1, -1),                      # Memorial Day
    observed(as.Date(sprintf("%d-06-19", y))),     # Juneteenth
    observed(as.Date(sprintf("%d-07-04", y))),     # Independence Day
    nth_weekday(y, 9, 1, 1),                       # Labor Day
    nth_weekday(y, 10, 1, 2),                      # Columbus Day
    observed(as.Date(sprintf("%d-11-11", y))),     # Veterans Day
    nth_weekday(y, 11, 4, 4),                      # Thanksgiving
    observed(as.Date(sprintf("%d-12-25", y)))      # Christmas
  )))
}
holiday_flag <- function(mondays) {
  hol <- federal_holidays(2020:2031)
  sapply(mondays, function(m) as.integer(any(hol >= m & hol <= m + 4)))
}

# Check the function reproduces the dataset's own flag
flag_match <- mean(holiday_flag(tw$week_start) == tw$holiday_week)
cat(sprintf("Holiday flag agreement with dataset: %.1f%%\n", 100 * flag_match))

# ---------------------------------------------------------------------
# 3. Train / test split
#    Train: weeks before 1 Jan 2025 | Test: the 30 weeks of 2025
# ---------------------------------------------------------------------
train <- tw %>% filter(week_start <  as.Date("2025-01-01"))
test  <- tw %>% filter(week_start >= as.Date("2025-01-01"))
h_test <- nrow(test)
cat(sprintf("Train: %d weeks (%s to %s) | Test: %d weeks (%s to %s)\n",
            nrow(train), min(train$week_start), max(train$week_start),
            h_test, min(test$week_start), max(test$week_start)))

# Weekly series. No seasonal period is set on purpose: this is a trend
# forecast only. The week/month pattern is handled separately with
# seasonal indices (Q4), so it is not counted twice.
y_train <- ts(train$passengers)
y_all   <- ts(tw$passengers)

# congestion_pricing is 0 in every training week (tolling began
# 5 Jan 2025), so no model trained before 2025 can estimate its effect.
# It is therefore left out of the models.
stopifnot(all(train$congestion_pricing == 0))

# ---------------------------------------------------------------------
# 4. Candidate models, fitted on the training weeks only
# ---------------------------------------------------------------------
tw$t    <- seq_len(nrow(tw)) - 1          # week counter, 0 = 30 Nov 2020
train$t <- tw$t[tw$week_start <  as.Date("2025-01-01")]
test$t  <- tw$t[tw$week_start >= as.Date("2025-01-01")]

# Model 1 - ETS with a damped trend: the trend flattens over time.
fit_ets <- ets(y_train, model = "ZZN", damped = TRUE)
fc_ets  <- forecast(fit_ets, h = h_test, level = c(80, 95))

# Model 2 - ARIMA with the holiday flag as an external regressor
# (regression with ARIMA errors). auto.arima picks the orders by AICc.
x_train <- matrix(train$holiday_week, dimnames = list(NULL, "holiday_week"))
x_test  <- matrix(test$holiday_week,  dimnames = list(NULL, "holiday_week"))
fit_arima <- auto.arima(y_train, xreg = x_train, stepwise = FALSE,
                        approximation = FALSE)
fc_arima  <- forecast(fit_arima, xreg = x_test, level = c(80, 95))

# Model 3 - Gompertz growth curve + holiday effect (nonlinear least
# squares). Passengers = K * exp(-B * exp(-r * t)) + b * holiday_week
#   K = the level ridership is approaching (the ceiling)
#   B, r = how far below the ceiling it started and how fast it closes
#   b = passengers lost in a week with a federal holiday
# The S-shaped curve rises fast and then flattens, which is the shape of
# a recovery that is slowing down.
gompertz <- passengers ~ K * exp(-B * exp(-r * t)) + b * holiday_week
fit_gomp <- nls(gompertz, data = train,
                start = list(K = 110000, B = 2, r = 0.02, b = -1500))

# Prediction intervals for the growth curve: simulate 5,000 futures that
# combine (a) uncertainty in K, B, r, b and (b) week-to-week noise, using
# an AR model of the curve's residuals (residuals are autocorrelated).
gomp_simulate <- function(fit, data, new_t, new_hol, n_sim = 5000) {
  res_model <- auto.arima(residuals(fit), d = 0, allowmean = FALSE)
  draws <- MASS::mvrnorm(n_sim, coef(fit), vcov(fit))
  sims <- sapply(seq_len(n_sim), function(i) {
    p <- draws[i, ]
    p["K"] * exp(-p["B"] * exp(-p["r"] * new_t)) + p["b"] * new_hol +
      as.numeric(simulate(res_model, nsim = length(new_t), future = TRUE))
  })
  list(mean = as.numeric(predict(fit, data.frame(t = new_t, holiday_week = new_hol))),
       lo80 = apply(sims, 1, quantile, 0.10), hi80 = apply(sims, 1, quantile, 0.90),
       lo95 = apply(sims, 1, quantile, 0.025), hi95 = apply(sims, 1, quantile, 0.975))
}
fc_gomp <- gomp_simulate(fit_gomp, train, test$t, test$holiday_week)

# Benchmark - naive: every future week = the last training week.
fc_naive <- naive(y_train, h = h_test)

# ---------------------------------------------------------------------
# 5. Score each model on 2025, and check where each one ends up in 2030
# ---------------------------------------------------------------------
future_weeks <- seq(max(tw$week_start) + 7, as.Date("2030-12-30"), by = "week")
h_future <- length(future_weeks)
t_future <- max(tw$t) + seq_len(h_future)
hol_future <- holiday_flag(future_weeks)
in_2030 <- format(future_weeks, "%Y") == "2030"

# Refit each model on all 244 weeks with the same specification
refit_ets   <- ets(y_all, model = paste0(fit_ets$components[1], fit_ets$components[2],
                                         fit_ets$components[3]), damped = TRUE)
refit_arima <- Arima(y_all, order = arimaorder(fit_arima)[1:3],
                     include.drift = "drift" %in% names(coef(fit_arima)),
                     xreg = matrix(tw$holiday_week, dimnames = list(NULL, "holiday_week")))
refit_gomp  <- nls(gompertz, data = tw, start = coef(fit_gomp))
avg_2030 <- c(
  "ETS damped"      = mean(forecast(refit_ets, h = h_future)$mean[in_2030]),
  "ARIMA + holiday" = mean(forecast(refit_arima, xreg = matrix(hol_future,
                                                               dimnames = list(NULL, "holiday_week")))$mean[in_2030]),
  "Gompertz growth curve" = mean(predict(refit_gomp, data.frame(t = t_future,
                                                                holiday_week = hol_future))[in_2030]),
  "Naive benchmark" = tail(tw$passengers, 1))

score <- function(pred, lo95, hi95, name, spec) {
  e <- test$passengers - as.numeric(pred)
  data.frame(model = name, specification = spec,
             MAPE_pct = round(100 * mean(abs(e) / test$passengers), 2),
             RMSE     = round(sqrt(mean(e^2))),
             MAE      = round(mean(abs(e))),
             bias     = round(mean(-e)),                 # + = over-forecast
             coverage95_pct = if (is.null(lo95)) NA else
               round(100 * mean(test$passengers >= lo95 & test$passengers <= hi95), 1),
             avg_2030 = round(avg_2030[[name]]),
             pct_of_2019_in_2030 = round(100 * avg_2030[[name]] / 125500, 1))
}
comparison <- bind_rows(
  score(fc_ets$mean, fc_ets$lower[, "95%"], fc_ets$upper[, "95%"], "ETS damped",
        paste0("ETS(", fit_ets$components[1], ",", fit_ets$components[2], "d,",
               fit_ets$components[3], ")")),
  score(fc_arima$mean, fc_arima$lower[, "95%"], fc_arima$upper[, "95%"], "ARIMA + holiday",
        gsub("Regression with ", "", as.character(fit_arima))),
  score(fc_gomp$mean, fc_gomp$lo95, fc_gomp$hi95, "Gompertz growth curve",
        "K*exp(-B*exp(-r*t)) + b*holiday_week"),
  score(fc_naive$mean, NULL, NULL, "Naive benchmark", "last training week carried forward")
) %>% arrange(MAPE_pct)
print(comparison, row.names = FALSE)
write.csv(comparison, "model_comparison_2025.csv", row.names = FALSE)

holdout <- data.frame(
  week_start    = test$week_start,
  actual        = test$passengers,
  gompertz      = round(fc_gomp$mean),
  arima_holiday = round(as.numeric(fc_arima$mean)),
  ets_damped    = round(as.numeric(fc_ets$mean)),
  naive         = round(as.numeric(fc_naive$mean)))
write.csv(holdout, "holdout_2025_predictions.csv", row.names = FALSE)

# ---------------------------------------------------------------------
# 6. Final model and the 2026-2030 forecast
#    Selection rule: the most accurate model on 2025 whose long-run path
#    is consistent with the data. ARIMA + holiday has the lowest 2025
#    error, but its drift term adds ~15,000 passengers every year with no
#    end, reaching ~141% of the 2019 level by 2030, while observed growth
#    fell from +51.5% (2022) to +3.8% (2025). The Gompertz curve is the
#    next most accurate and levels off, so it is used for 2026-2030.
# ---------------------------------------------------------------------
best <- "Gompertz growth curve"
fit_final <- refit_gomp
print(summary(fit_final))
fc_final <- gomp_simulate(fit_final, tw, t_future, hol_future)
# Trend without the holiday effect, for the seasonal analysis (Q4)
# (its week-of-year indices already contain the holiday dips).
trend_only <- as.numeric(predict(fit_final, data.frame(t = t_future, holiday_week = 0)))

forecast_out <- data.frame(
  week_start   = future_weeks,
  year         = as.integer(format(future_weeks, "%Y")),
  month        = as.integer(format(future_weeks, "%m")),
  iso_week     = as.integer(format(future_weeks, "%V")),
  holiday_week = hol_future,
  trend_no_holiday = round(trend_only),
  forecast     = round(fc_final$mean),
  low_80       = round(fc_final$lo80),
  high_80      = round(fc_final$hi80),
  low_95       = round(fc_final$lo95),
  high_95      = round(fc_final$hi95),
  model        = best)
# Aug-Dec 2025 weeks are kept so the series joins the actual data.
write.csv(forecast_out, "forecast_2026_2030.csv", row.names = FALSE)

yearly <- forecast_out %>% filter(year >= 2026) %>% group_by(year) %>%
  summarise(weeks = n(),
            avg_weekday_passengers = round(mean(forecast)),
            pct_of_2019 = round(100 * mean(forecast) / 125500, 1),
            low_95  = round(mean(low_95)),
            high_95 = round(mean(high_95)), .groups = "drop")
print(as.data.frame(yearly))
write.csv(yearly, "yearly_summary_2026_2030.csv", row.names = FALSE)

# ---------------------------------------------------------------------
# 7. Charts
# ---------------------------------------------------------------------
p1 <- ggplot() +
  geom_line(data = train %>% filter(week_start >= as.Date("2023-01-01")),
            aes(week_start, passengers), colour = "grey45") +
  geom_line(data = holdout, aes(week_start, actual, colour = "Actual 2025"), linewidth = 0.9) +
  geom_line(data = holdout, aes(week_start, gompertz, colour = "Gompertz"), linewidth = 0.9) +
  geom_line(data = holdout, aes(week_start, ets_damped, colour = "ETS damped"), linewidth = 0.8) +
  geom_line(data = holdout, aes(week_start, arima_holiday, colour = "ARIMA + holiday"), linewidth = 0.8) +
  geom_line(data = holdout, aes(week_start, naive, colour = "Naive"), linetype = "dashed") +
  scale_colour_manual(values = c("Actual 2025" = "black", "Gompertz" = "#1f5fbf", "ETS damped" = "#13806b",
                                 "ARIMA + holiday" = "#b4531a", "Naive" = "grey60")) +
  scale_y_continuous(labels = scales::comma) +
  labs(title = "2025 test: each model's prediction vs actual weekday passengers",
       subtitle = "Models trained on Nov 2020 - Dec 2024 only; grey = training data shown from 2023",
       x = NULL, y = "Average weekday passengers", colour = NULL) +
  theme_minimal(base_size = 12) + theme(legend.position = "bottom")
ggsave("fig1_holdout_2025.png", p1, width = 9, height = 5, dpi = 200, bg = "white")

p2 <- ggplot() +
  geom_ribbon(data = forecast_out, aes(week_start, ymin = low_95, ymax = high_95),
              fill = "#1f5fbf", alpha = 0.12) +
  geom_ribbon(data = forecast_out, aes(week_start, ymin = low_80, ymax = high_80),
              fill = "#1f5fbf", alpha = 0.22) +
  geom_line(data = tw, aes(week_start, passengers), colour = "grey30") +
  geom_line(data = forecast_out, aes(week_start, forecast), colour = "#1f5fbf", linewidth = 0.9) +
  geom_hline(yintercept = 125500, linetype = "dashed", colour = "#c42b2b") +
  annotate("text", x = as.Date("2021-01-01"), y = 125500, vjust = -0.5, hjust = 0,
           label = "Fall 2019 level: 125,500", colour = "#c42b2b", size = 3.5) +
  scale_y_continuous(labels = scales::comma, limits = c(0, NA)) +
  labs(title = "Weekday passengers: actual to Jul 2025, Gompertz forecast to Dec 2030",
       subtitle = "Shaded: 80% and 95% prediction intervals. Trend only; seasonal peaks are not included.",
       x = NULL, y = "Average weekday passengers") +
  theme_minimal(base_size = 12)
ggsave("fig2_forecast_2026_2030.png", p2, width = 9, height = 5, dpi = 200, bg = "white")

cat("Done.\n")