# Yellowstone Visitor Forecasting using Time Series Models in R

## Project Overview

This project analyzes and forecasts monthly visitor traffic to Yellowstone National Park using multiple time series forecasting techniques in R.

The project focuses on:

- Trend analysis
- Seasonal pattern detection
- Forecasting model comparison
- Time series residual diagnostics
- Regression with ARIMA errors

---

## Dataset

The dataset contains monthly Yellowstone National Park visitation data from:

- January 1986 to December 2016

Variables include:

- Monthly Visits
- Average Temperature
- Total Precipitation
- Total Snowfall
- Consumer Price Index (CPI)
- Unemployment Rate

---

## Methods Used

### Exploratory Time Series Analysis

- Log transformation
- Seasonal differencing
- ACF / PACF analysis
- Boxplots
- Trend visualization

### Deterministic Time Series Models

- Seasonal Dummy + Trend Model
- Cyclical Trend Model

### Exponential Smoothing Models

- Simple Exponential Smoothing (SES)
- Holt-Winters Exponential Smoothing

### Stochastic Time Series Models

- ARIMA(1,1,1)(0,1,1)[12]
- Regression with ARIMA residual correction
- AR(1) and AR(2) residual models

---

## Model Evaluation Metrics

Models were evaluated using:

- RMSE
- MAE
- MAPE

Both training and hold-out sample performance were compared.

---

## Key Findings

- Yellowstone visitation demonstrates strong yearly seasonality
- Summer months generate the highest visitor volume
- Holt-Winters significantly outperformed SES
- ARIMA models effectively captured temporal dependence
- External weather and economic variables improved forecasting accuracy

---

## Technologies Used

- R
- forecast package
- TSA package
- Metrics package

---

## Project Files

- `Project.R` → Main R code
- `project_report.pdf` → Final project report
- `yellow_stone.csv` → Dataset

---

## Future Improvements

Potential future enhancements:

- SARIMA forecasting
- Prophet forecasting
- Machine learning forecasting methods
- Interactive dashboard visualization

---

## Author

Po An Tao  
MS in Business Analytics  
George Washington University