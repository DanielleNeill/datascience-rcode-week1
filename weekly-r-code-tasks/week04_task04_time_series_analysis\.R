# ------------------------------------
# ------------------------------------
# Week 4 Task 4 - Time Series Analysis 
# ------------------------------------

# Load a dataset of monthly births in New York
births <- scan("http://robjhyndman.com/tsdldata/data/nybirths.dat") # scan() reads raw numeric values into a vector

# Convert to a Time Series Object
birthstimeseries <- ts(births, frequency =12, start = c(1946, 1))

# ----- Part 1: Exploratory Analysis -----
# Plot time series data 
plot.ts(birthstimeseries, main = "NY Births (raw)", ylab = "Births", xlab = "Year")

# Add a regression line to study overall trend (simple linear trend line)
abline(reg = lm(birthstimeseries ~ time(birthstimeseries)))

# ----- Part 2: Smoothing / Differencing -----
#install.packages("TTR") # only required once
library(TTR)

# Simple Moving Average (SMA) to smooth short-term noise and study the trend 
#birthstimeseries <- SMA(birthstimeseries, n=15) # overwrites original time series
births_sma <- SMA(birthstimeseries, n = 15) # smoothed series (does not overwrite raw) 
plot.ts(births_sma, main = "NY Births (15-month SMA)", ylab = "Smoothed births", xlab = "Year")

# First-order differencing to reduce/remove trend (focus on change between months)
births_diff <- diff(birthstimeseries) 
plot.ts(births_diff, main = "NY Births (1st difference)", ylab = "Change in births", xlab = "Year")

# Seasonal differencing for monthly seasonality (lag = 12)
births_seasonaldiff <- diff(birthstimeseries, lag = 12)
plot.ts(births_seasonaldiff, main = "NY Births (seasonal diff, lag=12)", ylab = "Seasonal change", xlab = "Year")

# ----- Part 3: Decomposition (Seasonal + Trend + Random) -----
# decompose() estimates components: seasonal, trend, and random (remainder)
births_timeseries_components <- decompose(birthstimeseries) 
plot(births_timeseries_components)

# Seasonally adjusted series (remove seasonal component)
births_seasonally_adjusted <- birthstimeseries - births_timeseries_components$seasonal
plot.ts(births_seasonally_adjusted,
        main = "NY Births (seasonally adjusted: raw - seasonal)",
        ylab = "Births (seasonally adjusted)", xlab = "Year")

# Noise filtered / denoised series (remove random component; leaves trend + seasonal)
births_denoised <- birthstimeseries - births_timeseries_components$random
plot.ts(births_denoised,
        main = "NY Births (denoised: raw - random)",
        ylab = "Births (trend + seasonal)", xlab = "Year")

# ----- Part 4: Autocorrelation (ACF) exploration -----
# Lag = 1 scatter + correlation (this month vs last month)
n <- length(birthstimeseries)# Instead of hardcoding 168 - series length could change
plot(birthstimeseries[2:n], birthstimeseries[1:(n-1)],
     main = "Lag-1 scatter: births[t] vs births[t-1]",
     xlab = "births[t]", ylab = "births[t-1]")
cor(birthstimeseries[2:n], birthstimeseries[1:(n-1)], use = "complete.obs")

# ---- ACF and PACF on the RAW series (often shows trend/seasonality strongly) ----
# Compute auto-correlation (ACF) and partial auto-correlation (PACF) for 1-24 lags
acf(birthstimeseries, lag.max = 24, main = "Auto-correlation (ACF) - raw series")
pacf(birthstimeseries, lag.max = 24, main = "Partial Auto-correlation (PACF) - raw series")

# ACF and PACF on the DIFFERENCED series (more appropriate for ARIMA modelling)
acf(births_diff, lag.max = 24, main = "Auto-correlation (ACF) - 1st-differenced series")
pacf(births_diff, lag.max = 24, main = "Partial Auto-correlation (PACF) - 1st-differenced series")

# ACF/PACF on SEASONALLY differenced series
acf(births_seasonaldiff, lag.max = 24, main = "Auto-correlation (ACF) - seasonally differenced, lag=12")
pacf(births_seasonaldiff, lag.max = 24, main = "Partial Auto-correlation (PACF) - seasonally differenced, lag=12")

# ----- Part 5: Stationarity tests (ADF) -----
#install.packages("tseries")  # only once
library(tseries)

# Augmented Dickey-Fuller test (for stationarity)
adf.test(birthstimeseries)
adf.test(births_diff) # check stationarity after differencing
adf.test(births_seasonaldiff) # check stationarity after seasonal differencing

# Differenced signal
plot.ts(diff(birthstimeseries), main = "NY Births (diff())", ylab = "Change", xlab = "Year")

# Multi plot
par(mfrow = c(1, 2))

acf(births_diff, main="ACF (Differenced)")
pacf(births_diff, main="PACF (Differenced)")

par(mfrow = c(1,1))

# ----- ARIMA Modelling -----
# -- Forecasting a Model--

# Install the forecast package
# install.packages("forecast")
library(forecast)

# -- 1. Fit the ARIMA model for birthseries data -- 
model <- auto.arima(birthstimeseries)
summary(model)

# Forecast
forecast_vals <- forecast(model, h=24)
plot(forecast_vals)

# Check residual diagnostics
checkresiduals(model)

# 2. -- AirPassengers ARIMA tutorial --
# Fit an ARIMA model to the full dataset
modelfit <- auto.arima(AirPassengers) # auto.arima() tries lots of ARIMA / seasonal ARIMA options and picks the “best” one (usually via AICc).

forecasts <- forecast(modelfit, h = 50) # Uses the fitted model to predict the next 50 months (h = horizon).
plot(forecasts) # Plots the forecast + prediction intervals.

# Evaluate the accuracy of the model
accuracy(forecasts) # Gives error metrics on the training data by default (how well it fits what it already saw).

# Evaluation: train/test split
# Make a training set (first 9 years)
AirPassengersTrain <- ts(AirPassengers[1:108], frequency = 12, start=c(1949,1))
# 108 months = 9 years × 12 months.
# Converts it back into a proper ts object with monthly frequency.

# Make a test set (last 3 years)
AirPassengersTest <- ts(AirPassengers[109:144], frequency = 12, start=c(1958,1))
# Remaining 36 months = 3 years. This is what we pretend we haven’t seen yet.

# Fit only on training data. Fit ARIMA using only the earlier years.
modelfit <- auto.arima(AirPassengersTrain)

# Forecast exactly the length of the test set - Predict 36 months ahead, because the test set is 36 months long.
forecasts <- forecast(modelfit, h = 36)

# Compare forecast vs actual test values
accuracy(forecasts, AirPassengersTest) # gives proper out-of-sample error metrics (more meaningful)

# Plot actual vs predicted #Red line = real values Blue line = predictions
plot( AirPassengersTest, col="red", ylab="values")

lines(forecasts$mean, col="blue")



