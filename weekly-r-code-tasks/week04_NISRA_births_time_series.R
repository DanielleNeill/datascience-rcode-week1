# -----------------------------------
# Week 4 - Time Series (NISRA Births)
# Exploring the number of live births to Northern Ireland residents,
# occurring monthly from 2006 to 2026.
# -----------------------------------

# -- Install packages (only run once) --
# install.packages("readxl")   
# install.packages("tidyverse") 
library(readxl) # read Excel files
library(tidyverse) # data wrangling + plotting (dplyr, tidyr, stringr)

# Load the sheet 
file_path <- "weekly-r-code-tasks/datasets/NISRABirths.xlsx"
excel_sheets(file_path) # check sheet names

# Extract persons table data and store in a data frame 
ni_births_raw <- read_excel(
  file_path, 
  sheet = "Births_Month of Birth",
  na = "-", # Any "-" in the sheet becomes NA
  range = "A4:U16") # only reads data from rows 4 to 16 and columns A to U

# Remove [Note] from colname
colnames(ni_births_raw) <- stringr::str_remove(colnames(ni_births_raw), "\\s*\\[.*\\]")

# Check column names & determine number of columns and rows
names(ni_births_raw)
nrow(ni_births_raw)
ncol(ni_births_raw)
str(ni_births_raw)
sum(is.na(ni_births_raw))

# ----- Part 1: Exploratory Analysis -----

# Convert to vector
births_vector <- as.numeric(unlist(ni_births_raw[ , -1]))

# Remove NA values (remove last month only)
births_vector <- births_vector[!is.na(births_vector)]

# Convert birth data to a Time Series Object
ni_births_ts <- ts(births_vector,
                frequency = 12,
                start = c(2006, 1))

# Sanity checks
length(ni_births_ts)
start(ni_births_ts)
end(ni_births_ts)
frequency(ni_births_ts)

# Plot time series data 
plot(ni_births_ts,
     main = "Monthly Live Births in Northern Ireland (2006–2025)", 
     ylab = "Number of Births", 
     xlab = "Birth Year",
     xaxt = "n",
     yaxt = "n")

axis(1,
     at = seq(2006, 2025, by = 2),
     labels = seq(2006, 2025, by = 2),
     las = 2, # vertical labels
     cex.axis = 0.75)  

axis(2, at = seq(1400, 2300, by = 100),
     las = 1,
     cex.axis = 0.75) # match x-axis size

# Add a regression line to study overall trend (simple linear trend line)
abline(reg = lm(ni_births_ts ~ time(ni_births_ts)))

# ----- Part 2: Smoothing -----
library(TTR)

# Simple Moving Average (SMA) to smooth short-term noise and study the trend
births_sma <- SMA(ni_births_ts, n = 15) # smoothed series (does not overwrite raw) 
plot.ts(births_sma, main = "NI Births (15-month SMA)", ylab = "Smoothed births", xlab = "Year")

# Sanity checks
sum(is.na(ni_births_ts)) # should be 0
sum(is.na(births_sma))  # 14 (because n=15)
head(births_sma, 20)  # see initial NA run

# ----- Part 3: Differencing -----

# First-order difference (removes trend)
births_diff1 <- diff(ni_births_ts, lag = 1)

plot(births_diff1,
     main = "1st Difference of NI Births",
     ylab = "Monthly Change in Births",
     xlab = "Year")

abline(h = 0, col = "red", lty = 2)

# Seasonal differencing for monthly seasonality 
births_seasonaldiff <- diff(ni_births_ts, lag = 12)

plot.ts(births_seasonaldiff, 
        main = "Seasonal difference of NI Births (lag=12)", 
        ylab = "Seasonal Change in Births", 
        xlab = "Year")

# Combined Differencing
births_diff_both <- diff(diff(ni_births_ts, lag = 12), lag = 1)

plot(births_diff_both,
     main = "Trend + Seasonal Differenced NI Births",
     ylab = "Differenced Births",
     xlab = "Year")

abline(h = 0, col = "red", lty = 2)

acf(births_diff_both)
pacf(births_diff_both)

# ----- Part 4: Decomposition -----
ni_components <- decompose(ni_births_ts)
plot(ni_components)

# Seasonally adjusted series (remove seasonal pattern but keeps trend)
ni_births_seasonally_adjusted <- ni_births_ts - ni_components$seasonal

plot.ts(ni_births_seasonally_adjusted,
        main = "NI Births (Seasonally Adjusted)",
        ylab = "Births (seasonally adjusted)",
        xlab = "Year")

# Denoised (Remove Random Component / short term noise) 
ni_births_denoised <- ni_births_ts - ni_components$random

plot.ts(ni_births_denoised,
        main = "NI Births (Trend + Seasonal)",
        ylab = "Births",
        xlab = "Year")

# ----- Part 5: Autocorrelation (ACF) exploration -----
# Lag-1 Scatter - reinforces what ACF shows (if correlation is high → strong autocorrelation)
n <- length(ni_births_ts)

plot(ni_births_ts[2:n], ni_births_ts[1:(n-1)],
     main = "Lag-1 Scatter: births[t] vs births[t-1]",
     xlab = "births[t]",
     ylab = "births[t-1]")

cor(ni_births_ts[2:n],
    ni_births_ts[1:(n-1)],
    use = "complete.obs")

# ADF Stationarity Test
library(tseries)
# Augmented Dickey-Fuller test 
adf.test(ni_births_ts)
adf.test(births_diff1)
adf.test(births_diff_both)

# ----------------
# ARIMA Modelling
# ----------------
library(forecast)

fit <- auto.arima(ni_births_ts)

summary(fit)
checkresiduals(fit)

# Compare with manual
fit_manual <- Arima(ni_births_ts,
                    order = c(0,1,1),
                    seasonal = c(0,1,1))

summary(fit_manual)
checkresiduals(fit_manual)

fc <- forecast(fit, h = 24)
plot(fc, main = "Forecast of NI Births (Next 24 Months)")

fit_full <- auto.arima(ni_births_ts,
                       seasonal = TRUE,
                       stepwise = FALSE,
                       approximation = FALSE)

summary(fit_full)
checkresiduals(fit_full)

# Add seasonal AR(1) to handle shock-based seasonal effects
# and persistent seasonal structure
fit_seasonal_ar <- Arima(ni_births_ts,
                         order = c(0,1,1),
                         seasonal = c(1,1,1))

summary(fit_seasonal_ar)
checkresiduals(fit_seasonal_ar)
