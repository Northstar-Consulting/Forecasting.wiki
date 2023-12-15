Forecasting Crypto currencies

# ARIMA  Prophet  Bayesian

<strong>Arima</strong> stands for <b>AutoRegressing Moving Average</b> and it assumes a <b>causative link between the past and the future</b>. In other words, the forecasted value at time t+1 is inherently connected to past occurrences. 

Prophet, on the other hand, emerges as a distinct facet of the Generalized Additive Model. While ARIMA endeavours to formulate future values based on past values, Prophet takes a different approach by identifying "change points." Conceptualize Prophet as a method of curve-fitting in the forecasting landscape. How about Bayesian statistics? In the past years we have seen a surge in time series analysis. What we may need to consider when using Bayesian methods though is the type and the complexity of the data. We have therefore started to look into each of these methods. For each we have experimented the interpretability of the results and the possibility to give a 6-month forecast based on historical data as well as other types of data. 

But let's start by introducing the first experiment: we analysed FLUX data from 2018 to 2023 (data that is freely available on Yahoo finance or Kaggle).

<h2> Why we chose ARIMA</h2>

    <h3>Suitability for Stationary Data</h3> ARIMA is effective when dealing with <b>stationary time series data</b>, where statistical properties like mean and variance remain constant over time. After having looked at the FLUX crypto currency, we noticed a certain stability; we could have chosen a different and more fluctuating crypto but this was the currency we were requested to look into!

    <h3>Handling Seasonality</3> ARIMA can be adapted to handle seasonality in the data, which is crucial for capturing periodic trends that might be present in cryptocurrency markets. In our case, we tried to enter multiple 'seasonal' facts using the Federal Reserve Board but other data can be used such as national holidays, specific days (such as Black Friday in sales or Summer and/or Winter for hospitality). It is important to understand, from the data, what "seasonality" means. 

    <h3>Interpretability</h3> ARIMA provides interpretable components (autoregressive, integrated, moving average) that can offer insights into the underlying patterns in the data.

<h2>The three main parameters</h2>


    <b>p</b>: The number of autoregressive terms, which represents the number of past values of the series that are used to predict the current value.
    <b>d</b>: The degree of differencing, which represents the number of times that the series is differenced to make it stationary.
   <b> q</b>: The number of moving average terms, which represents the number of past forecast errors that are used to predict the current forecast error.

<h2>Prophet</h2>
Let's now delve into another algorithm very much used in forecasting. <b>Prophet</b>  was developed by <b>Facebook</b> for forecasting <b>time series data</b>. It is based on the idea of a general <b>additive model</b>, which allows for the <b>decomposition of the time series into trend, seasonality, and noise components</b>. Unlike with the ARIMA model, Prophet automatically detects the seasonality of the data and can also handle changes in trend over time. Prophet therefore identifies in the data the potential seasonalities. Which is great. 

Bayesian Time Series Analysis:

    Flexibility: Bayesian methods offer flexibility and can handle a wide range of data structures and model assumptions. If your cryptocurrency data exhibits complex and non-linear patterns, Bayesian methods might be more suitable.

    Incorporating Uncertainty: Bayesian models naturally incorporate uncertainty into predictions, providing a probabilistic perspective. This can be valuable in situations where understanding the uncertainty of predictions is crucial.

    Expertise Required: Implementing Bayesian models effectively may require a deeper understanding of Bayesian statistics and computational methods.

**Let's now delve into the RCode for ARIMA step by step**

# Install and load necessary packages
# Install and load necessary packages
install.packages(c("forecast", "tseries"))
library(forecast)
library(tseries)

# Load your cryptocurrency dataset (replace 'your_data.csv' with your actual data file)
data <- read.csv("your_data.csv")

# Ensure that the date column is in the correct format
data$Date <- as.Date(data$Date)

# Check for missing values
sum(is.na(data))

# If there are missing values, you may choose to remove them or impute them

# Check data types
str(data)

# Convert numeric columns to numeric (if needed)
numeric_cols <- c("Open", "High", "Low", "Close", "Adj Close", "Volume")
data[numeric_cols] <- lapply(data[numeric_cols], as.numeric)

# Check for stationarity using Augmented Dickey-Fuller test
adf_test_close <- adf.test(data$Close)
print(adf_test_close)

# If the data is not stationary, perform differencing to make it stationary
if (adf_test_close$p.value > 0.05) {
  diff_data_close <- diff(data$Close)
  adf_test_diff_close <- adf.test(diff_data_close)
  print(adf_test_diff_close)
  
  # Update the data with differenced series
  data$Close <- c(NA, diff_data_close)
}

# Fit ARIMA model
arima_model_close <- auto.arima(data$Close)

# Print the model summary
summary(arima_model_close)

# Forecast future prices, considering Easter seasonality
num_periods <- 6  # Forecast for the first 6 months of 2024
ts_data <- ts(data$Close, start = start(data$Date), frequency = 1) #Create a time series object
easter_dates <- data$Date >= as.Date("2024-03-29") & data$Date <= as.Date("2024-04-04")

# Create a dummy variable for Easter seasonality
data$Easter <- ifelse(easter_dates, 1, 0)

# Combine ARIMA with Easter seasonality in your model
arima_model_easter <- auto.arima(data$Close ~ data$Easter)

# Print the model summary
summary(arima_model_easter)

# Forecast future prices with Easter seasonality
forecast_values_easter <- forecast(arima_model_easter, h = num_periods)

# Print the forecast values
print(forecast_values_easter)

library(tseries)

# Load your cryptocurrency dataset (replace 'your_data.csv' with your actual data file)
data <- read.csv("your_data.csv")

# Ensure that the date column is in the correct format
data$Date <- as.Date(data$Date)

# Check for missing values
sum(is.na(data))

# If there are missing values, you may choose to remove them or impute them

# Check data types
str(data)

# Convert numeric columns to numeric (if needed)
numeric_cols <- c("Open", "High", "Low", "Close", "Adj Close", "Volume")
data[numeric_cols] <- lapply(data[numeric_cols], as.numeric)

# Check for stationarity using Augmented Dickey-Fuller test
adf_test_close <- adf.test(data$Close)
print(adf_test_close)

# If the data is not stationary, perform differencing to make it stationary
if (adf_test_close$p.value > 0.05) {
  diff_data_close <- diff(data$Close)
  adf_test_diff_close <- adf.test(diff_data_close)
  print(adf_test_diff_close)
  
  # Update the data with differenced series
  data$Close <- c(NA, diff_data_close)
}

# Fit ARIMA model
arima_model_close <- auto.arima(data$Close)

# Print the model summary
summary(arima_model_close)

# Create a time series object
ts_data <- ts(data$Close, start = start(data$Date), frequency = 1)

# Fit ARIMA model without Easter
arima_model_no_easter <- auto.arima(ts_data)

# Print the model summary
summary(arima_model_no_easter)

# Forecast future prices without Easter
num_periods <- 6  # Forecast for the first 6 months of 2024
forecast_values_no_easter <- forecast(arima_model_no_easter, h = num_periods)

# Print the forecast values
print(forecast_values_no_easter)

# Assuming 'forecast_values_no_easter' contains your forecast results
library(forecast)

# Plot the forecast
plot(forecast_values_no_easter, main = "ARIMA Forecast without Easter",
     xlab = "Time", ylab = "Close Price", ylim = c(-0.1, 0.1))

# Add the observed data to the plot
lines(ts_data, col = "blue", lwd = 2)

# Add legend
legend("topright", legend = c("Forecast", "Observed"),
       col = c("black", "blue"), lty = c(1, 1), lwd = c(1, 2))

# Add shaded areas for prediction intervals
shade_color <- rgb(0.8, 0.8, 0.8, alpha = 0.5)
polygon(c(time(forecast_values_no_easter), rev(time(forecast_values_no_easter))),
        c(forecast_values_no_easter$Lo.80, rev(forecast_values_no_easter$Hi.80)),
        col = shade_color, border = NA)
polygon(c(time(forecast_values_no_easter), rev(time(forecast_values_no_easter))),
        c(forecast_values_no_easter$Lo.95, rev(forecast_values_no_easter$Hi.95)),
        col = shade_color, border = NA)

# Show the plot`

