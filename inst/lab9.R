library(forecast)
library(tseries)
data("AirPassengers")
ts_data <- AirPassengers
print(summary(ts_data))

plot(ts_data, xlab = "Time", ylab = "Passengers", col = "blue", lwd = 2, main = "AirPassengers Time Series")
acf(ts_data, main = "ACF of AirPassengers")
pacf(ts_data, main = "PACF of AirPassengers")

decomposition <- decompose(ts_data)
plot(decomposition)

adf_result <- adf.test(ts_data)
print(adf_result)

h <- 12
train_data <- head(ts_data, length(ts_data) - h)
test_data <- tail(ts_data, h)

model <- auto.arima(train_data, stepwise = FALSE, approximation = FALSE)
print(summary(model))

test_forecast <- forecast(model, h = h)
print(accuracy(test_forecast, test_data))

plot(test_forecast, main = "ARIMA Forecast vs Actual (Test Period)")
lines(test_data, col = "red", lwd = 2)

final_model <- auto.arima(ts_data, stepwise = FALSE, approximation = FALSE)
print(summary(final_model))

future_forecast <- forecast(final_model, h = 12)
print(future_forecast)

plot(future_forecast, main = "AirPassengers ARIMA Forecast (Next 12 Months)")
