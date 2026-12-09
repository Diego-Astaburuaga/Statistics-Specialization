# Load required libraries
require(graphics)
library(forecast)

# Set a seed for reproducibility
set.seed(123)

# Close all generated plots
while (dev.cur() > 1) {
  dev.off()
}

# Load the RData file from the specific location
load("~/OneDrive/University/VIII Semestre/Series de tiempo I/Tareas-Series-de-Tiempo/Tarea 1/datos_problema_6.RData")

# Set the plotting layout to 2 rows and 1 column
par(mfrow = c(2, 1))

# Plot the Time Series
plot(ss, main = "Time Series", xlab = "Time", ylab = "Value")

n <- length(ss)
serie_tiempo <- ss

# Create a time vector
tiempo <- 1:n

# Fit a linear model to the time series
modelo_lineal <- lm(serie_tiempo ~ tiempo)

# Summary of the model
summary(modelo_lineal)

# Plot the time series with the fitted linear trend
plot(tiempo, serie_tiempo, type = "l", main = "Time Series with Linear Trend", xlab = "Time", ylab = "Value")
abline(modelo_lineal, col = "red")

# Remove the trend by subtracting the linear model prediction
serie_sin_tendencia <- modelo_lineal$residuals

# Plot the detrended time series
plot(tiempo, serie_sin_tendencia, type = "l", main = "Detrended Time Series", xlab = "Time", ylab = "Value")

# Create a scatter plot of R_t vs. R_{t-1}
plot(serie_sin_tendencia[-1], serie_sin_tendencia[-n], 
     xlab = "R_{t-1}", ylab = "R_t",
     main = "Scatter Plot of R_t vs. R_{t-1}")

# Calculate the autocorrelation function of the detrended time series
correlograma <- acf(serie_sin_tendencia, lag.max = 20, main = "ACF of Detrended Time Series")

# Calculate the partial autocorrelation function of the detrended time series
partial <- pacf(serie_sin_tendencia, lag.max = 20, main = "PACF of Detrended Time Series")

# Automatically fit an ARIMA model
modelo_arima <- auto.arima(serie_sin_tendencia)

# View the results of the ARIMA model
summary(modelo_arima)

# Simulate a time series based on the ARIMA model
serie_simulada <- simulate(modelo_arima, nsim = 100)

# Calculate the autocorrelation function of the simulated time series
correlogramasimulado <- acf(serie_simulada, lag.max = 20, main = "ACF of Simulated Time Series")

# Calculate the partial autocorrelation function of the simulated time series
partialsimulado <- pacf(serie_simulada, lag.max = 20, main = "PACF of Simulated Time Series")
