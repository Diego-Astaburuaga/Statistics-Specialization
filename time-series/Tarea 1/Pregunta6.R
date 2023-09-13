require(graphics)
library(forecast)

# Establecer una semilla para la reproducibilidad
set.seed(123)

# Cierra todas las imágenes generadas
while (dev.cur() > 1) {
  dev.off()
}

# Cargar el archivo RData desde la dirección específica
load("~/OneDrive/University/VIII Semestre/Series de tiempo I/Tareas-Series-de-Tiempo/Tarea 1/datos_problema_6.RData")

par(mfrow = c(2, 1))
plot(ss, main = "Serie de Tiempo", xlab = "Tiempo", ylab = "Valor")

n <- length(ss)
serie_tiempo <- ss

# Crear un vector de tiempo
tiempo <- 1:n

# Ajustar un modelo lineal a la serie de tiempo
modelo_lineal <- lm(serie_tiempo ~ tiempo)

# Resumen del modelo
summary(modelo_lineal)

# Eliminar la tendencia restando la predicción del modelo lineal
serie_sin_tendencia <- modelo_lineal$residuals

# Graficar la serie de tiempo sin tendencia
plot(tiempo, serie_sin_tendencia, type = "l", main = "Serie de Tiempo sin Tendencia", xlab = "Tiempo", ylab = "Valor")

# Crear un scatter plot de R_t vs. R_{t-1}
plot(serie_sin_tendencia[-1], serie_sin_tendencia[-n], 
     xlab = "R_{t-1}", ylab = "R_t",
     main = "Scatter Plot de R_t vs. R_{t-1}")

# Calcular el correlograma de la serie de tiempo
correlograma <- acf(serie_sin_tendencia, lag.max = 20, main = "ACF ss no tend")

# Calcular Partial Autocorrelation de la serie de tiempo
partial <- pacf(serie_sin_tendencia, lag.max = 20, main = "PACF ss no tend")

# Ajustar un modelo ARIMA automáticamente
modelo_arima <- auto.arima(serie_sin_tendencia)

# Ver los resultados del modelo
summary(modelo_arima)

serie_simulada <- simulate(modelo_arima, nsim = 100)

# Calcular el correlograma de la serie de tiempo
correlogramasimulado <- acf(serie_simulada, lag.max = 20, main = "ACF ss simulated")

# Calcular Partial Autocorrelation de la serie de tiempo
partialsimulado <- pacf(serie_simulada, lag.max = 20, main = "PACF ss simulated")

