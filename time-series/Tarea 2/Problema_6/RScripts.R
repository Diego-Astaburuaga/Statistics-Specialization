# Borrar gráficos anteriores
graphics.off()

# Cargar bibliotecas necesarias
library(forecast)
library(TSA)

# Leer la Serie de tiempo desde el archivo CSV en R
ss <- read.csv("~/OneDrive/University/VIII Semestre/Series de tiempo I/Tareas-Series-de-Tiempo/Tarea 2/Problema_6/serie_tiempo.csv")

# Convertir la columna de fechas a tipo datetime
ss$X <- as.POSIXct(ss$X, format="%Y-%m-%d %H:%M:%S")

# Transformar el dataframe en una serie de tiempo
serie_tiempo <- ts(ss$Serie.de.Tiempo, start = start(ss$X), frequency = 24)

# Graficar la serie de tiempo con información de fechas
par(mfrow=c(1,1))
plot(serie_tiempo, main="Serie de Tiempo (Junio 2004 - Agosto 2004)", xlab="Fecha", ylab="Valor", col="blue")

# Graficar la ACF y PACF
par(mfrow=c(2,1))
acf(serie_tiempo, main="Autocorrelation Function (ACF)")
pacf(serie_tiempo, main="Partial Autocorrelation Function (PACF)")

# Graficar el periodograma
par(mfrow=c(1,1))
per <- periodogram(serie_tiempo, main="Periodograma")

# Descomposición de la serie de tiempo
descomposicion <- decompose(serie_tiempo)
plot(descomposicion)

# Eliminamos los valores NaN de los residuos
residuos <- descomposicion$random[!is.na(descomposicion$random)]

# Graficar la ACF y PACF de los residuos
par(mfrow=c(2,1))
acf(residuos, main="ACF de Residuos")
pacf(residuos, main="PACF de Residuos")

# Graficar Q-Q plot de los residuos
par(mfrow=c(1,1))
qqnorm(residuos)
qqline(residuos, col = 2)

# Graficar Xt vs Xt-i para los residuos con i=1,2,3,4
lag.plot(residuos, lags=4, main="Xt vs Xt-4 para Residuos", col="blue")

# Ajustar modelo ARIMA para los residuos
auto.arima(residuos) #ARIMA(4,0,2)

# Ajustar modelo ARIMA para la serie original
auto.arima(serie_tiempo)

# Crear una lista para almacenar los modelos y sus AIC
modelos <- list()

# Ajustar modelo ARIMA(1,0,1)
modelo1 <- arima(serie_tiempo, order=c(1,0,1))
modelos[["ARIMA(1,0,1)"]] <- modelo1

# Ajustar modelo ARIMA(2,0,2)
modelo2 <- arima(serie_tiempo, order=c(2,0,2))
modelos[["ARIMA(2,0,2)"]] <- modelo2

# Ajustar modelo ARIMA(3,0,3)
modelo3 <- arima(serie_tiempo, order=c(3,0,3))
modelos[["ARIMA(3,0,3)"]] <- modelo3

# Comparar AIC
aic_valores <- sapply(modelos, AIC)
print(aic_valores)

# Asegurarte de que los índices sean numéricos
serie_tiempo$num_index <- seq_along(serie_tiempo)

serie_tiempo

# Dividir la serie temporal en conjuntos de entrenamiento y prueba
train_size <- floor(length(serie_tiempo) * 0.8)
conjunto_entrenamiento <- window(serie_tiempo, end=train_size)
conjunto_prueba <- window(serie_tiempo, start=train_size+1)

# Ajustar modelo ARIMA al conjunto de entrenamiento
modelo_entrenamiento <- auto.arima(conjunto_entrenamiento)

# Predecir utilizando el modelo en el conjunto de prueba
predicciones <- forecast(modelo_entrenamiento, h=length(conjunto_prueba))

# Calcular el error (por ejemplo, RMSE)
error_rmse <- sqrt(mean((predicciones$mean - conjunto_prueba$Serie.de.Tiempo)^2))
print(paste("RMSE:", error_rmse))


