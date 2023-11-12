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


