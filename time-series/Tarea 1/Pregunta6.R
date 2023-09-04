# Cargar el archivo RData desde la dirección específica
load("~/OneDrive/University/VIII Semestre/Series de tiempo I/Tareas-Series-de-Tiempo/Tarea 1/datos_problema_6.RData")

par(mfrow = c(1, 1))

plot(ss)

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
correlograma <- acf(serie_sin_tendencia, lag.max = 20, main = "Correlograma de la Serie de Tiempo")

# Graficar el correlograma
plot(correlograma)

# Calcular Partial Autocorrelation de la serie de tiempo
partial <- pacf(serie_sin_tendencia, lag.max = 20, main = "Correlograma de la Serie de Tiempo")

# Graficar Partial Autocorrelation
plot(partial)

