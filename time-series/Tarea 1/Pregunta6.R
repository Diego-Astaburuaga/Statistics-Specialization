# Cargar el archivo RData desde la dirección específica
load("~/OneDrive/University/VIII Semestre/Series de tiempo I/Tareas-Series-de-Tiempo/Tarea 1/datos_problema_6.RData")
plot(ss)

n <- length(ss)
serie_tiempo <- ss

# Crear un vector de tiempo
tiempo <- 1:n

# Ajustar un modelo lineal a la serie de tiempo
modelo_lineal <- lm(serie_tiempo ~ tiempo)

# Resumen del modelo
summary(modelo_lineal)

# Graficar la serie de tiempo y la tendencia lineal ajustada
plot(tiempo, serie_tiempo, type = "l", main = "Serie de Tiempo con Tendencia Lineal", xlab = "Tiempo", ylab = "Valor")
abline(modelo_lineal, col = "red")
