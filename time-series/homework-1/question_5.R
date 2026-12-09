# Parametros del proceso AR(1)
C <- 0.9    # Coeficiente de autoregresion
sigma <- 1  # Desviacion estandar de epsilon
n <- 60    # Numero de observaciones
set.seed(123)

# Inicializacion de las series de tiempo
Y <- numeric(n)
X <- numeric(n)

# Generar las observaciones
for (t in 2:n) {
  epsilon <- rnorm(1, mean = 0, sd = sigma)  # Generar un valor de epsilon
  Y[t] <- C * Y[t - 1] + epsilon
  X[t] <- t/2+3*sin(2*pi*t/12)+Y[t]
}

# Convertir el vector numérico en una serie de tiempo
serie <- ts(X, frequency = 12)

# Aplicar la función decompose
descomposicion <- decompose(serie)

# Graficar las componentes
par(mfrow = c(4, 1))  # Divide la ventana en 4 filas y 1 columna
par(mar = c(2, 2, 2, 2))  # Reduzca los márgenes del gráfico
plot(serie, main = "Serie de Tiempo Original", ylab = "Valor")
plot(descomposicion$seasonal, main = "Estacionalidad", ylab = "Valor")
plot(descomposicion$trend, main = "Tendencia", ylab = "Valor")
plot(descomposicion$random, main = "Residuales", ylab = "Valor")
