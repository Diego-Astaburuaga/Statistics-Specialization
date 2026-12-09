set.seed(123) # Para reproducibilidad

# Funciones proporcionadas
calculate_M_Y <- function(coords, values) {
  n <- nrow(coords)
  M_Y <- 0
  
  for (i in 1:(n-1)) {
    for (j in (i+1):n) {
      distance <- sqrt(sum((coords[i,] - coords[j,])^2))
      M_Y <- M_Y + 2 * distance * abs(values[i] - values[j])
    }
  }
  
  return(M_Y)
}

calculate_E_M_Y <- function(coords, p) {
  n <- nrow(coords)
  E_M_Y <- 0
  
  for (i in 1:(n-1)) {
    for (j in (i+1):n) {
      distance <- sqrt(sum((coords[i,] - coords[j,])^2))
      E_M_Y <- E_M_Y + distance
    }
  }
  
  return(4 * p * (1-p) * E_M_Y)
}

# Parámetros iniciales
n <- 100 # Número de puntos
iterations <- 10000 # Número de iteraciones
p <- 0.5 # Probabilidad para la distribución binaria

M_Y_values <- numeric(iterations)

for (iter in 1:iterations) {
  cat("Iter: ", iter, "\n")
  coords <- matrix(runif(n * 2), ncol = 2) # Generar coordenadas aleatorias
  values <- rbinom(n, 1, p) # Generar valores Y(j) de una distribución binaria
  M_Y_values[iter] <- calculate_M_Y(coords, values)
}

E_M_Y_approx <- mean(M_Y_values) # El promedio de M_Y a través de las iteraciones
E_M_Y_theoretical <- calculate_E_M_Y(coords, p) # Calculamos E[M_Y] teórico con las últimas coordenadas generadas

cat("E[M_Y] aproximado: ", E_M_Y_approx, "\n")
cat("E[M_Y] teórico: ", E_M_Y_theoretical, "\n")

library(ggplot2)

# Calcula los promedios acumulativos de M_Y para ver la convergencia
M_Y_cumulative_means <- cumsum(M_Y_values) / 1:iterations

# Prepara los datos para ggplot
data_for_plot <- data.frame(Iteration = 1:iterations,
                            Cumulative_Mean = M_Y_cumulative_means)

# Gráfico de la convergencia
convergencia_plot <- ggplot(data_for_plot, aes(x = Iteration, y = Cumulative_Mean)) +
  geom_line(color = "blue") +
  geom_hline(yintercept = E_M_Y_theoretical, linetype = "dashed", color = "red") +
  labs(title = "Convergencia del Promedio de M_Y hacia E[M_Y]",
       x = "Número de Iteración",
       y = "Promedio Acumulativo de M_Y") +
  theme(plot.title = element_text(hjust = 0.5))

## Display the plot
print(convergencia_plot)

## Save the plot to a png file
direction_save <- paste0(current_directory, "/Tareas/[MAT467]_Tarea_1/images/convergencia_plot.png")
ggsave(direction_save, plot = convergencia_plot, width = 7, height = 5, units = "in")
