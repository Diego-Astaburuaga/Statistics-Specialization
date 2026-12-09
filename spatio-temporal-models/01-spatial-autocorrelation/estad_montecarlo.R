set.seed(123)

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

calculate_var_explicit <- function(coords, binary_values) {
  # Calcular W, la matriz de distancias euclidianas
  n <- nrow(coords)
  W <- as.matrix(dist(coords))
  p <- mean(binary_values)  # Probabilidad basada en los valores binarios
  
  sum1 <- sum2 <- sum3 <- sum4 <- sum5 <- 0
  
  # Suma 1
  for (i in 1:(n-1)) {
    for (j in (i+1):n) {
      for (l in (i+1):n) {
        sum1 <- sum1 + W[i,j] * W[i,l]
      }
    }
  }
  
  # Suma 2
  for (k in 1:(n-2)) {
    for (i in (k+1):(n-1)) {
      for (j in (i+1):n) {
        sum2 <- sum2 + W[i,j] * W[k,i]
      }
    }
  }
  
  # Suma 3
  for (i in 1:(n-2)) {
    for (j in (i+1):(n-1)) {
      for (l in (j+1):n) {
        sum3 <- sum3 + W[i,j] * W[j,l]
      }
    }
  }
  
  # Suma 4
  for (i in 1:(n-1)) {
    for (k in 1:(n-1)) {
      for (j in max(i,k):n) {
        sum4 <- sum4 + W[i,j] * W[k,j]
      }
    }
  }
  
  # Suma 5
  for (i in 1:(n-1)) {
    for (j in (i+1):n) {
      sum5 <- sum5 + W[i,j]^2
    }
  }
  
  # Calcula la varianza
  var_MY <- 4 * p * (1-p) * ((1-2*p)^2 * (sum1 + sum2 + sum3 + sum4) + 4 * p * (1-p) * sum5)
  
  return(var_MY)
}

calculate_standardized_Mantel <- function(coords, values, tau) {
  # Transformación binaria utilizando tau
  binary_values <- ifelse(values >= tau, 1, 0)
  
  # Calcular M_Y, E[M_Y], y Var[M_Y]
  M_Y <- calculate_M_Y(coords, binary_values)
  p <- mean(binary_values)
  E_M_Y <- calculate_E_M_Y(coords, p)
  Var_M_Y <- calculate_var_explicit(coords, p) # Asume W y p ya están calculados
  
  # Calcular el estadístico estandarizado M_{Y_tau}^s
  M_Y_tau_s <- (M_Y - E_M_Y) / sqrt(Var_M_Y)
  
  return(M_Y_tau_s)
}

# Obtener el directorio actual de trabajo y configurar el directorio para este trabajo específico
current_directory <- getwd()  # Obtener el directorio actual
print(current_directory)  # Imprimir el directorio actual para verificar

file_path <- paste0(current_directory, "/Tareas/[MAT467]_Tarea_1/anomalies.txt")  # Ruta del archivo de datos

# Cargar el conjunto de datos desde 'anomalies.txt'
anomalies <- read.table(file_path, header = TRUE, sep = "\t")

# Renombrar la columna 'z' a 'Value'
names(anomalies)[names(anomalies) == "z"] <- "Value"

set.seed(123)  # Para reproducibilidad

# Definir valores de tau basados en deciles de la distribución de 'Value'
tau_values <- quantile(anomalies$Value, probs = seq(0.1, 0.9, by = 0.05))

# Convertir a un vector si es necesario
tau_values <- as.vector(tau_values)

print(tau_values)

# Seleccionar un subconjunto aleatorio de los datos para el submuestreo
n_subsample <- 74

# Coordenadas del submuestreo
sub_coords <- sub_anomalies[, c("lon", "lat")]

# Almacenar resultados para múltiples submuestreos
all_results <- list()

# Número de iteraciones de submuestreo
n_iterations <- 10

for(iter in 1:n_iterations) {
  # See the order
  cat("Iteración: ", iter, "\n")
  
  # Seleccionar un subconjunto aleatorio de los datos para el submuestreo en cada iteración
  indices <- sample(nrow(anomalies), n_subsample)
  sub_anomalies <- anomalies[indices, ]
  
  # Coordenadas del submuestreo
  sub_coords <- sub_anomalies[, c("lon", "lat")]
  
  # Resultados temporales para esta iteración
  temp_results <- data.frame(tau = numeric(), standardized_Mantel = numeric())
  
  for (tau in tau_values) {
    cat("\t tau: ", tau, "\n")
    standardized_Mantel <- calculate_standardized_Mantel(sub_coords, sub_anomalies$Value, tau)
    temp_results <- rbind(temp_results, data.frame(tau = tau, standardized_Mantel = standardized_Mantel))
  }
  
  all_results[[iter]] <- temp_results
}

# Convertir la lista de data.frames en un único data.frame
all_results_df <- do.call(rbind, lapply(all_results, function(df) {
  df$iteration <- factor(1:nrow(df))  # Añadir una columna para preservar la iteración
  return(df)
}))

cat("standardized_Matel", standardized_Mantel, "an all_results_df")

print(all_results_df)

# Calcular el promedio de 'standardized_Mantel' para cada 'tau'
final_results <- aggregate(standardized_Mantel ~ tau, data = all_results_df, mean)

# Mostrar los resultados finales
print(final_results)

# Nivel de significancia, p. ej., alfa = 0.05 para un 95% de confianza
alpha <- 0.05

# Valores críticos de la distribución normal estándar
z_critical <- qnorm(c(alpha/2, 1 - alpha/2))

# Asegurarse de que las bibliotecas necesarias están cargadas
if (!requireNamespace("ggplot2", quietly = TRUE)) install.packages("ggplot2")
library(ggplot2)

# Generar el gráfico con ggplot2, utilizando los resultados promediados
plot_montecarlo <- ggplot(final_results, aes(x = tau, y = standardized_Mantel)) +
  geom_line() +
  geom_point() +
  geom_hline(yintercept = z_critical, linetype = "dashed", color = "red") +
  geom_hline(yintercept = -z_critical, linetype = "dashed", color = "red") +
  theme(plot.title = element_text(hjust = 0.5)) +
  labs(title = "Mantel Estandarizado (Promedio) vs. Tau",
       x = "Tau",
       y = "Estadístico de Mantel Estandarizado")

## Display the plot
print(plot_montecarlo)

## Save the plot to a png file
direction_save <- paste0(current_directory, "/Tareas/[MAT467]_Tarea_1/images/plot_montecarlo.png")
ggsave(direction_save, plot = plot_montecarlo, width = 7, height = 5, units = "in")