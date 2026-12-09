# Instalar y cargar el paquete spdep para autocorrelación espacial
if (!requireNamespace("spdep", quietly = TRUE)) {
  install.packages("spdep")
}
library(spdep)

# Paso 1: Importar los datos
current_directory <- getwd()  # Obtener el directorio actual de trabajo
file_path <- paste0(current_directory, "/Tareas/[MAT467]_Tarea_1/anomalies.txt")  # Ruta del archivo de datos

# Cargar el conjunto de datos desde 'anomalies.txt'
anomalies <- read.table(file_path, header = TRUE, sep = "\t")

# Renombrar la columna 'z' a 'Value'
names(anomalies)[names(anomalies) == "z"] <- "Value"

# Definir valores de tau basados en deciles de la distribución de 'Value'
tau_values <- quantile(anomalies$Value, probs = seq(0.1, 0.9, by = 0.05))

# Convertir a un vector si es necesario
tau_values <- as.vector(tau_values)

print(tau_values)

set.seed(123)  # Para reproducibilidad

# Seleccionar un subconjunto aleatorio de los datos para el submuestreo
n_subsample <- 100

# Coordenadas del submuestreo
sub_coords <- sub_anomalies[, c("lon", "lat")]

# Seleccionar un subconjunto aleatorio de los datos para el submuestreo en cada iteración
indices <- sample(nrow(anomalies), n_subsample)
sub_anomalies <- anomalies[indices, ]

# Matriz de distancias
W <- as.matrix(dist(sub_anomalies[, c("lon", "lat")]))
W_list <- mat2listw(W)

if (!requireNamespace("ggplot2", quietly = TRUE)) {
  install.packages("ggplot2")
}
library(ggplot2)

# Inicializar un dataframe para almacenar los resultados
results <- data.frame(tau = numeric(), p_value = numeric(), geary_c = numeric())

for (tau in tau_values) {
  # Ver el orden
  cat("Valor de tau: ", tau, "\n")
  
  values <- sub_anomalies$Value
  
  # Transformación binaria utilizando tau
  binary_values <- ifelse(values >= tau, 1, 0)
  
  # Aplicar test de geary
  geary_result <- geary.test(binary_values, listw = W_list, alternative = "two.side")
  
  print(geary_result)
  
  # Almacenar los resultados
  results <- rbind(results, data.frame(tau = tau, p_value = geary_result$p.value, geary_c = geary_result$estimate))
}

results$geary_c

# Gráfico p-valor vs. tau
ggplot(results, aes(x = tau, y = p_value, color = geary_c > 1.0)) +
  geom_point() +
  scale_color_manual(values = c('TRUE' = 'red', 'FALSE' = 'blue')) +
  labs(title = "P-valor vs. Tau", x = "Tau", y = "P-valor", color = "Geary C > 1") +
  theme(plot.title = element_text(hjust = 0.5))
