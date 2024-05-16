# Instalación de las librerías necesarias si no están instaladas
if (!require("GeoModels")) install.packages("GeoModels", dependencies = TRUE)
if (!require("spatstat")) install.packages("spatstat", dependencies = TRUE)
if (!require("geoR")) install.packages("geoR", dependencies = TRUE)
if (!require("geosphere")) install.packages("geosphere", dependencies = TRUE)
if (!require("FNN")) install.packages("FNN", dependencies = TRUE)
if (!require("gstat")) install.packages("gstat", dependencies = TRUE)
if (!require("ggplot2")) install.packages("ggplot2", dependencies = TRUE)

library("FNN")
library("GeoModels")
library("gstat")
library("geoR")
library("spatstat")
library("geosphere")
library("ggplot2")



##############################################################################################



# Limpieza de la sesión de trabajo
rm(list = ls())
graphics.off()  # Cerrar todas las ventanas gráficas

# Get the current working directory
current_directory <- getwd()

# Set directory for this work
current_directory <- paste0(current_directory, "/Tareas_Modelos_Espacio_Temporales/Tareas/[MAT467]_Tarea_3")

# Print the current directory to verify it's correct
print(current_directory)

# Cargar datos
data(anomalies)

# Convertir 'anomalies' a un data.frame para facilitar el manejo
anomalies_df <- as.data.frame(anomalies)
names(anomalies_df) <- c("longitude", "latitude", "data")

# Mostrar los datos
head(anomalies_df)



##############################################################################################



# Ajuste del modelo cuadrático según la especificación dada
model_quad <- lm(data ~ longitude + I(longitude^2) + latitude + I(latitude^2) + longitude:latitude, data = anomalies_df)
summary(model_quad)

model_quad$residuals



##############################################################################################



# Ajuste del modelo basado en promedios de vecinos más cercanos
coords <- anomalies_df[, c("longitude", "latitude")]
K0 <- 10

get_neighbors_average <- function(index) {
  distances <- sqrt((coords[index, "longitude"] - coords[, "longitude"])^2 + 
                      (coords[index, "latitude"] - coords[, "latitude"])^2)
  sorted_indexes <- order(distances)[2:(K0+1)]
  mean(anomalies_df$data[sorted_indexes])
}

k_neighbors <- sapply(1:nrow(anomalies_df), get_neighbors_average)

anomalies_df$k_neighbors <- k_neighbors

model_knn <- lm(data ~ k_neighbors, data = anomalies_df)
summary(model_knn)



##############################################################################################



set.seed(123)  # Para reproducibilidad

# Número de pliegues
K <- 10

# Crear índices para los K pliegues
folds_indices <- sample(cut(seq(1, nrow(anomalies_df)), breaks=K, labels=FALSE))

# Preparar listas para almacenar resultados
results_quad <- vector("list", K)
results_knn <- vector("list", K)

# Bucle sobre cada pliegue
for (k in 1:K) {
  # Índices para el conjunto de entrenamiento y prueba
  test_indices <- which(folds_indices == k)
  train_indices <- setdiff(seq(1, nrow(anomalies_df)), test_indices)
  
  # Datos de entrenamiento y prueba
  train_data <- anomalies_df[train_indices, ]
  test_data <- anomalies_df[test_indices, ]
  
  # Modelo cuadrático
  temp_model_quad <- lm(data ~ 
                          longitude + I(longitude^2) + latitude + I(latitude^2) 
                        + longitude:latitude, data = train_data)
  predictions_quad <- predict(temp_model_quad, test_data)
  mse_quad <- mean((predictions_quad - test_data$data)^2)
  results_quad[[k]] <- mse_quad
  
  # Modelo KNN
  temp_model_knn <- lm(data ~ k_neighbors, data = train_data)
  predictions_knn <- predict(temp_model_knn, test_data)
  mse_knn <- mean((predictions_knn - test_data$data)^2)
  results_knn[[k]] <- mse_knn
}

# Calculando el MSE medio para cada modelo
mean_mse_quad <- mean(unlist(results_quad))
mean_mse_knn <- mean(unlist(results_knn))

# Mostrar resultados
cat("Mean MSE for Quadratic Model: ", mean_mse_quad, "\n")
cat("Mean MSE for KNN Model: ", mean_mse_knn, "\n")



##############################################################################################



# Cálculo de residuos para el modelo cuadrático
residuals_quad <- residuals(model_quad)

# Cálculo de residuos para el modelo KNN
residuals_knn <- residuals(model_knn)

# Añadir coordenadas y residuos al dataframe
anomalies_df$residuals_quad <- residuals_quad
anomalies_df$residuals_knn <- residuals_knn

# Abrir un dispositivo de gráficos en formato PNG para guardar la imagen en la carpeta "images"
temp_directory <- paste0(current_directory, "/images/box_plot_residuals.pdf")
pdf(file = temp_directory)

# Configurar la disposición de las gráficas para que estén una al lado de la otra
par(mfrow=c(1, 2))  # 1 fila, 2 columnas

# Boxplot de los residuos del modelo cuadrático
boxplot(model_quad$residuals, main="",
        ylab="", col="white", ylim=c(min(c(model_quad$residuals, model_knn$residuals)), 
                                            max(c(model_quad$residuals, model_knn$residuals))))

# Boxplot de los residuos del modelo KNN
boxplot(model_knn$residuals, main="",
        ylab="", col="white", ylim=c(min(c(model_quad$residuals, model_knn$residuals)), 
                                   max(c(model_quad$residuals, model_knn$residuals))))

# Cerrar el dispositivo de gráficos para guardar la imagen
dev.off()



##############################################################################################



# Crear objetos gstat para cada conjunto de residuos
gstat_quad <- gstat(formula = residuals_quad ~ 1, locations = ~longitude+latitude, data = anomalies_df)
gstat_knn <- gstat(formula = residuals_knn ~ 1, locations = ~longitude+latitude, data = anomalies_df)

# Abrir un dispositivo de gráficos en formato PNG para guardar la imagen en la carpeta "images"
temp_directory <- paste0(current_directory, "/images/variogram_cuadratic.pdf")
pdf(file = temp_directory)

# Configurar la disposición de las gráficas para que estén una al lado de la otra
par(mfrow=c(1, 1))

# Cálculo del variograma empírico para el modelo cuadrático
variogram_quad <- variogram(gstat_quad)
plot(variogram_quad, main = "", xlab = "", ylab = "", pch = 4)

# Cerrar el dispositivo de gráficos para guardar la imagen
dev.off()

# Abrir un dispositivo de gráficos en formato PNG para guardar la imagen en la carpeta "images"
temp_directory <- paste0(current_directory, "/images/variogram_KNN.pdf")
pdf(file = temp_directory)

# Configurar la disposición de las gráficas para que estén una al lado de la otra
par(mfrow=c(1, 1))

# Cálculo del variograma empírico para el modelo KNN
variogram_knn <- variogram(gstat_knn)
plot(variogram_knn, main = "", xlab = "", ylab = "", pch = 4)

# Cerrar el dispositivo de gráficos para guardar la imagen
dev.off()



##############################################################################################
