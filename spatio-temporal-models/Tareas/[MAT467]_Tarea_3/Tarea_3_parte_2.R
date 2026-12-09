##############################################################################################
# Starting

rm(list = ls())
graphics.off()

current_directory <- getwd()
current_directory <- paste0(current_directory, "/Tareas_Modelos_Espacio_Temporales/Tareas/[MAT467]_Tarea_3")

##############################################################################################
# Creating the dataframe

library("GeoModels") #anomalies
data(anomalies)
anomalies_df <- as.data.frame(anomalies)
head(anomalies_df)

coords <- anomalies_df[, c("lon", "lat")]
K0 <- 10
get_neighbors_average <- function(index) {
  distances <- sqrt((coords[index, "lon"] - coords[, "lon"])^2 + 
                      (coords[index, "lat"] - coords[, "lat"])^2)
  sorted_indexes <- order(distances)[2:(K0+1)]
  mean(anomalies_df$z[sorted_indexes])
}

k_neighbors <- sapply(1:nrow(anomalies_df), get_neighbors_average)

anomalies_df$k_neighbors <- k_neighbors
anomalies_df$lon_squared <- anomalies_df$lon^2
anomalies_df$lat_squared <- anomalies_df$lat^2
anomalies_df$lon_lat_prod <- anomalies_df$lon * anomalies_df$lat

###########################################################################################
# gstatmoment

library(gstat)
library(sp)

gstat_quad <- gstat(formula = z ~ lon + I(lon^2) + lat + I(lat^2) + lon*lat,
                    locations = ~lon+lat,
                    data = anomalies_df)

gstat_knn <- gstat(formula = z ~ k_neighbors,
                   locations = ~lon+lat,
                   data = anomalies_df)

bu = c(0.1, 0.5, seq(1, 20, 1))
variogram_quad <- variogram(gstat_quad, boundaries = bu)
variogram_knn <- variogram(gstat_knn, boundaries = bu)

data_to_plot <- data.frame(Distance = variogram_quad$dist,
                           Quad = variogram_quad$gamma,
                           KNN = variogram_knn$gamma)

# Plotting the empirical variograms for both models
matplot(data_to_plot$Distance, data_to_plot[, c("Quad", "KNN")], type = 'o', pch = 16,
        col = c("lightgreen", "lightblue"), ylim = range(c(data_to_plot$Quad, data_to_plot$KNN)),
        xlab = "", ylab = "", main = "")

# Fitted variogram models with Matern model.
fit_variogram_quad <- fit.variogram(variogram_quad, model = vgm(model = "Mat"))
fit_variogram_knn <- fit.variogram(variogram_knn, model = vgm(model = "Mat"))

fit_variogram_quad
fit_variogram_knn

plot(variogram_quad, fit_variogram_quad)
plot(variogram_knn, fit_variogram_knn)

###########################################################################################
# Kfold method

anomalies_df <- head(as.data.frame(anomalies), n = 100)
anomalies_df$lon_squared <- anomalies_df$lon^2
anomalies_df$lat_squared <- anomalies_df$lat^2
anomalies_df$lon_lat_prod <- anomalies_df$lon * anomalies_df$lat

set.seed(123)
K <- 10
folds_indices <- sample(cut(seq(1, nrow(anomalies_df)), breaks=K, labels=FALSE))

results_quad_corr <- vector("list", K)
results_knn_corr <- vector("list", K)

for (k in 1:K) {
  # Índices para el conjunto de entrenamiento y prueba
  test_indices <- which(folds_indices == k)
  train_indices <- setdiff(seq(1, nrow(anomalies_df)), test_indices)
  
  # Datos de entrenamiento y prueba
  train_data <- anomalies_df[train_indices, ]
  coordinates(train_data) = ~lon+lat
  
  test_data <- anomalies_df[test_indices, ]
  gridded(test_data) <- ~lon+lat
  
  # Predicción
  pred_quad <- krige(formula = z ~ lon + lon_squared + lat + lat_squared + lon_lat_prod,
                    locations = train_data,
                    newdata = test_data, 
                    model = fit_variogram_quad)
  pred_quad
  spplot(pred_quad["var1.pred"], main = "ordinary kriging predictions")
  spplot(pred_quad["var1.var"],  main = "ordinary kriging variance")
  
  # Modelo cuadrático
  temp_model_quad <- lm(z ~ lon + lon_squared + lat + lat_squared + lon_lat_prod, data = train_data)
  predictions_quad <- predict(temp_model_quad, test_data)
  mse_quad <- mean((predictions_quad - test_data$z)^2)
  results_quad[[k]] <- mse_quad
  
  # Modelo KNN
  temp_model_knn <- lm(z ~ k_neighbors, data = train_data)
  predictions_knn <- predict(temp_model_knn, test_data)
  mse_knn <- mean((predictions_knn - test_data$z)^2)
  results_knn[[k]] <- mse_knn
}






# local universal kriging
gmeuse <- gstat(id = "log_zinc", formula = log(zinc)~sqrt(dist), data = meuse)
# variogram of residuals
vmeuse.res <- fit.variogram(variogram(gmeuse), vgm(1, "Exp", 300, 1))
# prediction from local neighbourhoods within radius of 170 m or at least 10 points
gmeuse <- gstat(id = "log_zinc", formula = log(zinc)~sqrt(dist),
                data = meuse, maxdist=170, nmin=10, force=TRUE, model=vmeuse.res)
predmeuse <- predict(gmeuse, meuse.grid)
#> [using universal kriging]
spplot(predmeuse)

