########################################## Preparativos

rm(list = ls())
graphics.off()

current_directory <- getwd()
current_directory <- paste0(current_directory, "/Tareas_Modelos_Espacio_Temporales/Tareas/[MAT467]_Tarea_3")

if (!require("GeoModels")) install.packages("GeoModels", dependencies = TRUE)
library("GeoModels") #anomalies
library(gstat)
library(sp)
library(caret)
library(gridExtra)
library(ggplot2)

########################################## Construcción Dataframe


data(anomalies)
anomalies_df <- as.data.frame(anomalies)
head(anomalies_df)

coords <- anomalies_df[, c("lon", "lat")]

add_k_neighbors <- function(df, K_0, observation = df) {
  # Calculate distances and mean z-values of K_0 nearest neighbors for each row
  k_neighbors <- sapply(1:nrow(df), function(index) {
    distances <- sqrt((df[index, "lon"] - observation[, "lon"])^2 + 
                        (df[index, "lat"] - observation[, "lat"])^2)
    sorted_indexes <- order(distances)[2:(K_0 + 1)]
    mean(observation$z[sorted_indexes])
  })
  
  # Add the new column to the dataframe and return it
  df$k_neighbors <- k_neighbors
  return(df)
}

anomalies_df <- add_k_neighbors(anomalies_df, 10)
head(anomalies_df)

########################################## ANALYSIS EXPLORATORIO

temp_df <- anomalies_df
coordinates(temp_df) = ~lon+lat
bubble(temp_df, "z", main = "")

########################################## Ajuste de modelos de media

gstat_quad <- gstat(formula = z ~ lon + I(lon^2) + lat + I(lat^2) + lon*lat,
                    locations = ~lon+lat,
                    data = anomalies_df)
summary(lm(z ~ lon + I(lon^2) + lat + I(lat^2) + lon * lat, data = anomalies_df))

gstat_knn <- gstat(formula = z ~ k_neighbors,
                   locations = ~lon+lat,
                   data = anomalies_df)
summary(lm(z ~ k_neighbors, data = anomalies_df))

########################################## Cross validation para la media

## Define the number of folds
k <- 10

## Create a function to perform cross-validation
cross_validation <- function(df, k) {
  # Create a list to store the results
  results <- list(quad = numeric(k), knn = numeric(k))
  
  # Create folds
  set.seed(123) # For reproducibility
  folds <- createFolds(df$z, k = k, list = TRUE)
  
  # Perform cross-validation
  for (i in 1:k) {
    print(paste("Cross-validation step: ", i))
    # Split data into training and test sets
    train_indices <- unlist(folds[-i])
    test_indices <- unlist(folds[i])
    train_data <- df[train_indices, ]
    test_data <- df[test_indices, ]
    
    # Fit the quadratic model
    gstat_quad <- gstat(
      formula = z ~ lon + I(lon^2) + lat + I(lat^2) + lon * lat,
      locations = ~lon + lat,
      data = train_data
    )
    predictions_quad <- predict(gstat_quad, newdata = test_data)$var1.pred
    
    # Fit the k-neighbors model
    train_data <- add_k_neighbors(train_data, 10)
    gstat_knn <- gstat(
      formula = z ~ k_neighbors,
      locations = ~lon + lat,
      data = train_data
    )
    test_data <- add_k_neighbors(test_data, 10, observation = train_data)
    predictions_knn <- predict(gstat_knn, newdata = test_data)$var1.pred
    
    # Calculate RMSE for both models
    rmse_quad <- sqrt(mean((test_data$z - predictions_quad)^2))
    rmse_knn <- sqrt(mean((test_data$z - predictions_knn)^2))
    
    # Store the results
    results$quad[i] <- rmse_quad
    results$knn[i] <- rmse_knn
  }
  
  return(results)
}

## Perform 10-fold cross-validation
original_anomalies_df <- as.data.frame(anomalies)
cv_results <- cross_validation(original_anomalies_df, k)

## Calculate the mean RMSE for both models
mean_rmse_quad <- mean(cv_results$quad)
mean_rmse_knn <- mean(cv_results$knn)

## Print the results
print(paste("Mean RMSE for the quadratic model: ", mean_rmse_quad))
print(paste("Mean RMSE for the k-neighbors model: ", mean_rmse_knn))

########################################## Estudio de residuos primera parte

## Predict using the model
predictions_quad <- predict(gstat_quad, newdata = anomalies_df)
predictions_knn <- predict(gstat_knn, newdata = anomalies_df)

anomalies_df$predicted_quad <- predictions_quad$var1.pred
anomalies_df$residuals_quad <- anomalies_df$z - anomalies_df$predicted_quad

anomalies_df$predicted_knn <- predictions_knn$var1.pred
anomalies_df$residuals_knn <- anomalies_df$z - anomalies_df$predicted_knn

## Boxplot

temp_df <- melt(anomalies_df, id.vars = c("lon", "lat", "z", "k_neighbors"),
                measure.vars = c("residuals_quad", "residuals_knn"),
                variable.name = "Model", value.name = "Residuals")

boxplot(Residuals ~ Model, data = temp_df,
        main = "",
        xlab = "",
        ylab = "",
        xaxt = "n",
        col = c("orange", "cyan"),
        border = "black",
        notch = TRUE)

########################################## Variograma

bu = c(0.1, 0.5, seq(1, 20, 1))
variogram_quad <- variogram(gstat_quad, boundaries = bu)
variogram_knn <- variogram(gstat_knn, boundaries = bu)

data_to_plot <- data.frame(Distance = variogram_quad$dist,
                           Quad = variogram_quad$gamma,
                           KNN = variogram_knn$gamma)

par(mfrow=c(1,1))

## Plotting the empirical variograms for both models
matplot(data_to_plot$Distance, data_to_plot[, c("Quad", "KNN")], type = 'o', pch = 16,
        col = c("orange", "cyan"), ylim = range(c(data_to_plot$Quad, data_to_plot$KNN)),
        xlab = "", ylab = "", main = "")

########################################## Ajustando modelo Variograma

## Fitted variogram models with Matern model.
fit_variogram_quad <- fit.variogram(variogram_quad, model = vgm(model = "Mat"))
fit_variogram_knn <- fit.variogram(variogram_knn, model = vgm(model = "Mat"))

fit_variogram_quad
fit_variogram_knn

## Plotting
plot(variogram_quad, fit_variogram_quad, xlab="", ylab="") 
plot(variogram_knn, fit_variogram_knn, xlab="", ylab="")

# Adjusting model with the variogram fitted
gstat_quad_vario <- gstat(formula = z ~ lon + I(lon^2) + lat + I(lat^2) + lon*lat,
                    locations = ~lon+lat,
                    data = anomalies_df,
                    model = fit_variogram_quad)

gstat_knn_vario <- gstat(formula = z ~ k_neighbors,
                   locations = ~lon+lat,
                   data = anomalies_df,
                   model = fit_variogram_knn)

########################################## Cross validation con variograma

## Create a function to perform cross-validation with variogram fit
cross_validation_mat <- function(df, k) {
  # Create a list to store the results
  results <- list(quad = numeric(k), knn = numeric(k))
  
  # Create folds
  set.seed(123) # For reproducibility
  folds <- createFolds(df$z, k = k, list = TRUE)
  
  # Perform cross-validation
  for (i in 1:k) {
    print(paste("Cross-validation step: ", i))
    # Split data into training and test sets
    train_indices <- unlist(folds[-i])
    test_indices <- unlist(folds[i])
    train_data <- df[train_indices, ]
    test_data <- df[test_indices, ]
    
    # Obtain the variograms
    bu = c(0.1, 0.5, seq(1, 20, 1))
    
    # Fit the quadratic model
    gstat_quad <- gstat(
      formula = z ~ lon + I(lon^2) + lat + I(lat^2) + lon * lat,
      locations = ~lon + lat,
      data = train_data
    )
    variogram_quad <- variogram(gstat_quad, boundaries = bu)
    fit_variogram_quad <- fit.variogram(variogram_quad, model = vgm(model = "Mat"))
    
    # Adjusting model with the variogram fitted
    gstat_quad_vario <- gstat(formula = z ~ lon + I(lon^2) + lat + I(lat^2) + lon*lat,
                              locations = ~lon+lat,
                              data = train_data,
                              model = fit_variogram_quad)
    
    predictions_quad <- predict(gstat_quad_vario, newdata = test_data)$var1.pred
    
    # Fit the k-neighbors model
    train_data <- add_k_neighbors(train_data, 10)
    gstat_knn <- gstat(
      formula = z ~ k_neighbors,
      locations = ~lon + lat,
      data = train_data
    )
    variogram_knn <- variogram(gstat_knn, boundaries = bu)
    fit_variogram_knn <- fit.variogram(variogram_knn, model = vgm(model = "Mat"))
    
    # Adjusting model with the variogram fitted
    gstat_knn_vario <- gstat(formula = z ~ k_neighbors,
                              locations = ~lon+lat,
                              data = train_data,
                              model = fit_variogram_knn)
    test_data <- add_k_neighbors(test_data, 10, train_data)
    predictions_knn <- predict(gstat_knn_vario, newdata = test_data)$var1.pred
    
    # Calculate RMSE for both models
    rmse_quad <- sqrt(mean((test_data$z - predictions_quad)^2))
    rmse_knn <- sqrt(mean((test_data$z - predictions_knn)^2))
    
    # Store the results
    results$quad[i] <- rmse_quad
    results$knn[i] <- rmse_knn
  }
  
  return(results)
}

## Perform 10-fold cross-validation
# Subset the first 1000 observations of the original dataframe
subset_anomalies_df <- original_anomalies_df[1:2000, ]

# Perform cross-validation using the subsetted dataframe
#cv_results_vario <- cross_validation_mat(subset_anomalies_df, k)
cv_results_vario <- cross_validation_mat(original_anomalies_df, k)

## Calculate the mean RMSE for both models
mean_rmse_quad_mat <- mean(cv_results_mat$quad)
mean_rmse_knn_mat <- mean(cv_results_mat$knn)

## Print the results
print(paste("Mean RMSE for the quadratic model usign variogram: ", mean_rmse_quad_mat))
print(paste("Mean RMSE for the k-neighbors model using variogram: ", mean_rmse_knn_mat))

## Reminder
print(paste("Mean RMSE for the quadratic model: ", mean_rmse_quad))
print(paste("Mean RMSE for the k-neighbors model: ", mean_rmse_knn))

########################################## Residuos con variograma

## Predict using the model
predictions_quad_vario <- predict(gstat_quad_vario, newdata = anomalies_df)
predictions_knn_vario <- predict(gstat_knn_vario, newdata = anomalies_df)

anomalies_df$predicted_quad_vario <- predictions_quad_vario$var1.pred
anomalies_df$residuals_quad_vario <- anomalies_df$z - anomalies_df$predicted_quad_vario

anomalies_df$predicted_knn_vario <- predictions_knn_vario$var1.pred
anomalies_df$residuals_knn_vario <- anomalies_df$z - anomalies_df$predicted_knn_vario

plot(anomalies_df$predicted_knn_vario)

## Boxplot

library(reshape2)

temp_df <- melt(anomalies_df, id.vars = c("lon", "lat", "z", "k_neighbors"),
                measure.vars = c("residuals_quad_vario", "residuals_knn_vario"),
                variable.name = "Model", value.name = "Residuals")

boxplot(Residuals ~ Model, data = temp_df,
        main = "",
        xlab = "",
        ylab = "",
        xaxt = "n",
        col = c("orange", "cyan"),
        border = "black",
        notch = TRUE)

########################################## Krigind over USA

library(maps)
library(mapdata)
usa <- map_data('usa')
ggplot(data=usa, aes(x=long, y=lat, group=group)) + 
  geom_polygon(fill='lightblue') + 
  theme(axis.title.x=element_blank(), axis.text.x=element_blank(), axis.ticks.x=element_blank(),
        axis.title.y=element_blank(), axis.text.y=element_blank(), axis.ticks.y=element_blank()) + 
  ggtitle('U.S. Map') + 
  coord_fixed(1.3)

## Try 2

# Install and load packages
install.packages("ggplot2")
install.packages("sf")
install.packages("maps")
install.packages("mapdata")
install.packages("dplyr")

library(ggplot2)
library(sf)
library(maps)
library(mapdata)
library(dplyr)

# Load USA map data
usa_map <- map_data("state")

# Example spatial data
spatial_data <- data.frame(
  id = 1:5,
  lat = c(34.0522, 40.7128, 41.8781, 37.7749, 29.7604),
  lon = c(-118.2437, -74.0060, -87.6298, -122.4194, -95.3698)
)

usa_map

# Plot spatial data on USA map
ggplot(data = usa_map, aes(x = long, y = lat)) +
  geom_polygon(fill = "white", color = "black") +
  geom_point(data = anomalies_df, aes(x = lon, y = lat), color = "black", size = 0.5) +
  labs(title = "Spatial Data on USA Map")


########################################## Krigin on the space
predictions_knn_vario <- predict(gstat_knn_vario, newdata = anomalies_df)
x <- predictions_knn_vario
y <- anomalies_df
coordinates(x) <- ~lon + lat
coordinates(y) <- ~lon + lat
spplot(y["z"], main = "Valores reales")
spplot(x["var1.pred"], main = "Predicción con Kriggin Universal")
spplot(x["var1.var"],  main = "Varianza de la predicción con Kriggin Universal")

########################################## Kriggin but with a grid


anomalies_sf1 <- st_as_sf(anomalies_df, coords = c("lon", "lat"), remove = FALSE, agr = "constant")
buffer1 <- anomalies_sf1 %>% st_geometry() %>% st_buffer(40)
grid2 <- buffer1 %>% st_as_stars(nx = 50, ny = 50)
coord <- st_coordinates(grid2)
grid2$lon <- coord$x
grid2$lat <- coord$y
grid2 <- grid2 %>% st_crop(buffer1)
grid2 <- add_k_neighbors(grid2, 10)
pred1 <- predict(gstat_knn_vario, newdata = grid2)


grid2$var1.pred <- pred1$var1.pred
grid2$var1.var <- pred1$var1.var
plot(grid2["var1.pred1"], breaks = "equal", col = sf.colors(64), key.pos = 4, main = "Predicciones kriging")
plot(grid2["var1.var"], breaks = "equal", col = sf.colors(64), key.pos = 4, main = "Varianzas kriging")

########################################## Prediction on a BOX KNN

plot(anomalies)

# Crear el mapa de densidad suavizado
p <- ggplot(anomalies_df, aes(x = lon, y = lat)) +
  stat_density2d(aes(fill = ..level..), geom = "polygon", contour = TRUE) +
  scale_fill_viridis_c(option = "plasma", direction = -1) +
  geom_rect(aes(xmin = -118, xmax = -105, ymin = 35, ymax = 47), 
            color = "black", fill = NA, linetype = "solid", size = 0.7) +
  theme_minimal() +
  labs(title = "",
       fill = "",
       x = "",
       y = "") +
  theme(legend.position = "none")

# Crear una malla regular de puntos dentro del cuadrado
x_seq <- seq(-118, -105, length.out = 15)
y_seq <- seq(35, 47, length.out = 15)
mesh_points <- expand.grid(lon = x_seq, lat = y_seq)

# Agregar los puntos de la malla al gráfico
p + geom_point(data = mesh_points, aes(x = lon, y = lat), color = "red", size = 1.5)

# Continuación del código anterior

# Crear un nuevo dataframe que contenga únicamente los valores dentro del cuadrado
filtered_anomalies_df <- anomalies_df %>%
  filter(lon >= -118, lon <= -105, lat >= 35, lat <= 47)

# Mostrar el nuevo dataframe filtrado
print(filtered_anomalies_df)
## Predict using the model

points_df <- as.data.frame(mesh_points)
points_df <- add_k_neighbors(points_df, 10, observation = anomalies_df)

prediction_temp <- predict(gstat_knn_vario, newdata = points_df)
points_df$z <- prediction_temp$var1.pred

# Instalar y cargar el paquete gridExtra
install.packages("gridExtra")
library(gridExtra)

# Crear el primer gráfico de burbujas
temp_df1 <- filtered_anomalies_df
coordinates(temp_df1) <- ~lon+lat
p1 <- bubble(temp_df1, "z", main = "")

# Crear el segundo gráfico de burbujas
temp_df2 <- points_df
coordinates(temp_df2) <- ~lon+lat
p2 <- bubble(temp_df2, "z", main = "")

# Colocar los gráficos uno al lado del otro
grid.arrange(p1, p2, ncol = 2)

########################################## Prediccion todo el mapa


anomalies_sf <- st_as_sf(anomalies_df, coords = c("lon", "lat"), remove = FALSE, agr = "constant")
buffer <- anomalies_sf %>% st_geometry() %>% st_buffer(1)
grid <- buffer %>% st_as_stars(nx = 100, ny = 100)
coord <- st_coordinates(grid)
grid$lon <- coord$x
grid$lat <- coord$y
grid <- grid %>% st_crop(buffer)
pred <- krige(formula = z ~ lon + I(lon^2) + lat + I(lat^2) + I(lon*lat), locations = anomalies_sf, model = fit_variogram_quad, newdata=grid)


grid$var1.pred <- pred$var1.pred
grid$var1.var <- pred$var1.var
plot(grid["var1.pred"], breaks = "equal", col = sf.colors(64), key.pos = 4, main = "Predicciones kriging")


plot(grid["var1.var"], breaks = "equal", col = sf.colors(64), key.pos = 4, main = "Varianzas kriging")
### map data

x <-anomalies_sf$lon
y <-anomalies_sf$lat
p1 <- ggplot() + geom_stars(data = grid, aes(fill = var1.pred, x = x, y = y)) + scale_fill_viridis_c() + geom_sf(data = anomalies_sf) + coord_sf(lims_method = "geometry_bbox")
p2 <- ggplot() + geom_stars(data = grid, aes(fill = var1.var, x = x, y = y)) + scale_fill_viridis_c() + geom_sf(data = anomalies_sf) + coord_sf(lims_method = "geometry_bbox") 
grid.arrange(p1, p2, ncol = 2)




