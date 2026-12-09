##############################################################################################
#if (!require("spatstat")) install.packages("spatstat", dependencies = TRUE)
#library("spatstat")

#if (!require("geoR")) install.packages("geoR", dependencies = TRUE)
#library("geoR")

#if (!require("geosphere")) install.packages("geosphere", dependencies = TRUE)
#library("geosphere")


##############################################################################################
# Starting

rm(list = ls())
graphics.off()

current_directory <- getwd()
current_directory <- paste0(current_directory, "/Tareas_Modelos_Espacio_Temporales/Tareas/[MAT467]_Tarea_3")

##############################################################################################
# Creating the dataframe

#if (!require("GeoModels")) install.packages("GeoModels", dependencies = TRUE)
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

head(anomalies_df)

##############################################################################################
# Exploratory part

if (!require("ggplot2")) install.packages("ggplot2")
library(ggplot2)

if (!require("gridExtra")) install.packages("gridExtra")
library(gridExtra)

# Histogram with Gaussian fit
x <- anomalies_df$z
h <- hist(x, col=rgb(0.1, 0.1, 0.5, 0.5), main="", xlab="", ylab="")
xfit <- seq(min(x), max(x), length=50)
yfit <- dnorm(xfit, mean=mean(x), sd=sd(x))
yfit <- yfit * diff(h$mids[1:2]) * length(x)  # Scale to match histogram
lines(xfit, yfit, col="blue", lwd=2)

#install.packages("corrplot")
library("corrplot")

# Calculating correlation matrix
cor_matrix <- cor(anomalies_df[, c("lon", "lat", "z", "k_neighbors", "lon_squared", "lat_squared", "lon_lat_prod")])

# Visualize the correlation matrix as a heatmap
corrplot(cor_matrix, method = "color", type = "upper", order = "hclust",
         tl.col = "black", tl.srt = 45, # Text label color and rotation
         addCoef.col = "black", # Add correlation coefficients to the plot
         col = colorRampPalette(c("#6BAED6", "#FFFFFF", "#FD8D3C"))(200)) # Colors

##############################################################################################
# Model to the mean with independence

model_quad <- lm(z ~ lon + lon_squared + lat + lat_squared + lon_lat_prod, data = anomalies_df)
summary(model_quad)

model_knn <- lm(z ~ k_neighbors, data = anomalies_df)
summary(model_knn)


anomalies_df$predicted_quad <- predict(model_quad, newdata = anomalies_df)
anomalies_df$predicted_knn <- predict(model_knn, newdata = anomalies_df)


temp_plot <- ggplot(anomalies_df, aes(x = z, y = predicted_quad)) +
  geom_point(alpha = 0.6, color = 'lightgreen') +
  geom_abline(intercept = 0, slope = 1, linetype = "dashed", color = "black") +
  labs(title = "",
       x = "",
       y = "") +
  ylim(-3,3) +
  theme_minimal()
temp_plot

temp_directory <- paste0(current_directory, "/images/prediction_dispersion_quad.pdf")
pdf(file = temp_directory)
temp_plot
dev.off()

temp_plot <- ggplot(anomalies_df, aes(x = z, y = predicted_knn)) +
  geom_point(alpha = 0.6, color = "lightblue") +
  geom_abline(intercept = 0, slope = 1, linetype = "dashed", color = "black") +
  labs(title = "",
       x = "",
       y = "") +
  ylim(-3,3) +
  theme_minimal()
temp_plot

temp_directory <- paste0(current_directory, "/images/prediction_dispersion_knn.pdf")
pdf(file = temp_directory)
temp_plot
dev.off()

temp_plot <- ggplot(anomalies_df) +
  geom_point(aes(x = z, y = predicted_quad), alpha = 0.6, color = 'lightgreen', shape = 16) +
  geom_point(aes(x = z, y = predicted_knn), alpha = 0.6, color = "lightblue", shape = 16) +
  geom_abline(intercept = 0, slope = 1, linetype = "dashed", color = "black") +
  labs(title = "",
       x = "",
       y = "") +
  theme_minimal() +
  theme(legend.position = "bottom") +
  guides(color = guide_legend(title = "Model Type"),
         shape = guide_legend(title = "Model Type")) +
  scale_color_manual(labels = c(""), 
                     values = c("lightgreen", "lightblue")) +
  scale_shape_manual(labels = c(""), 
                     values = c(16, 16))  # Using different shapes for clarity
temp_plot

temp_directory <- paste0(current_directory, "/images/prediction_dispersion_quad_knn.pdf")
pdf(file = temp_directory)
temp_plot
dev.off()


##############################################################################################
# K-fold cross validation for the model without correlation

set.seed(123)  # Para reproducibilidad
K <- 10
folds_indices <- sample(cut(seq(1, nrow(anomalies_df)), breaks=K, labels=FALSE))

results_quad <- vector("list", K)
results_knn <- vector("list", K)

for (k in 1:K) {
  # Índices para el conjunto de entrenamiento y prueba
  test_indices <- which(folds_indices == k)
  train_indices <- setdiff(seq(1, nrow(anomalies_df)), test_indices)
  
  # Datos de entrenamiento y prueba
  train_data <- anomalies_df[train_indices, ]
  test_data <- anomalies_df[test_indices, ]
  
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

# Calculando el MSE medio para cada modelo
mean_mse_quad <- mean(unlist(results_quad))
mean_mse_knn <- mean(unlist(results_knn))

# Mostrar resultados
cat("Mean MSE for Quadratic Model: ", mean_mse_quad, "\n")
cat("Mean MSE for KNN Model: ", mean_mse_knn, "\n")


##############################################################################################
# Residual analysis

if (!require("reshape2")) install.packages("reshape2", dependencies = TRUE)
library("reshape2")

residuals_quad <- residuals(model_quad)
residuals_knn <- residuals(model_knn)
anomalies_df$residuals_quad <- residuals_quad
anomalies_df$residuals_knn <- residuals_knn

temp_df <- melt(anomalies_df, id.vars = c("lon", "lat", "z", "k_neighbors"),
                       measure.vars = c("residuals_quad", "residuals_knn"),
                       variable.name = "Model", value.name = "Residuals")

par(mfrow=c(1, 1))
boxplot(Residuals ~ Model, data = temp_df,
        main = "",
        xlab = "",
        ylab = "",
        xaxt = "n",
        col = c("lightgreen", "lightblue"),
        border = "darkblue",
        notch = TRUE)

temp_directory <- paste0(current_directory, "/images/box_plot_residuals.pdf")
pdf(file = temp_directory)
boxplot(Residuals ~ Model, data = temp_df,
        main = "",
        xlab = "",
        ylab = "",
        xaxt = "n",
        col = c("lightgreen", "lightblue"),
        border = "darkblue",
        notch = TRUE,
        xaxt = "n")
dev.off()

##############################################################################################
# Studying and fitting variogram

if (!require("gstat")) install.packages("gstat", dependencies = TRUE)
library("gstat")
library(sp)

gstat_quad <- gstat(formula = residuals_quad ~ 1, locations = ~lon+lat, data = anomalies_df)
gstat_knn <- gstat(formula = residuals_knn ~ 1, locations = ~lon+lat, data = anomalies_df)

bu = c(0.1, 0.5, seq(1,20,1))
variogram_quad <- variogram(gstat_quad, boundaries = bu)
variogram_knn <- variogram(gstat_knn, boundaries = bu)

data_to_plot <- data.frame(Distance = variogram_quad$dist,
                           Quad = variogram_quad$gamma,
                           KNN = variogram_knn$gamma)
matplot(data_to_plot$Distance, data_to_plot[, c("Quad", "KNN")], type = 'o', pch = 16,
        col = c("lightgreen", "lightblue"), ylim = range(c(data_to_plot$Quad, data_to_plot$KNN)),
        xlab = "", ylab = "", main = "")

# Open a PDF file to save the plot
temp_directory <- paste0(current_directory, "/images/combined_variograms_quad_and_knn.pdf")
pdf(file = temp_directory)
matplot(data_to_plot$Distance, data_to_plot[, c("Quad", "KNN")], type = 'o', pch = 16,
        col = c("lightgreen", "lightblue"), ylim = range(c(data_to_plot$Quad, data_to_plot$KNN)),
        xlab = "", ylab = "", main = "")
dev.off()

fit_variogram_quad <- fit.variogram(variogram_quad, model = vgm(model = "Mat"))
fit_variogram_knn <- fit.variogram(variogram_knn , model = vgm(model = "Mat"))

fit_variogram_quad
fit_variogram_knn

plot(variogram_quad, fit_variogram_quad)
plot(variogram_knn, fit_variogram_knn)

###############################################################################################
###############################################################################################
###############################################################################################
###############################################################################################
###############################################################################################
###############################################################################################
# Kfold for the model with covariance

anomalies_df <- as.data.frame(anomalies)
anomalies_df$lon_squared <- anomalies_df$lon^2
anomalies_df$lat_squared <- anomalies_df$lat^2
anomalies_df$lon_lat_prod <- anomalies_df$lon * anomalies_df$lat

set.seed(123)
K <- 10
folds_indices <- sample(cut(seq(1, nrow(anomalies_df)), breaks=K, labels=FALSE))

results_quad_corr <- vector("list", K)
results_knn_corr <- vector("list", K)
k=2
for (k in 1:K) {
  # Índices para el conjunto de entrenamiento y prueba
  test_indices <- which(folds_indices == k)
  train_indices <- setdiff(seq(1, nrow(anomalies_df)), test_indices)
  
  # Datos de entrenamiento y prueba
  train_data <- anomalies_df[train_indices, ]
  test_data <- anomalies_df[test_indices, ]
  gridded(test_data) <- ~lon+lat
  
  # Modelo cuadrático krigin
  coordinates(train_data) = ~lon+lat
  pred_knn <- krige(formula = z ~ lon + lon_squared + lat + lat_squared + lon_lat_prod,
                    locations = train_data,
                    newdata = test_data, 
                    model = fit_variogram_quad)
  pred_knn
  spplot(pred_knn["var1.pred"], main = "ordinary kriging predictions")
  spplot(pred_knn["var1.var"],  main = "ordinary kriging variance")
  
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

# Calculando el MSE medio para cada modelo
mean_mse_quad <- mean(unlist(results_quad))
mean_mse_knn <- mean(unlist(results_knn))

# Mostrar resultados
cat("Mean MSE for Quadratic Model: ", mean_mse_quad, "\n")
cat("Mean MSE for KNN Model: ", mean_mse_knn, "\n")

xdir=seq(floor(min(anomalies_coord$lon)),ceiling(max(anomalies_coord$lon)), by=0.2)
ydir=seq(floor(min(anomalies_coord$lat)),ceiling(max(anomalies_coord$lat)), by=0.2)
HH.grid <- expand.grid(lon=xdir, lat=ydir)
gridded(HH.grid) = ~lon+lat
summary(HH.grid)

coordinates(anomalies_df) = ~lon+lat

pred_knn <- krige(formula = z ~ ...,
                  locations = anomalies_df,
                  newdata = HH.grid, 
                  model = fit_variogram_knn)

##############################################################################################

pred <- krige(formula = z ~ kppa, locations =data2, model = fit, newdata = grid)

data(meuse)
meuse
coordinates(meuse) = ~x+y
meuse
data(meuse.grid)
meuse.grid
gridded(meuse.grid) = ~x+y
meuse.grid
m <- vgm(.59, "Sph", 874, .04)
# ordinary kriging:
x <- krige(log(zinc)~1, meuse, meuse.grid, model = m)
spplot(x["var1.pred"], main = "ordinary kriging predictions")
spplot(x["var1.var"],  main = "ordinary kriging variance")
