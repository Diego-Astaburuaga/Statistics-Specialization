########################################## Preparativos
rm(list = ls())
graphics.off()
current_directory <- getwd()
current_directory <- paste0(current_directory, "/Tareas_Modelos_Espacio_Temporales/Tareas/[MAT467]_Tarea_3")

########################################## Librerias

install.packages("sp")
install.packages("gstat")
install.packages("sf")
install.packages("geoR")
install.packages("maps")
install.packages("maptools")
install.packages("rgeos")


library(GeoModels)
library(gstat)
library(sp)
library(caret)
library(gridExtra)
library(ggplot2)
library(reshape2)
library(maps)
library(mapdata)
library(maptools)
library(mapproj)
library(sf)
library(sp)
library(geoR)
library(dplyr)



########################################## Crear DataFrame

data(anomalies)
anomalies_df <- as.data.frame(anomalies)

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

########################################## Creating the model

gstat_knn <- gstat(formula = z ~ k_neighbors,
                   locations = ~lon+lat,
                   data = anomalies_df)

bu = c(0.1, 0.5, seq(1, 20, 1))
variogram_knn <- variogram(gstat_knn, boundaries = bu)
fit_variogram_knn <- fit.variogram(variogram_knn, model = vgm(model = "Mat"))

gstat_knn_vario <- gstat(formula = z ~ k_neighbors,
                         locations = ~lon+lat,
                         data = anomalies_df,
                         model = fit_variogram_knn)

######################################### predicion

############# prediction map ####################
Sr1 = Polygon(loc)
Srs1 = Polygons(list(Sr1), "s1")
SpP = SpatialPolygons(list(Srs1))

long1=min(loc[,1])-5;long2=max(loc[,1])+5
lat1=min(loc[,2])-5;lat2=max(loc[,2])+5
lat_seq=seq(lat1,lat2,23)
lon_seq=seq(long1,long2,23)
coords_tot=as.matrix(expand.grid(lon_seq,lat_seq))
gr.in <- locations.inside(coords_tot, SpP)

