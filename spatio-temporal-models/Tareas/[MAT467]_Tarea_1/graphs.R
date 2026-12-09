# Load the necessary library for data visualization
if (!requireNamespace("ggplot2", quietly = TRUE)) install.packages("ggplot2")
library(ggplot2)

# Close all open graphics devices
while(dev.cur() > 1) dev.off()

# Get the current working directory
current_directory <- getwd()

# Print the current directory to verify it's correct
print(current_directory)

# Set directory for this work

current_directory <- paste0(current_directory, "/Tareas/[MAT467]_Tarea_1/")

# Construct the file path for 'anomalies.txt'
file_path <- paste0(current_directory, "anomalies.txt")

# Import the dataset from 'anomalies.txt'
anomalies <- read.table(file_path, header = TRUE, sep = "\t")

# Rename the 'z' column to 'Value'
names(anomalies)[names(anomalies) == "z"] <- "Value"

# Print a brief description of the 'anomalies' dataset
cat("Description of the 'anomalies' dataset:\n")
str(anomalies)

# Show the first few rows of the dataset
cat("First few rows of the dataset:\n")
print(head(anomalies))

# Calculate and display summary statistics for 'lat'
cat("Summary Statistics for 'lat':\n")
summary(anomalies$lat)

# Calculate and display summary statistics for 'lon'
cat("Summary Statistics for 'lon':\n")
summary(anomalies$lon)

# Calculate and display summary statistics for 'Value'
cat("Summary Statistics for 'Value':\n")
summary(anomalies$Value)

# Varianza Value, Longitud y Latitud
var(anomalies$Value)
var(anomalies$lon)
var(anomalies$lat)

# Create histogram of the variable lat
histogramPlot_lat <- ggplot(anomalies, aes(x = lat)) +
  geom_histogram(binwidth = 0.4, fill = "gray", color = "black") +
  ggtitle("Histograma de 'lat'") +
  xlab("Latitud") +
  ylab("Frecuencia") +
  theme(plot.title = element_text(hjust = 0.5))

## Display the plot
print(histogramPlot_lat)

## Save the plot to a png file
direction_save <- paste0(current_directory, "images/histogram_of_lat.png")
ggsave(direction_save, plot = histogramPlot_lat, width = 7, height = 5, units = "in")

# Create histogram of the variable lon
histogramPlot_lon <- ggplot(anomalies, aes(x = lon)) +
  geom_histogram(binwidth = 0.8, fill = "gray", color = "black") +
  ggtitle("Histograma de 'lon'") +
  xlab("Longitud") +
  ylab("Frecuencia") +
  theme(plot.title = element_text(hjust = 0.5))

## Display the plot
print(histogramPlot_lon)

## Save the plot to a png file
direction_save <- paste0(current_directory, "images/histogram_of_lon.png")
ggsave(direction_save, plot = histogramPlot_lon, width = 7, height = 5, units = "in")

# Create the plot and assign it to a variable
histogramPlot_value <- ggplot(anomalies, aes(x = Value)) +
  geom_histogram(binwidth = 0.1, fill = "gray", color = "black") +
  ggtitle("Histograma de 'Valor'") +
  xlab("Valor") +
  ylab("Frecuencia") +
  theme(plot.title = element_text(hjust = 0.5))

## Display the plot
print(histogramPlot_value)

## Save the plot to a png file
direction_save <- paste0(current_directory, "images/histogram_of_value.png")
ggsave(direction_save, plot = histogramPlot_value, width = 7, height = 5, units = "in")

# Descriptive statistics of the 'Value'
mean_Value <- mean(anomalies$Value, na.rm = TRUE)
variance_Value <- var(anomalies$Value, na.rm = TRUE)
cat(sprintf("Mean of 'Value': %f\n", mean_Value))
cat(sprintf("Variance of 'Value': %f\n", variance_Value))

# Plotting the geographical locations of data points
geo_locPlot <- ggplot(anomalies, aes(x = lon, y = lat)) +
  geom_point(alpha = 0.3, size = 0.8) +
  ggtitle("Distribución geográfica de los puntos de información") +
  xlab("Longitud") +
  ylab("Latitud") +
  theme(plot.title = element_text(hjust = 0.5))

## Display the plot
print(geo_locPlot)

## Save the plot to a png file
direction_save <- paste0(current_directory, "images/geo_locPlot.png")
ggsave(direction_save, plot = geo_locPlot, width = 7, height = 5, units = "in")


# # Plotting the geographical locations of data points with 'Value' intensity as color
# geo_loc_heat <- ggplot(anomalies, aes(x = lon, y = lat, color = Value)) +
#  geom_point(alpha = 0.5) +
#  scale_color_gradient(low = "blue", high = "red") +
#  ggtitle("Geographical Distribution of Data Points by 'Value' Intensity") +
#  xlab("Longitude") +
#  ylab("Latitude") +
#  labs(color = "'Value' Intensity") +  # Correct way to set the legend title
#  theme_minimal()

# ## Display the plot
# print(geo_loc_heat)
#
### Save the plot to a png file
#direction_save <- paste0(current_directory, "images/geo_loc_heat.png")
#ggsave(direction_save, plot = geo_loc_heat, width = 7, height = 5, units = "in")

# Combining the data for Longitude and Latitude into a single column for plotting
anomalies_long <- data.frame(Type = rep("Longitud", nrow(anomalies)), Value = anomalies$Value, Coordinate = anomalies$lon)
anomalies_lat <- data.frame(Type = rep("Latitud", nrow(anomalies)), Value = anomalies$Value, Coordinate = anomalies$lat)
anomalies_combined <- rbind(anomalies_long, anomalies_lat)

# Plotting both dispersion graphs in a 2x1 view grid with smaller blue points
dispersion_plot <- ggplot(anomalies_combined, aes(x = Coordinate, y = Value)) +
  geom_point(alpha = 0.3, size = 0.8, color = "black") + # Specify point size and color here
  facet_wrap(~Type, scales = "free_x", ncol = 1) +
  ggtitle("Dispersión de 'Valor' vs Latitud y Longitud") +
  xlab("Coordenada") +
  ylab("Valor") +
  theme(plot.title = element_text(hjust = 0.5))

## Display the plot
print(dispersion_plot)

## Save the plot to a png file
direction_save <- paste0(current_directory, "images/dispersion_plot.png")
ggsave(direction_save, plot = dispersion_plot, width = 7, height = 5, units = "in")

# Test de Gary

# Install and load the spdep package for spatial analysis
if (!requireNamespace("spdep", quietly = TRUE)) install.packages("spdep")
library(spdep)

anomalies$Value <- as.numeric(anomalies$Value)

# Check if there were any NAs introduced by coercion which can indicate conversion problems
sum(is.na(anomalies$Valor))

coords <- as.matrix(anomalies[, c("lon", "lat")]) # Coordenadas para la prueba de Geary

# Calculate the distance matrix between points
dist_matrix <- as.matrix(dist(coords))

...