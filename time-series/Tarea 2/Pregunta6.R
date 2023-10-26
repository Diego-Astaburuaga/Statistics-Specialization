# install.packages("ggplot2")

############## IMPORT DATA ##############

# Specify the column names with valid R names
new_column_names <- c('time', 'PM10_La_Florida', 'PM10_Las_Condes', 'PM10_Santiago',
                      'PM10_Pudahuel', 'PM2.5_La_Florida', 'PM2.5_Las_Condes',
                      'PM2.5_Santiago', 'PM2.5_Pudahuel')

# Set the new column names
colnames(data) <- new_column_names

# View the data with the updated column names
print(data)

# View the time series
print(ts_pm10_la_florida)

############## CLEAN DATA ##############

# Replace "-s/i-" with NA in the ts_pm10_la_florida
ts_pm10_la_florida[ts_pm10_la_florida == "-s/i-"] <- NA

# Interpolate the missing values using the na.approx function from the zoo package
# First, make sure you have the zoo package installed:
# install.packages("zoo")
library(zoo)
ts_pm10_la_florida <- na.approx(ts_pm10_la_florida, na.rm = FALSE)

print(ts_pm10_la_florida)

# Convert 'ts_pm10_la_florida' to numeric
ts_pm10_la_florida <- as.numeric(ts_pm10_la_florida)

# Create a time series object using the 'PM10_La_Florida' column and the time column as the time index
ts_pm10_la_florida <- ts(ts_pm10_la_florida, start = data$time[1], frequency = 24)

# View the cleaned and interpolated 'PM10_La_Florida' series
print(ts_pm10_la_florida)

############## DATA EXPLORATION ##############

# Load the ggplot2 library
library(ggplot2)

# Summary of the pm10_la_florida_series
summary(ts_pm10_la_florida)

############## OTROS ##############

plot(ts_pm10_la_florida)

acf(ts_pm10_la_florida)

pacf(ts_pm10_la_florida)

plot(decompose(ts_pm10_la_florida))




