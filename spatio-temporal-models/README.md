# Spatio-Temporal Models (MAT467, UTFSM, 2024-1)

Professor: Francisco Cuevas. Individual homework. Data: the `anomalies` dataset of the
[GeoModels](https://cran.r-project.org/package=GeoModels) R package (annual precipitation anomalies, USA),
saved as `anomalies.txt`.

**Topics covered in the course:** geostatistical data and random fields; spatial autocorrelation measures (Mantel,
Geary, Moran); stationary covariance functions and their validity, the Matérn family; variograms, empirical and
fitted; mean (trend) models; kriging and spatial prediction; cross-validation of spatial models.

| # | Work | Content |
|---|---|---|
| 01 | [Spatial autocorrelation](01-spatial-autocorrelation) | Mean and variance of the Mantel statistic for binary data; descriptive analysis of `anomalies`; spatial correlation of thresholded data with the standardized Mantel and Geary statistics, using Monte Carlo and random subsamples. `report.pdf`, R scripts, figures |
| 02 | [Covariance functions](02-covariance-functions) | Behavior of the Matérn covariance near the origin; which candidate functions are valid covariances; covariance and variogram of the square of a Gaussian field. `report.pdf` |
| 03 | [Kriging](03-kriging) | Quadratic-trend and k-nearest-neighbors mean models chosen by 10-fold cross-validation; empirical and fitted Matérn variograms of the residuals; kriging predictions. Adding the spatial covariance improved both models, the KNN mean slightly more (RMSE). `report.pdf`, R scripts, Rmd, figures |

---

## Versión en español

**Modelos Espacio-Temporales (MAT467)**, profesor Francisco Cuevas. Temas del ramo: campos aleatorios,
autocorrelación espacial, funciones de covarianza (Matérn), variogramas, modelos de media y kriging.

- 01: estadísticos de Mantel y Geary.
- 02: funciones de covarianza (teoría).
- 03: modelos de media, variogramas de Matérn y kriging, comparados con validación cruzada.
