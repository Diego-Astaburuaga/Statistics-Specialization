# MAT467 Spatio-Temporal Models (USM, 2024-1)

Professor: Francisco Cuevas. Individual homework. Data: the `anomalies` dataset of the
[GeoModels](https://cran.r-project.org/package=GeoModels) R package (annual precipitation anomalies, USA),
saved as `anomalies.txt`.

## [homework-1-spatial-autocorrelation](homework-1-spatial-autocorrelation)

Mean and variance of the Mantel statistic for binary data; descriptive analysis of `anomalies`; spatial
correlation of thresholded (binary) versions of the data with the standardized Mantel and Geary statistics,
using Monte Carlo and random subsamples to keep it tractable.

Files: `report.pdf`, R scripts (`estadistico_cal.R`, `Geary.R`, `estad_montecarlo.R`, `convergence.R`,
`graphs.R`, `test.R`), `images/`.

## [homework-2-covariance-functions](homework-2-covariance-functions)

Theory: behavior of the Matérn covariance near the origin, which candidate functions are valid covariances, and
the covariance and variogram of the square of a Gaussian field.

Files: `report.pdf`.

## [homework-3-kriging](homework-3-kriging)

Spatial prediction on `anomalies`: a quadratic trend and a k-nearest-neighbors mean, chosen by 10-fold
cross-validation; empirical and fitted Matérn variograms of the residuals; kriging predictions and their
dispersion. Adding the spatial covariance improved both models, with the KNN mean slightly better in RMSE.

Files: `report.pdf`, R scripts and `Tarea_3_markdown.Rmd`, `images/`.

---

## Versión en español

Tareas de MAT467 Modelos Espacio-Temporales (profesor Francisco Cuevas), con los datos `anomalies` de GeoModels.
Tarea 1: estadísticos de Mantel y Geary para autocorrelación espacial. Tarea 2: funciones de covarianza
(teoría). Tarea 3: modelos de media, variogramas de Matérn y kriging, comparados con validación cruzada.
