# MAT267 Time Series (USM, 2023-2)

Professor: Alfredo Alegría. Individual homework.

## [homework-1](homework-1)

Theory of linear processes and a first data analysis.

- Autocovariance of AR(1), AR(2) and MA processes; stationarity and the general linear-process form; the
  non-causal AR(1) solution.
- Theoretical ACF of MA(1) and MA(2) for several parameter values (`images/Corr_MA*`).
- Trend removal, decomposition and correlograms of a time series (`question_5.R`, `question_6.R`).

Files: `report.pdf`, `time_series_homework_1.ipynb`, R scripts, `images/`.

## [homework-2](homework-2)

Forecasting and seasonal ARIMA.

- Forecasts and prediction intervals for an AR(2) model; optimal forecasts with a linear trend; seasonal ARIMA
  identification from a characteristic polynomial.
- [`question-2-forecasting`](homework-2/question-2-forecasting): simulate an MA(2), fit it by maximum likelihood on
  32 points and compare 4-step forecasts and 95% bands with the held-out values.
- [`question-6-pm10-sarima`](homework-2/question-6-pm10-sarima): hourly PM10 concentrations, La Florida (Santiago),
  June–August 2004. Descriptive analysis, several seasonal ARIMA fits and a cross-validation study of their
  predictive performance, in R (`RmdReport.Rmd`, `RScripts.R`) and Python (`Python-*.ipynb`).

Files: `report.pdf` (full), `report_short.pdf` (less code).

**Data.** `Datos_aire.txt` was provided by the course; it comes from Chile's public air-quality monitoring network
(SINCA). `serie_tiempo.csv` is the cleaned June–August series.

---

## Versión en español

Tareas de MAT267 Series de Tiempo (profesor Alfredo Alegría). Tarea 1: autocovarianzas de procesos AR y MA,
estacionariedad, ACF teórica y descomposición de una serie. Tarea 2: predicción con modelos AR(2) y MA(2),
ARIMA estacional y un análisis completo de PM10 en La Florida (2004) con validación cruzada, en R y Python.
