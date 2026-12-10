# Time Series (MAT267, UTFSM, 2023-2)

Professor: Alfredo Alegría. Individual homework.

**Topics covered in the course:** stationary processes and autocovariance; AR, MA and ARMA models, causality and
the general linear process; ACF and PACF; trend and seasonal decomposition; model identification and maximum
likelihood estimation; forecasting and prediction intervals; ARIMA and seasonal ARIMA models; model comparison
and cross-validation.

| # | Work | Content |
|---|---|---|
| 01 | [ARMA processes and decomposition](01-arma-processes-and-decomposition) | Autocovariance of AR(1), AR(2) and MA processes; stationarity and the linear-process form; the non-causal AR(1) solution; theoretical ACF of MA(1)/MA(2); trend removal, decomposition and correlograms of a series. `report.pdf`, notebook, R scripts |
| 02 | [Forecasting and seasonal ARIMA](02-forecasting-and-seasonal-arima) | AR(2) forecasts and intervals, optimal forecasts with a trend, seasonal ARIMA identification. [`question-2-ma2-forecasting`](02-forecasting-and-seasonal-arima/question-2-ma2-forecasting): simulate an MA(2), fit by maximum likelihood and check 4-step forecasts against held-out values. [`question-6-pm10-sarima`](02-forecasting-and-seasonal-arima/question-6-pm10-sarima): hourly PM10 in La Florida (Santiago), June–August 2004; seasonal ARIMA fits compared by cross-validation, in R and Python. `report.pdf`, `report_short.pdf` |

**Data.** `Datos_aire.txt` was provided by the course; it comes from Chile's public air-quality monitoring network
(SINCA). `serie_tiempo.csv` is the cleaned June–August series.

---

## Versión en español

**Series de Tiempo (MAT267)**, profesor Alfredo Alegría. Temas del ramo: procesos estacionarios, modelos AR, MA y
ARMA, ACF y PACF, descomposición, estimación, predicción, ARIMA estacional y validación cruzada.

- 01: procesos ARMA y descomposición de una serie.
- 02: predicción y ARIMA estacional, con un análisis completo de PM10 en La Florida (2004) en R y Python.
