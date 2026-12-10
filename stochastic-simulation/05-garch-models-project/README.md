# 05 · GARCH models (course project)

Course project of MAT468 Stochastic Simulation (UTFSM, 2023-2). Study of GARCH volatility models: definitions and
properties, a Monte Carlo simulation study of their behaviour, and an applied presentation with S&P 500 returns.
Previously its own repository (`GARCH-Models`); merged here with its full history.

**Authors:** Diego Astaburuaga and David Rivas.

## Contents

| Folder | What it holds |
|---|---|
| [`report/`](report/) | Simulation study: final report (PDF) and the notebook that produces every figure. Simulated GARCH(1,1) paths under low and high persistence, histograms, empirical vs. theoretical ACF, a non-stationary example and a GARCH(p,q) fit to S&P 500 returns |
| [`presentation/`](presentation/) | Time-series presentation: slides (standard and extended) and notebook. ARCH(p) and GARCH(p,q) definitions, the `arch` library, diagnostics (Ljung-Box, ARCH-LM) and a non-stationary example |
| [`experiments/`](experiments/) | Supporting experiments: cost of simulating many short vs. one long series, ACF of averaged trajectories, and the empirical distribution of the estimators as the sample size grows |

The notebooks are written in Spanish.

## How to run

```
cd stochastic-simulation/05-garch-models-project
pip install -r requirements.txt
jupyter notebook
```

The S&P 500 data come with the `arch` package (`arch.data.sp500`); no download is needed.

## References

- Engle, R. F. (1982). Autoregressive conditional heteroscedasticity with estimates of the variance of United Kingdom inflation. *Econometrica*, 50(4), 987–1007.
- Bollerslev, T. (1986). Generalized autoregressive conditional heteroskedasticity. *Journal of Econometrics*, 31(3), 307–327.
- Casas Monsegny, M. and Cepeda Cuervo, E. (2008). Modelos ARCH, GARCH y EGARCH: aplicaciones a series financieras. *Cuadernos de Economía*, 27, 287–319. [SciELO](http://www.scielo.org.co/scielo.php?script=sci_arttext&pid=S0121-47722008000100011)
- Sheppard, K. *arch*: ARCH models in Python. [Documentation](https://arch.readthedocs.io/)

## Note

Academic work with an outreach purpose. Third-party papers and books are cited above rather than included in the repository.

---

## Versión en español

### 05 · Modelos GARCH (proyecto del ramo)

Proyecto del ramo MAT468 Simulación Estocástica (UTFSM, 2023-2). Estudio de los modelos de volatilidad GARCH:
definiciones y propiedades, un estudio de simulación Monte Carlo de su comportamiento y una presentación aplicada con
retornos del S&P 500.

**Autores:** Diego Astaburuaga y David Rivas.

| Carpeta | Contenido |
|---|---|
| [`report/`](report/) | Estudio de simulación: informe final (PDF) y el notebook que genera todas las figuras |
| [`presentation/`](presentation/) | Presentación de series de tiempo: diapositivas (normal y extendida) y notebook |
| [`experiments/`](experiments/) | Experimentos de apoyo: costo computacional de la simulación, ACF promediada y distribución empírica de los estimadores |

Para ejecutar: `pip install -r requirements.txt` y luego `jupyter notebook`. Los datos del S&P 500 vienen incluidos en el
paquete `arch`.

Trabajo con fines académicos y de divulgación. Los artículos y libros de terceros se citan en las referencias en lugar de
incluirse en el repositorio.
