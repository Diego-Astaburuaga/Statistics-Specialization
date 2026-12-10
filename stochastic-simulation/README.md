# Stochastic Simulation (MAT468, UTFSM, 2023-2)

Professor: Francisco Cuevas. Weekly computer labs (my solutions), the course project and course notes.

**Topics covered in the course:** pseudo-random number generation; inverse transform and transformation methods;
acceptance-rejection, with envelopes; simulation of multivariate distributions through stochastic representations;
Markov chains (invariant and limit distributions, reversibility); Markov chain Monte Carlo (Metropolis-Hastings,
MALA); Monte Carlo experiments.

| # | Work | Content |
|---|---|---|
| 01 | [Uniform random numbers](01-uniform-random-numbers) | Simulate uniform variables and check them experimentally. Notebook, R script |
| 02 | [Acceptance-rejection and multivariate t](02-acceptance-rejection-multivariate-t) | Laplace by inverse transform, normal from Laplace by acceptance-rejection, multivariate normal and t through stochastic representations. Notebook, R / Rmd |
| 03 | [Acceptance-rejection with envelopes](03-acceptance-rejection-envelopes) | Simulate a point density on the unit square, then speed it up with envelopes. Notebook, Rmd |
| 04 | [Markov chains](04-markov-chains) | AR(1) as a Markov chain: invariant and limit distributions, reversibility; a finite transition matrix. Notebook |
| 05 | [GARCH models (course project)](05-garch-models-project) | Monte Carlo study of GARCH(1,1) and GARCH(p,q): simulated paths, empirical vs. theoretical ACF, estimator distribution, S&P 500 application. Report (PDF), slides, notebooks. With David Rivas |

Labs 5–6 (Metropolis-Hastings, MALA) are not included: only their statements had been saved.

[`notes/`](notes): introductory R Markdown notes on simulation (`NotesOfSimulation.Rmd` and its HTML).

---

## Versión en español

**Simulación Estocástica (MAT468)**, profesor Francisco Cuevas. Temas del ramo: generación de números aleatorios,
transformada inversa, aceptación-rechazo, distribuciones multivariadas, cadenas de Markov y MCMC.

- 01–04: talleres (uniformes, aceptación-rechazo y t multivariada, envolturas, cadenas de Markov).
- 05: proyecto del ramo, estudio Monte Carlo de modelos GARCH (con David Rivas).
- `notes/`: apuntes.
