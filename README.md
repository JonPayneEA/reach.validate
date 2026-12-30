# reach.validate

**How well a model matches what was observed.**

reach.validate will compare simulated and corrected river flow with observed flow. It is part of
the reach.* family of R packages, which [`flode`](https://github.com/JonPayneEA/flode) brings
together.

## Scores

| Question | Functions |
|---|---|
| How close are the flood peaks, and how late? | `compare_peaks()` |
| Do the peaks meet the performance standards? | `grade_peaks()`, `performance_summary()`, `performance_standards()` |
| Does the model cross the thresholds when the river does? | `compare_crossings()`, `grade_crossings()`, `crossing_summary()` |
| How close is the simulated flow? | `nse()`, `kge()`, `pbias()`, `gof_metrics()` |
| How many alarms were false? | `far()` |
| Is an ensemble accurate, honest and wide enough? | `ensemble_scores()`, `crps_ensemble()`, `brier_score()` |

Observed flow comes first in `nse()`, `kge()`, `pbias()` and `far()`. In the ensemble scores it comes second.

## Scope

| Work | Package |
|---|---|
| Checking models against observations | **`reach.validate`** |
| Quality control of gauge data | [`reach.io`](https://github.com/JonPayneEA/reach.io) |
| Running and calibrating the PDM | [`reach.hydro`](https://github.com/JonPayneEA/reach.hydro) |
| Correcting forecasts | [`reach.postproc`](https://github.com/JonPayneEA/reach.postproc) |

The objectives `reach.hydro` calibrates to, and the scorecard and flood tables of its reports, stay
there: they are part of calibrating the model.

## Installation

```r
# install.packages("remotes")
remotes::install_github("JonPayneEA/reach.validate")
```

## Licence

MIT.
