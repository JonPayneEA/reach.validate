# reach.validate 0.1.0

The first scores, moved from `reach.hydro` 0.84.0 with no wrappers left there:

- `nse()`, `kge()`, `pbias()`, `far()` and `gof_metrics()` give the same values as before. The help
  for `kge()` now says which form it is: the 2012 one, with the ratio of coefficients of
  variation. The scorecard and the calibration loss in `reach.hydro` use the 2009 form.
- `crps_ensemble()`, `brier_score()` and `ensemble_scores()`, with two faults mended:
  - `crps_ensemble()` gives `NA` for a forecast with a missing member. It gave a wrong number and a
    warning.
  - `ensemble_scores()` leaves out forecasts with a missing value. It stopped.
- The result of `ensemble_scores()` has class `ensemble_scores`, once `pdm_ensemble_scores`. It has
  a `plot()` method and no longer a ggplot2 one.

# reach.validate 0.0.0.9000

- The package skeleton: scope, checks and tests. No user functions yet.
