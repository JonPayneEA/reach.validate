# reach.validate 0.7.0

- `compare_crossings()` sets each time the river rose to a threshold against the time the model did,
  and finds the crossings missed and the false alarms. The times are found between readings.
- `grade_crossings()` grades those times by the performance standards' limits for timing, and
  `crossing_summary()` gives the share graded Moderate or better at each threshold.

# reach.validate 0.6.0

- `grade_peaks()` grades each flood peak from `compare_peaks()` against the team's performance
  standards, Very High to Very Low, for its size, its time and its volume. `performance_summary()`
  gives the share graded Moderate or better. Give periods to leave out with their reasons.
- `performance_standards()` holds the limits. A project can agree its own, and the result says
  which were changed.

# reach.validate 0.5.0

- `compare_peaks()` sets each flood peak against the simulation: the error in the peak, in its time
  and, if asked, in the volume about it.

# reach.validate 0.4.0

- `ensemble_scores()` results have an `autoplot()` method. It draws the same three charts as
  `plot()`, in ggplot2, which is now needed. No score changes.

# reach.validate 0.3.0

- The plots of `ensemble_scores()` are drawn in the `reach.viz` style, which is now needed. No
  score changes.
- Rank histograms for several lead times share one scale, so the leads can be compared.
- `plot()` leaves the page's settings as it found them.

# reach.validate 0.2.0

- **`kge()` is now the 2009 form**, with the ratio of standard deviations, as `reach.hydro`
  calibrates and scores with. It was the 2012 form, so its values change wherever the simulated
  flow is biased, and so do those of `gof_metrics()`. `kge(form = "2012")` gives the old ones.
- A simulation that never varies gives `NA` without the warning from `cor()`.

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
