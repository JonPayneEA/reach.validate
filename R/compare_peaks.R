# ============================================================ #
# Tool:         compare_peaks
# Description:  Each observed peak against the simulation: height, time and volume
# Flode Module: reach.validate
# Author:       Forecasting and Warning Team
# Created:      2026-12-29
# Tier:         TBC
# Inputs:       Times, and the observed and simulated flow or level at each
# Outputs:      A data frame, one row for each peak
# Dependencies: stats
# ============================================================ #

#' Compare flood peaks
#'
#' Finds the highest observed peaks and sets each against the simulation.
#'
#' A peak is a highest value at least `apart_h` hours from any higher one. Only steps with a
#' simulated value count, so a run that covers part of the record is judged on that part. The
#' simulated peak is the highest simulated value within `window_h` hours of the observed one.
#'
#' Where that highest value is at the edge of the window the simulation is still rising or falling
#' there, so its own peak is not in the window and the timing is `NA`. Widen `window_h`, or take it
#' that the simulation has no matching peak.
#'
#' @param time Times (POSIXct), increasing.
#' @param obs,sim Observed and simulated flow or level at those times, in the same unit.
#' @param threshold Compare only peaks at or above this. `NULL` for no limit.
#' @param n The most peaks to compare, highest first.
#' @param window_h Hours either side of the observed peak to look for the simulated one.
#' @param apart_h The least hours between two peaks. The default is 5 days.
#' @param volume_h Hours either side of the observed peak to add up the volume over. `NULL` for no
#'   volumes; level has none.
#' @return A data frame, highest peak first, with no rows where there is no peak: `time` and `obs`,
#'   the observed peak; `sim`, the simulated one; `error` (simulated less observed) and `error_pct`,
#'   its percentage of the observed; `timing_h`, the hours the simulated peak is late, below 0 where
#'   it is early; and `volume_error_pct`. A simulated value missing within the window leaves the
#'   comparison `NA`.
#' @examples
#' time <- as.POSIXct("2020-01-01", tz = "UTC") + 3600 * 0:9
#' obs <- c(1, 2, 5, 10, 6, 4, 3, 2, 1, 1)
#' sim <- c(1, 1, 2, 5, 9, 6, 4, 3, 2, 1)
#' compare_peaks(time, obs, sim, n = 1, window_h = 3)   # 10% low and an hour late
#' @seealso [gof_metrics()] for the whole series
#' @export
compare_peaks <- function(time, obs, sim, threshold = NULL, n = 10, window_h = 12, apart_h = 120,
                          volume_h = NULL) {
  hours <- function(x) is.numeric(x) && length(x) == 1L && is.finite(x) && x >= 0
  .check(inherits(time, "POSIXct") && !anyNA(time) &&
           !is.unsorted(as.numeric(time), strictly = TRUE),
         "compare_peaks: `time` must be POSIXct times, increasing and none missing.")
  .check(is.numeric(obs) && is.numeric(sim) && length(obs) == length(time) &&
           length(sim) == length(time),
         "compare_peaks: `obs` and `sim` must be numbers, one for each time.")
  .check(is.null(threshold) || (is.numeric(threshold) && length(threshold) == 1L &&
                                  is.finite(threshold)),
         "compare_peaks: `threshold` must be one number, or NULL.")
  .check(is.numeric(n) && length(n) == 1L && !is.na(n) && n >= 1,
         "compare_peaks: `n` must be 1 or more.")
  .check(hours(window_h) && hours(apart_h) && (is.null(volume_h) || hours(volume_h)),
         "compare_peaks: `window_h`, `apart_h` and `volume_h` must be hours, 0 or more.")

  at <- as.numeric(time) / 3600
  least <- if (is.null(threshold)) -Inf else threshold
  left <- which(is.finite(obs) & is.finite(sim) & obs >= least)
  left <- left[order(-obs[left], left)]
  peaks <- integer(0)
  while (length(left) && length(peaks) < n) {
    peaks <- c(peaks, left[1L])
    left <- left[abs(at[left] - at[left[1L]]) >= max(apart_h, 1e-9)]
  }

  near <- function(i, within) which(abs(at - at[i]) <= within + 1e-6)
  each <- lapply(peaks, function(i) {
    w <- near(i, window_h)
    whole <- all(is.finite(sim[w]))
    top <- if (whole) w[which.max(sim[w])] else NA_integer_
    inside <- whole && !top %in% range(w)
    volume <- if (!is.null(volume_h)) near(i, volume_h)
    volume_ok <- length(volume) > 0L && all(is.finite(obs[volume]) & is.finite(sim[volume])) &&
      sum(obs[volume]) > 0
    data.frame(time = time[i], obs = obs[i], sim = if (whole) sim[top] else NA_real_,
               timing_h = if (inside) at[top] - at[i] else NA_real_,
               volume_error_pct = if (volume_ok) {
                 100 * sum(sim[volume] - obs[volume]) / sum(obs[volume])
               } else {
                 NA_real_
               })
  })
  if (!length(each)) {
    each <- list(data.frame(time = time[0], obs = numeric(0), sim = numeric(0),
                            timing_h = numeric(0), volume_error_pct = numeric(0)))
  }
  out <- do.call(rbind, each)
  out$error <- out$sim - out$obs
  out$error_pct <- ifelse(out$obs > 0, 100 * out$error / out$obs, NA_real_)
  out[c("time", "obs", "sim", "error", "error_pct", "timing_h", "volume_error_pct")]
}
