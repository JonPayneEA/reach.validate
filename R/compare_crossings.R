# ============================================================ #
# Tool:         compare_crossings
# Description:  When the river and the model each rose to a threshold, and the grade of each
# Flode Module: reach.validate
# Author:       Forecasting and Warning Team
# Created:      2026-12-30
# Tier:         TBC
# Inputs:       Times, observed and simulated flow or level at each, and named thresholds
# Outputs:      A data frame with a row for each crossing; the count and share of each grade
# Dependencies: stats
# ============================================================ #

#' Compare when the river and the model crossed each threshold
#'
#' Finds each time the river rose to a threshold and sets it against the nearest time the model did.
#'
#' A crossing is a rise from below the threshold to it or above, after at least `apart_h` hours
#' below, so flow that hovers about the line counts once. Its time is found between the two readings
#' by a straight line, and so can be closer than the step of the record. One that begins in a gap
#' has no known time and is left out.
#'
#' Each crossing has an `outcome`:
#'
#' * `"matched"`: the model crossed within `window_h` hours.
#' * `"missed"`: it did not, and was below the threshold when the river crossed.
#' * `"already above"`: it did not, as it was above the threshold by then.
#' * `"false alarm"`: the model crossed, and the river was below for `window_h` hours either side.
#' * `NA`: values are missing near by, so nothing is known.
#'
#' @param time Times (POSIXct), increasing.
#' @param obs,sim Observed and simulated flow or level at those times, in the same unit.
#' @param thresholds A named vector of thresholds, in that unit.
#' @param window_h Hours either side of the river's crossing to look for the model's.
#' @param apart_h The least hours below the threshold before a rise is a new crossing.
#' @return A data frame, by threshold and then time: `threshold` and `value`; `time`, when the river
#'   crossed, or the model for a false alarm; `sim_time`, when the model did; `timing_h`, the hours
#'   the model was late, below 0 where it was early; and `outcome`.
#' @seealso [grade_crossings()] for the grade of each; [compare_peaks()] for the peaks
#' @export
#' @examples
#' time <- as.POSIXct("2020-01-01", tz = "UTC") + 3600 * 0:9
#' obs <- c(1, 1, 3, 7, 9, 6, 4, 3, 2, 1)
#' sim <- c(1, 1, 1, 3, 7, 9, 6, 4, 3, 2)
#' # The river reached 5 at 02:30 and the model an hour later
#' compare_crossings(time, obs, sim, c(alert = 5), window_h = 2)
compare_crossings <- function(time, obs, sim, thresholds, window_h = 12, apart_h = 24) {
  hours <- function(x) is.numeric(x) && length(x) == 1L && is.finite(x) && x > 0
  .check(inherits(time, "POSIXct") && !anyNA(time) &&
           !is.unsorted(as.numeric(time), strictly = TRUE),
         "compare_crossings: `time` must be POSIXct times, increasing and none missing.")
  .check(is.numeric(obs) && is.numeric(sim) && length(obs) == length(time) &&
           length(sim) == length(time),
         "compare_crossings: `obs` and `sim` must be numbers, one for each time.")
  .check(is.numeric(thresholds) && length(thresholds) > 0L && all(is.finite(thresholds)) &&
           !is.null(names(thresholds)) && all(nzchar(names(thresholds))) &&
           !anyDuplicated(names(thresholds)),
         "compare_crossings: `thresholds` must be numbers, each with a name of its own.")
  .check(hours(window_h) && hours(apart_h),
         "compare_crossings: `window_h` and `apart_h` must be hours above 0.")
  # Hours from the start, which keep more decimal places than hours from 1970.
  at <- as.numeric(time) / 3600
  origin <- if (length(at)) at[1L] else 0
  at <- at - origin
  each <- lapply(names(thresholds), function(name) {
    .one_threshold(at, obs, sim, name, thresholds[[name]], window_h, apart_h)
  })
  out <- do.call(rbind, each)
  as_time <- function(h) {
    as.POSIXct((h + origin) * 3600, origin = "1970-01-01", tz = attr(time, "tzone")[1L] %||% "")
  }
  out$time <- as_time(out$time)
  out$sim_time <- as_time(out$sim_time)
  rownames(out) <- NULL
  out
}

`%||%` <- function(a, b) if (is.null(a)) b else a

# The rows for one threshold. `at` is in hours.
.one_threshold <- function(at, obs, sim, name, value, window_h, apart_h) {
  rises <- .rises(at, obs, value, apart_h)
  model <- .rises(at, sim, value, apart_h)
  match <- .nearest_pairs(rises, model, window_h)
  hit <- !is.na(match)
  outcome <- rep(NA_character_, length(rises))
  outcome[hit] <- "matched"
  for (k in which(!hit)) {
    if (.whole(at, sim, rises[k], window_h)) {
      before <- sim[max(which(at <= rises[k]))]
      outcome[k] <- if (before >= value) "already above" else "missed"
    }
  }
  spare <- model[!seq_along(model) %in% match]
  false <- spare[vapply(spare, function(t) {
    .whole(at, obs, t, window_h) && all(obs[abs(at - t) <= window_h] < value)
  }, logical(1L))]
  n <- length(rises) + length(false)
  out <- data.frame(threshold = rep(name, n), value = rep(value, n), time = c(rises, false),
                    sim_time = c(model[match], false),
                    timing_h = c(model[match] - rises, rep(NA_real_, length(false))),
                    outcome = c(outcome, rep("false alarm", length(false))))
  out[order(out$time), ]
}

# The hours at which `x` rose to `value`, after at least `apart_h` below it.
.rises <- function(at, x, value, apart_h) {
  n <- length(x)
  if (n < 2L) return(numeric(0))
  step <- diff(at)
  above <- is.finite(x) & x >= value
  # The last time at or above the threshold before each step.
  last <- c(NA, cummax(ifelse(above, seq_len(n), 0L))[-n])
  last[last %in% 0L] <- NA
  i <- which(above[-1L] & is.finite(x[-n]) & x[-n] < value & step <= 1.5 * stats::median(step)) + 1L
  t <- at[i - 1L] + (value - x[i - 1L]) / (x[i] - x[i - 1L]) * (at[i] - at[i - 1L])
  t[is.na(last[i]) | at[i] - at[last[i]] >= apart_h]
}

# For each of `a` the place in `b` of its partner, or NA: the nearest two pair first, and each is
# used once.
.nearest_pairs <- function(a, b, within) {
  match <- rep(NA_integer_, length(a))
  if (!length(a) || !length(b)) return(match)
  pairs <- do.call(rbind, lapply(seq_along(a), function(i) {
    j <- which(abs(b - a[i]) <= within + 1e-6)
    if (length(j)) data.frame(i = i, j = j, far = abs(b[j] - a[i]))
  }))
  for (k in if (!is.null(pairs)) order(pairs$far)) {
    if (is.na(match[pairs$i[k]]) && !pairs$j[k] %in% match) match[pairs$i[k]] <- pairs$j[k]
  }
  match
}

# Whether `x` has every value within `within` hours of `t`.
.whole <- function(at, x, t, within) {
  step <- stats::median(diff(at))
  w <- which(abs(at - t) <= within)
  length(w) > 1L && all(is.finite(x[w])) && all(diff(at[w]) <= 1.5 * step) &&
    at[w[1L]] - (t - within) <= step && t + within - at[w[length(w)]] <= step
}

#' Grade threshold crossings against the performance standards
#'
#' Grades the time of each crossing that [compare_crossings()] found, by the limits for timing.
#'
#' A crossing the model missed, or was already above, is graded Very Low. A model that never reaches
#' the threshold would otherwise score better than one that reaches it late. A false alarm has no
#' grade, as the river has no crossing to time it by; [crossing_summary()] counts them.
#'
#' @param crossings The data frame from [compare_crossings()].
#' @inheritParams grade_peaks
#' @return `crossings` with two columns more: `timing_grade`, an ordered factor from Very Low to
#'   Very High, and `excluded`, the reason a crossing is left out or `NA`.
#' @seealso [grade_peaks()]
#' @export
#' @examples
#' time <- as.POSIXct("2020-01-01", tz = "UTC") + 3600 * 0:9
#' obs <- c(1, 1, 3, 7, 9, 6, 4, 3, 2, 1)
#' sim <- c(1, 1, 1, 3, 7, 9, 6, 4, 3, 2)
#' graded <- grade_crossings(compare_crossings(time, obs, sim, c(alert = 5), window_h = 2))
#' graded
#' crossing_summary(graded)
grade_crossings <- function(crossings, standards = performance_standards(), exclude = NULL) {
  .check(is.data.frame(crossings) &&
           all(c("threshold", "time", "timing_h", "outcome") %in% names(crossings)),
         "grade_crossings: `crossings` must be a data frame from compare_crossings().")
  .check(inherits(standards, "flode_performance_standards"),
         "grade_crossings: `standards` must come from performance_standards().")
  grade <- .grade(60 * crossings$timing_h, standards$limits$timing_min)
  grade[crossings$outcome %in% c("missed", "already above")] <- "Very Low"
  why <- .why_excluded(crossings$time, exclude, "grade_crossings")
  grade[!is.na(why)] <- NA
  crossings$timing_grade <- grade
  crossings$excluded <- why
  crossings
}

#' The share of threshold crossings that meet the performance standards
#'
#' Counts the grades from [grade_crossings()] for each threshold, and sets the share graded Moderate
#' or better against the share the standards ask for.
#'
#' High thresholds have few crossings, and the share then moves in large steps.
#'
#' @param graded The data frame from [grade_crossings()].
#' @param standards The standards the crossings were graded by.
#' @return A data frame with a row for each threshold that the river or the model crossed:
#'   `threshold` and `value`; `events`, the crossings graded; `very_high` to `very_low`, how many of
#'   each; `moderate_or_better_pct` and `meets`, both `NA` with no crossing graded; `not_graded`;
#'   `missed` and `already_above`, which are among the Very Low; and `false_alarms`. Excluded ones
#'   are in `not_graded` alone, and an excluded false alarm in nothing.
#' @seealso [performance_summary()] for the peaks
#' @export
#' @inherit grade_crossings examples
crossing_summary <- function(graded, standards = performance_standards()) {
  .check(is.data.frame(graded) &&
           all(c("threshold", "value", "outcome", "timing_grade", "excluded") %in% names(graded)),
         "crossing_summary: `graded` must be a data frame from grade_crossings().")
  .check(inherits(standards, "flode_performance_standards"),
         "crossing_summary: `standards` must come from performance_standards().")
  rows <- lapply(unique(graded$threshold), function(name) {
    x <- graded[graded$threshold == name, ]
    count <- function(what) sum(x$outcome %in% what & is.na(x$excluded))
    real <- x[!x$outcome %in% "false alarm", ]
    cbind(data.frame(threshold = name, value = x$value[1L]),
          .grade_counts(real$timing_grade, standards),
          data.frame(missed = count("missed"), already_above = count("already above"),
                     false_alarms = count("false alarm")))
  })
  if (length(rows)) return(do.call(rbind, rows))
  cbind(data.frame(threshold = character(0), value = numeric(0)),
        .grade_counts(character(0), standards)[0L, ],
        data.frame(missed = integer(0), already_above = integer(0), false_alarms = integer(0)))
}
