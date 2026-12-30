# ============================================================ #
# Tool:         performance_grades
# Description:  Each flood peak graded against the performance standards, and the share that pass
# Flode Module: reach.validate
# Author:       Forecasting and Warning Team
# Created:      2026-12-30
# Tier:         TBC
# Inputs:       The peaks from compare_peaks()
# Outputs:      The peaks with a grade for size, time and volume; the count and share of each grade
# Dependencies: None
# ============================================================ #

.grade_names <- c("Very High", "High", "Moderate", "Low", "Very Low")

#' Performance standards for forecast models
#'
#' The largest error a flood peak may have for each grade. The defaults are the forecast modelling
#' team's own. An error beyond the last limit is Very Low.
#'
#' | Grade | Peak level | Timing | Peak flow | Volume |
#' |---|---|---|---|---|
#' | Very High | 100 mm | 15 minutes | 10% | 10% |
#' | High | 200 mm | 30 minutes | 20% | 20% |
#' | Moderate | 300 mm | 45 minutes | 30% | 30% |
#' | Low | 400 mm | 60 minutes | 40% | 40% |
#'
#' Each is an error either way. A project may agree others: give them here, and `changed` says which
#' differ.
#'
#' @param level_mm,timing_min,flow_pct,volume_pct The limits for Very High, High, Moderate and Low:
#'   four increasing numbers.
#' @param share_pct The share of events that should be graded Moderate or better, as a percentage.
#' @return A `flode_performance_standards` list: `limits`, a data frame with a row for each grade;
#'   `share_pct`; and `changed`, the names of the arguments that are not at their default.
#'   `as.data.frame()` gives the limits.
#' @seealso [grade_peaks()], [performance_summary()]
#' @export
#' @examples
#' performance_standards()
#' performance_standards(timing_min = c(30, 60, 90, 120))
performance_standards <- function(level_mm = c(100, 200, 300, 400),
                                  timing_min = c(15, 30, 45, 60),
                                  flow_pct = c(10, 20, 30, 40),
                                  volume_pct = c(10, 20, 30, 40), share_pct = 80) {
  given <- list(level_mm = level_mm, timing_min = timing_min, flow_pct = flow_pct,
                volume_pct = volume_pct)
  for (what in names(given)) {
    x <- given[[what]]
    .check(is.numeric(x) && length(x) == 4L && all(is.finite(x)) && x[1L] > 0 &&
             all(diff(x) > 0),
           paste0("performance_standards: `", what, "` must be four increasing numbers above 0, ",
                  "for Very High, High, Moderate and Low."))
  }
  .check(is.numeric(share_pct) && length(share_pct) == 1L && is.finite(share_pct) &&
           share_pct > 0 && share_pct <= 100,
         "performance_standards: `share_pct` must be a percentage above 0 and no more than 100.")
  given$share_pct <- share_pct
  usual <- lapply(formals(performance_standards), eval)
  changed <- names(given)[!mapply(function(x, y) isTRUE(all.equal(as.numeric(x), y)),
                                  given, usual[names(given)])]
  limits <- data.frame(grade = .grade_names[1:4], lapply(given[1:4], as.numeric))
  structure(list(limits = limits, share_pct = share_pct, changed = changed),
            class = "flode_performance_standards")
}

#' @export
print.flode_performance_standards <- function(x, ...) {
  cat("Performance standards: the largest error for each grade\n")
  print(x$limits, row.names = FALSE)
  cat(sprintf("%g%% of events should be Moderate or better.\n", x$share_pct))
  if (length(x$changed)) cat("Changed from the usual:", paste(x$changed, collapse = ", "), "\n")
  invisible(x)
}

#' @export
as.data.frame.flode_performance_standards <- function(x, ...) x$limits

# The grade of each error against its four limits, as an ordered factor. An error that lands on a
# limit is within it, however the subtraction rounded.
.grade <- function(error, limits) {
  above <- findInterval(abs(error) * (1 - 1e-9), limits, left.open = TRUE)
  factor(.grade_names[above + 1L], levels = rev(.grade_names), ordered = TRUE)
}

#' Grade flood peaks against the performance standards
#'
#' Grades the size, time and volume of each peak that [compare_peaks()] found. They are graded
#' apart: the standards do not say how to make one grade of the three.
#'
#' Where the model has flow or level but no peak of its own near the observed one, the time is
#' graded Very Low. A model that misses a flood would otherwise score better than one that is
#' late. This supposes that [compare_peaks()] looked further than the last limit for timing, as
#' its 12 hours does. Where the model has values missing near the peak nothing is known, and the
#' grades are `NA`.
#'
#' The standards leave out the warm-up, bad data and processes the model does not have, such as
#' snowmelt. Give those periods as `exclude`: a peak within one stays in the table with the reason,
#' and has no grades.
#'
#' @param peaks The data frame from [compare_peaks()].
#' @param record `"flow"`, in m3/s, or `"level"`, in m. It has no default, as the two are held to
#'   different limits. Level has no volume.
#' @param standards The limits, from [performance_standards()].
#' @param exclude `NULL`, or a data frame of periods to leave out: `from` and `to` (times, both
#'   included) and `reason`.
#' @return `peaks` with four columns more: `peak_grade`, `timing_grade` and `volume_grade`, ordered
#'   factors from Very Low to Very High, and `excluded`, the reason a peak is not graded or `NA`.
#' @seealso [performance_summary()] for the share that pass; [grade_crossings()] for
#'   threshold crossings
#' @export
#' @examples
#' time <- as.POSIXct("2020-01-01", tz = "UTC") + 3600 * 0:9
#' obs <- c(1, 2, 5, 10, 6, 4, 3, 2, 1, 1)
#' sim <- c(1, 1, 2, 5, 9, 6, 4, 3, 2, 1)
#' # 10% low and an hour late: Very High for size and Low for time
#' grade_peaks(compare_peaks(time, obs, sim, n = 1, window_h = 3), "flow")
grade_peaks <- function(peaks, record, standards = performance_standards(), exclude = NULL) {
  needed <- c("time", "sim", "error", "error_pct", "timing_h", "volume_error_pct")
  .check(is.data.frame(peaks) && all(needed %in% names(peaks)),
         "grade_peaks: `peaks` must be a data frame from compare_peaks().")
  .check(is.character(record) && length(record) == 1L && record %in% c("flow", "level"),
         "grade_peaks: `record` must be \"flow\" or \"level\".")
  .check(inherits(standards, "flode_performance_standards"),
         "grade_peaks: `standards` must come from performance_standards().")
  limits <- standards$limits
  size <- if (record == "level") {
    .grade(1000 * peaks$error, limits$level_mm)
  } else {
    .grade(peaks$error_pct, limits$flow_pct)
  }
  timing <- .grade(60 * peaks$timing_h, limits$timing_min)
  timing[is.na(peaks$timing_h) & !is.na(peaks$sim)] <- "Very Low"
  volume <- .grade(if (record == "level") rep(NA_real_, nrow(peaks)) else peaks$volume_error_pct,
                   limits$volume_pct)
  why <- .why_excluded(peaks$time, exclude)
  size[!is.na(why)] <- NA
  timing[!is.na(why)] <- NA
  volume[!is.na(why)] <- NA
  peaks$peak_grade <- size
  peaks$timing_grade <- timing
  peaks$volume_grade <- volume
  peaks$excluded <- why
  peaks
}

# Why each time is left out: the reason of the first period it is in, or NA.
.why_excluded <- function(time, periods, who = "grade_peaks") {
  why <- rep(NA_character_, length(time))
  if (is.null(periods)) return(why)
  .check(is.data.frame(periods) && all(c("from", "to", "reason") %in% names(periods)) &&
           inherits(periods$from, "POSIXct") && inherits(periods$to, "POSIXct") &&
           !anyNA(periods$from) && !anyNA(periods$to) && all(periods$from <= periods$to) &&
           !anyNA(periods$reason) && all(nzchar(as.character(periods$reason))),
         paste0(who, ": `exclude` needs from and to, POSIXct times in order, and a reason for ",
                "each period."))
  for (k in seq_len(nrow(periods))) {
    why[is.na(why) & time >= periods$from[k] & time <= periods$to[k]] <-
      as.character(periods$reason[k])
  }
  why
}

# How many of each grade, and whether enough are Moderate or better: one row.
.grade_counts <- function(grade, standards) {
  grade <- as.character(grade)
  n <- vapply(.grade_names, function(g) sum(grade %in% g), integer(1L), USE.NAMES = FALSE)
  share <- if (sum(n)) 100 * sum(n[1:3]) / sum(n) else NA_real_
  data.frame(events = sum(n), very_high = n[1L], high = n[2L], moderate = n[3L], low = n[4L],
             very_low = n[5L], moderate_or_better_pct = share,
             meets = share >= standards$share_pct - 1e-9, not_graded = length(grade) - sum(n))
}

#' The share of flood peaks that meet the performance standards
#'
#' Counts the grades from [grade_peaks()] for size, time and volume, and sets the share graded
#' Moderate or better against the share the standards ask for.
#'
#' With few events the share moves in large steps: of five events, one is 20%. Read it with
#' `events`.
#'
#' @param graded The data frame from [grade_peaks()].
#' @param standards The standards the peaks were graded by.
#' @return A data frame with a row for size, time and volume, without any that has no grade at all:
#'   `measure`; `events`, the number graded; `very_high` to `very_low`, how many of each;
#'   `moderate_or_better_pct`; `meets`, `TRUE` where that is at least `standards$share_pct`; and
#'   `not_graded`, the peaks left without a grade, for missing data or because they were excluded.
#' @seealso [performance_standards()]
#' @export
#' @examples
#' time <- as.POSIXct("2020-01-01", tz = "UTC") + 3600 * 0:9
#' obs <- c(1, 2, 5, 10, 6, 4, 3, 2, 1, 1)
#' sim <- c(1, 1, 2, 5, 9, 6, 4, 3, 2, 1)
#' performance_summary(grade_peaks(compare_peaks(time, obs, sim, n = 1, window_h = 3), "flow"))
performance_summary <- function(graded, standards = performance_standards()) {
  columns <- c(size = "peak_grade", timing = "timing_grade", volume = "volume_grade")
  .check(is.data.frame(graded) && all(columns %in% names(graded)),
         "performance_summary: `graded` must be a data frame from grade_peaks().")
  .check(inherits(standards, "flode_performance_standards"),
         "performance_summary: `standards` must come from performance_standards().")
  rows <- lapply(names(columns), function(measure) {
    cbind(data.frame(measure = measure), .grade_counts(graded[[columns[[measure]]]], standards))
  })
  out <- do.call(rbind, rows)
  out <- out[out$events > 0L, ]
  rownames(out) <- NULL
  out
}
