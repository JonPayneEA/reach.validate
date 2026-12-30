# ============================================================ #
# Tool:         test-compare-crossings
# Description:  Tests for compare_crossings(), grade_crossings() and crossing_summary()
# Flode Module: reach.validate
# Author:       Forecasting and Warning Team
# Created:      2026-12-30
# Tier:         TBC
# Inputs:       None
# Outputs:      Test results
# Dependencies: testthat
# ============================================================ #

start <- as.POSIXct("2020-01-01", tz = "UTC")
hourly <- function(n) start + 3600 * (seq_len(n) - 1)

# A river at 1 with floods that go 3, 7, 9, 7, 3, the 3 at the hours given. It rises to 5 halfway
# from the 3 to the 7: half an hour after.
river <- function(n, at, base = 1) {
  x <- rep(base, n)
  for (h in at) x[h + 1:5] <- c(3, 7, 9, 7, 3)
  x
}

test_that("the time of a crossing is found between the readings", {
  # The model rises from 1 to 9 in the hour from 21: it is at 5 half way, 21:30. The river was at
  # 20:30. For 6, the river is three quarters of the way, 20:45, and the model five eighths,
  # 21:37:30.
  obs <- river(100, 20)
  sim <- rep(1, 100)
  sim[23:25] <- 9
  x <- compare_crossings(hourly(100), obs, sim, c(alert = 5, warning = 6))
  expect_identical(x$threshold, c("alert", "warning"))
  expect_equal(x$time, start + 3600 * c(20.5, 20.75))
  expect_equal(x$sim_time, start + 3600 * c(21.5, 21.625))
  expect_equal(x$timing_h, c(1, 0.875))
  expect_identical(x$outcome, c("matched", "matched"))
  expect_identical(attr(x$time, "tzone"), "UTC")
})

test_that("a missed flood, a false alarm and a model already above are told apart", {
  obs <- river(400, c(50, 200))
  # The model has a flood of its own at 300, none at 50, and is at 6 from 100 to 250.
  sim <- river(400, 300)
  sim[101:251] <- 6
  x <- compare_crossings(hourly(400), obs, sim, c(alert = 5))
  # Its rise at 100 is a false alarm too.
  expect_identical(x$outcome, c("missed", "false alarm", "already above", "false alarm"))
  expect_equal(x$time[4], start + 3600 * 300.5)
  expect_true(all(is.na(x$timing_h)))
  expect_identical(is.na(x$sim_time), c(TRUE, FALSE, TRUE, FALSE))
})

test_that("flow that hovers about the line counts once", {
  x <- rep(1, 200)
  x[c(50, 60, 70, 110)] <- 6
  n <- function(apart) nrow(compare_crossings(hourly(200), x, x, c(a = 5), apart_h = apart))
  # The readings above the line are 10, 10 and 40 hours apart.
  expect_identical(n(24), 2L)
  expect_identical(n(10), 4L)
  expect_identical(n(41), 1L)
})

test_that("each of the model's crossings is used once, by the nearest of the river's", {
  # The river crosses at 50.5 and 80.5; the model at 78.5 alone, within 40 hours of both.
  x <- compare_crossings(hourly(200), river(200, c(50, 80)), river(200, 78), c(a = 5),
                         window_h = 40, apart_h = 20)
  expect_identical(x$outcome, c("missed", "matched"))
  expect_equal(x$timing_h, c(NA, -2))
})

test_that("missing values leave the outcome unknown, and a rise in a gap is no crossing", {
  obs <- river(100, 50)
  gone <- replace(rep(1, 100), 55, NA)
  expect_identical(compare_crossings(hourly(100), obs, gone, c(a = 5))$outcome, NA_character_)
  # The river is not known to be below for a false alarm.
  expect_identical(nrow(compare_crossings(hourly(100), gone, obs, c(a = 5))), 0L)
  # The reading before the rise is missing, or its row is.
  expect_identical(nrow(compare_crossings(hourly(100), replace(obs, 51, NA), obs, c(a = 5))), 0L)
  expect_identical(nrow(compare_crossings(hourly(100)[-51], obs[-51], obs[-51], c(a = 5))), 0L)
  # A record that begins above the line did not rise to it.
  expect_identical(nrow(compare_crossings(hourly(30), rep(9, 30), rep(9, 30), c(a = 5))), 0L)
  # The model is known, but the record ends within the window.
  expect_identical(compare_crossings(hourly(56), obs[1:56], rep(1, 56), c(a = 5))$outcome,
                   NA_character_)
})

test_that("crossings are graded for time, and one missed is Very Low", {
  x <- data.frame(threshold = "a", value = 5, time = start + 86400 * 1:9, sim_time = start,
                  timing_h = c(0.25, -0.5, 0.75, 1, 1.01, NA, NA, NA, NA),
                  outcome = c(rep("matched", 5), "missed", "already above", "false alarm", NA))
  g <- grade_crossings(x)
  expect_identical(as.character(g$timing_grade),
                   c("Very High", "High", "Moderate", "Low", rep("Very Low", 3), NA, NA))
  s <- crossing_summary(g)
  # Three of seven are Moderate or better.
  expect_equal(s$moderate_or_better_pct, 300 / 7)
  expect_identical(unlist(s[c("events", "very_low", "not_graded", "missed", "already_above",
                              "false_alarms")], use.names = FALSE), c(7L, 3L, 1L, 1L, 1L, 1L))
  expect_false(s$meets)
  expect_true(crossing_summary(g, performance_standards(share_pct = 42))$meets)
  own <- performance_standards(timing_min = c(60, 120, 180, 240))
  expect_identical(as.character(grade_crossings(x, own)$timing_grade[4:5]), c("Very High", "High"))
})

test_that("an excluded crossing is listed and not counted", {
  x <- data.frame(threshold = "a", value = 5, time = start + 86400 * 1:3, sim_time = start,
                  timing_h = c(0, NA, NA), outcome = c("matched", "missed", "false alarm"))
  why <- data.frame(from = start + 86400 * 1.5, to = start + 86400 * 4, reason = "snowmelt")
  g <- grade_crossings(x, exclude = why)
  expect_identical(g$excluded, c(NA, "snowmelt", "snowmelt"))
  s <- crossing_summary(g)
  expect_identical(c(s$events, s$not_graded, s$missed, s$false_alarms), c(1L, 1L, 0L, 0L))
  expect_true(s$meets)
  expect_error(grade_crossings(x, exclude = data.frame(from = start)), "grade_crossings: `exclude`")
})

test_that("no crossing gives an empty table with the same columns", {
  none <- compare_crossings(hourly(50), rep(1, 50), rep(1, 50), c(a = 5))
  some <- compare_crossings(hourly(50), river(50, 20), river(50, 20), c(a = 5))
  expect_identical(nrow(none), 0L)
  expect_identical(names(none), names(some))
  expect_s3_class(none$time, "POSIXct")
  s <- crossing_summary(grade_crossings(none))
  expect_identical(nrow(s), 0L)
  expect_identical(names(s), names(crossing_summary(grade_crossings(some))))
})

test_that("what is not a threshold or a series is refused", {
  x <- rep(1, 10)
  expect_error(compare_crossings(hourly(10), x, x, 5), "each with a name")
  expect_error(compare_crossings(hourly(10), x, x, c(a = 5, a = 6)), "each with a name")
  expect_error(compare_crossings(hourly(10), x, x[-1], c(a = 5)), "one for each time")
  expect_error(compare_crossings(1:10, x, x, c(a = 5)), "POSIXct")
  expect_error(compare_crossings(hourly(10), x, x, c(a = 5), window_h = 0), "hours above 0")
  expect_error(grade_crossings(data.frame(a = 1)), "from compare_crossings")
  expect_error(crossing_summary(data.frame(a = 1)), "from grade_crossings")
})
