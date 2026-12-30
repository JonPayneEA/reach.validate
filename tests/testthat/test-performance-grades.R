# Peaks as compare_peaks() returns them, with the errors asked for.
peaks_of <- function(error_pct = 0, timing_h = 0, volume = 0, obs = 100, error = NULL) {
  error <- if (is.null(error)) obs * error_pct / 100 else error
  d <- data.frame(obs = obs, sim = obs + error, error = error, error_pct = 100 * error / obs,
                  timing_h = timing_h, volume_error_pct = volume)
  cbind(time = as.POSIXct("2020-01-01", tz = "UTC") + 86400 * 10 * seq_len(nrow(d)), d)
}
all_grades <- c("Very High", "High", "Moderate", "Low", "Very Low")

test_that("flow, timing and volume are graded by the standards' limits, either way", {
  g <- grade_peaks(peaks_of(error_pct = c(5, -15, 25, -35, 45),
                            timing_h = c(0.25, -0.5, 0.75, -1, 1.25),
                            volume = c(-10, 20, -30, 40, -40.1)), "flow")
  expect_identical(as.character(g$peak_grade), all_grades)
  expect_identical(as.character(g$timing_grade), all_grades)
  expect_identical(as.character(g$volume_grade), all_grades)
  expect_true(g$peak_grade[1] > g$peak_grade[5])
})

test_that("level is graded in millimetres, and has no volume", {
  g <- grade_peaks(peaks_of(obs = 2, error = c(0.05, -0.15, 0.25, -0.35, 0.45)), "level")
  expect_identical(as.character(g$peak_grade), all_grades)
  expect_true(all(is.na(g$volume_grade)))
  expect_identical(performance_summary(g)$measure, c("size", "timing"))
})

test_that("an error on a limit is within it, however it rounds", {
  # 1.1 - 1 is a hair above 0.1 in binary, so 100 mm would fail a plain comparison.
  expect_gt(1000 * (1.1 - 1), 100)
  g <- grade_peaks(peaks_of(obs = 1, error = 1.1 - 1), "level")
  expect_identical(as.character(g$peak_grade), "Very High")
  expect_identical(as.character(grade_peaks(peaks_of(obs = 1, error = 0.101), "level")$peak_grade),
                   "High")
})

test_that("a flood the model has no peak for is Very Low for time; missing data have no grade", {
  none <- peaks_of(error_pct = -50, timing_h = NA)
  missing <- peaks_of(error_pct = NA, timing_h = NA, volume = NA)
  g <- grade_peaks(rbind(none, missing), "flow")
  expect_identical(as.character(g$timing_grade), c("Very Low", NA))
  expect_identical(as.character(g$peak_grade), c("Very Low", NA))
  s <- performance_summary(g)
  expect_identical(s$not_graded, c(1L, 1L, 1L))
})

test_that("an excluded peak keeps its row and its reason, and does not count", {
  p <- peaks_of(error_pct = c(0, 90, 0), timing_h = 0)
  out <- data.frame(from = p$time[2] - 3600, to = p$time[2], reason = "snowmelt")
  g <- grade_peaks(p, "flow", exclude = out)
  expect_identical(g$excluded, c(NA, "snowmelt", NA))
  expect_true(is.na(g$peak_grade[2]))
  s <- performance_summary(g)
  expect_identical(s$events, c(2L, 2L, 2L))
  expect_equal(s$moderate_or_better_pct, c(100, 100, 100))
  out$reason <- ""
  expect_error(grade_peaks(p, "flow", exclude = out), "a reason")
})

test_that("the share of Moderate or better is set against the target", {
  # Of five peaks, sizes 4 of 5 pass, 80%; times 3 of 5, 60%.
  p <- peaks_of(error_pct = c(5, 15, 25, 30, 35), timing_h = c(0, 0.5, 0.75, 1, 2))
  g <- grade_peaks(p, "flow")
  s <- performance_summary(g)
  expect_equal(s$moderate_or_better_pct, c(80, 60, 100))
  expect_identical(s$meets, c(TRUE, FALSE, TRUE))
  expect_identical(unlist(s[1, 3:7], use.names = FALSE), c(1L, 1L, 2L, 1L, 0L))
  lower <- performance_standards(share_pct = 60)
  expect_identical(performance_summary(g, lower)$meets, c(TRUE, TRUE, TRUE))
  expect_identical(nrow(performance_summary(g[0, ])), 0L)
})

test_that("a project's own limits are used, and named as changed", {
  own <- performance_standards(timing_min = c(30, 60, 90, 120))
  expect_identical(own$changed, "timing_min")
  expect_identical(performance_standards()$changed, character(0))
  g <- grade_peaks(peaks_of(timing_h = 1), "flow", own)
  expect_identical(as.character(g$timing_grade), "High")
  expect_output(print(own), "Changed from the usual: timing_min")
  expect_identical(as.data.frame(own)$timing_min, c(30, 60, 90, 120))
})

test_that("wrong limits and inputs are refused", {
  expect_error(performance_standards(flow_pct = c(10, 20, 30)), "four increasing")
  expect_error(performance_standards(level_mm = c(100, 300, 200, 400)), "four increasing")
  expect_error(performance_standards(share_pct = 0), "percentage")
  expect_error(grade_peaks(data.frame(a = 1), "flow"), "compare_peaks")
  expect_error(grade_peaks(peaks_of(), "stage"), "flow")
  expect_error(performance_summary(peaks_of()), "grade_peaks")
})

test_that("peaks from compare_peaks() are graded", {
  time <- as.POSIXct("2020-01-01", tz = "UTC") + 3600 * 0:9
  obs <- c(1, 2, 5, 10, 6, 4, 3, 2, 1, 1)
  sim <- c(1, 1, 2, 5, 9, 6, 4, 3, 2, 1)
  g <- grade_peaks(compare_peaks(time, obs, sim, n = 1, window_h = 3), "flow")
  # 9 against 10 is 10% low; the peak is an hour late.
  expect_identical(as.character(g$peak_grade), "Very High")
  expect_identical(as.character(g$timing_grade), "Low")
  # A run still rising at the end of the window has no peak in it.
  g <- grade_peaks(compare_peaks(time, obs, seq_along(obs), n = 1, window_h = 3), "flow")
  expect_identical(as.character(g$timing_grade), "Very Low")
  expect_identical(nrow(grade_peaks(compare_peaks(time, rep(NA_real_, 10), sim), "flow")), 0L)
})
