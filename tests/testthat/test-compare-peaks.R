hourly <- function(n) as.POSIXct("2020-01-01", tz = "UTC") + 3600 * (seq_len(n) - 1)

test_that("a peak's height, time and volume are compared", {
  obs <- c(1, 2, 5, 10, 6, 4, 3, 2, 1, 1)
  sim <- c(1, 1, 2, 5, 9, 6, 4, 3, 2, 1)
  got <- compare_peaks(hourly(10), obs, sim, n = 1, window_h = 3, volume_h = 1)
  expect_equal(got$obs, 10)
  expect_equal(got$sim, 9)
  expect_equal(got$error, -1)
  expect_equal(got$error_pct, -10)
  expect_equal(got$timing_h, 1)
  # Steps 3 to 5: 2 + 5 + 9 = 16 against 5 + 10 + 6 = 21.
  expect_equal(got$volume_error_pct, 100 * (16 - 21) / 21)
  expect_true(is.na(compare_peaks(hourly(10), obs, sim, n = 1)$volume_error_pct))
})

test_that("a simulation still rising at the window's edge has no timing", {
  obs <- c(1, 1, 5, 1, 1, 1, 1)
  sim <- 1:7
  got <- compare_peaks(hourly(7), obs, sim, n = 1, window_h = 2)
  expect_equal(got$sim, 5)
  expect_true(is.na(got$timing_h))
})

test_that("peaks are apart, above the threshold and only where there is a simulation", {
  obs <- rep(1, 400)
  obs[c(50, 60, 200, 350)] <- c(8, 7, 5, 20)
  sim <- rep(1, 400)
  sim[301:400] <- NA                             # the highest is after the run ends
  got <- compare_peaks(hourly(400), obs, sim)
  # 60 is 10 hours from 50. The rest are at 1, 120 hours from both 50 and 200 or more: none is
  # above the threshold below.
  expect_equal(got$obs[1:2], c(8, 5))
  expect_equal(compare_peaks(hourly(400), obs, sim, threshold = 5)$obs, c(8, 5))
  expect_equal(compare_peaks(hourly(400), obs, sim, threshold = 5, apart_h = 10)$obs, c(8, 7, 5))
  none <- compare_peaks(hourly(400), obs, sim, threshold = 50)
  expect_equal(nrow(none), 0)
  expect_named(none, names(got))
  # A gap in the simulation near a peak leaves it blank.
  sim[205] <- NA
  got <- compare_peaks(hourly(400), obs, sim, threshold = 5)
  expect_equal(is.na(got$sim), c(FALSE, TRUE))
})

test_that("bad arguments are refused in words", {
  t <- hourly(3)
  expect_error(compare_peaks(rev(t), 1:3, 1:3), "increasing")
  expect_error(compare_peaks(t, 1:3, 1:2), "one for each time")
  expect_error(compare_peaks(t, 1:3, 1:3, threshold = "a"), "threshold")
  expect_error(compare_peaks(t, 1:3, 1:3, n = 0), "`n`")
  expect_error(compare_peaks(t, 1:3, 1:3, window_h = -1), "hours")
})
