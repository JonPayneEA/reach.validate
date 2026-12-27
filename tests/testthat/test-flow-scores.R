test_that("a perfect simulation scores 1, 1 and 0", {
  obs <- c(1, 2, 3, 4, 5)
  expect_equal(gof_metrics(obs, obs), c(nse = 1, kge = 1, pbias = 0))
})

test_that("nse() by hand", {
  # Squared errors 0, 0, 1; squares about the mean of 2: 1 + 0 + 1. So 1 - 1 / 2.
  expect_equal(nse(c(1, 2, 3), c(1, 2, 4)), 0.5)
  # The observed mean as the simulation scores 0
  expect_equal(nse(c(1, 2, 3, 4, 5), rep(3, 5)), 0)
  expect_true(is.na(nse(c(2, 2), c(1, 3))))
})

test_that("kge() uses the ratio of the coefficients of variation", {
  # Doubled flow: r = 1, means' ratio 2, coefficients of variation equal. 1 - sqrt(1) = 0.
  # With the ratio of standard deviations, also 2, it would be 1 - sqrt(2).
  expect_equal(kge(c(1, 2, 3), c(2, 4, 6)), 0)
  expect_true(is.na(kge(c(2, 2), c(1, 3))))
  expect_true(is.na(kge(c(-1, 1), c(1, 3))))
})

test_that("pbias() is positive when the simulation is too high", {
  expect_equal(pbias(c(1, 2, 3), c(1, 2, 6)), 50)
  expect_equal(pbias(c(1, 2, 3), c(1, 2, 0)), -50)
  expect_true(is.na(pbias(c(0, 0), c(1, 1))))
})

test_that("far() is the share of alarms that were false", {
  expect_equal(far(c(TRUE, TRUE, FALSE), c(TRUE, TRUE, FALSE)), 0)
  expect_equal(far(c(0, 1, 0, 1), c(1, 1, 1, 0)), 2 / 3)
  expect_true(is.na(far(c(TRUE, FALSE), c(FALSE, FALSE))))
  expect_error(far(c(1, 2), c(1, 0)), "1 and 0")
  expect_error(far(TRUE, c(TRUE, FALSE)), "same length")
})

test_that("pairs with a missing value are left out, and the warm-up with them", {
  # Leaves 1, 3 against 1, 4: 1 - 1 / 2
  expect_equal(nse(c(1, NA, 3, 5), c(1, 2, 4, NA)), 0.5)
  # Without the first step this is the example worked above
  expect_equal(gof_metrics(c(9, 1, 2, 3), c(0, 1, 2, 4), warmup = 1)[["nse"]], 0.5)
})

test_that("unusable input stops with the reason", {
  expect_error(nse(1:3, 1:2), "same length")
  expect_error(kge(c(1, NA), c(1, 2)), "fewer than 2")
  expect_error(pbias("a", 1), "numeric")
  expect_error(gof_metrics(1:3, 1:3, warmup = 3), "warmup")
})
