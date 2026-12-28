# ============================================================ #
# Tool:         test_style
# Description:  The chart style: colours from reach.viz only, and charts that draw what they are given
# Flode Module: reach.validate
# Author:       Jonathan Payne
# Created:      2026-12-28
# Tier:         TBC
# Inputs:       Small made-up data
# Outputs:      testthat expectations
# Dependencies: testthat, reach.viz
# ============================================================ #

test_that("no colour is written outside the style file", {
  folder <- testthat::test_path("..", "..", "R")
  skip_if_not(file.exists(file.path(folder, "style.R")), "the source is not here")
  files <- setdiff(list.files(folder, "[.]R$"), "style.R")
  code <- unlist(lapply(file.path(folder, files), readLines, encoding = "UTF-8"))
  found <- grep("#[0-9A-Fa-f]{6}\\b|[\"']gr[ea]y[0-9]*[\"']|steelblue|darkred|theme_(bw|minimal|void)",
                code, value = TRUE)
  expect_equal(found, character(0))
})

test_that("the plots leave the page's settings as they found them", {
  grDevices::pdf(NULL)
  on.exit(grDevices::dev.off())
  set.seed(1)
  truth <- stats::rgamma(80, 2)
  ens <- truth * matrix(exp(stats::rnorm(800, 0, 0.3)), 80, 10)
  s <- ensemble_scores(ens, truth, lead_h = rep(1:4, 20), thresholds = c(high = 2))
  before <- graphics::par(c("mar", "las", "bty", "mfrow"))
  for (type in c("crps", "rank", "reliability")) {
    expect_silent(plot(s, type = type))
    expect_equal(graphics::par(c("mar", "las", "bty", "mfrow")), before)
  }
  # One lead time is one point and one panel.
  one <- ensemble_scores(ens, truth)
  expect_silent(plot(one))
  expect_silent(plot(one, type = "rank"))
})
