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

test_that("autoplot() draws the same three charts as plot()", {
  grDevices::pdf(NULL)
  on.exit(grDevices::dev.off())
  set.seed(1)
  truth <- stats::rgamma(80, 2)
  ens <- truth * matrix(exp(stats::rnorm(800, 0, 0.3)), 80, 10)
  s <- ensemble_scores(ens, truth, lead_h = rep(1:4, 20), thresholds = c(high = 2))
  for (type in c("crps", "rank", "reliability")) {
    g <- ggplot2::autoplot(s, type = type)
    expect_s3_class(g, "ggplot")
    expect_silent(ggplot2::ggplotGrob(g))
  }
  ranks <- ggplot2::autoplot(s, type = "rank")
  # Four leads, each with the shares of 11 ranks, which add up to one.
  expect_equal(as.numeric(tapply(ranks$data$share, ranks$data$panel, sum)), rep(1, 4))
  expect_equal(nrow(ranks$data), 44L)
  one <- ensemble_scores(ens, truth)
  expect_silent(ggplot2::ggplotGrob(ggplot2::autoplot(one)))
  expect_equal(nrow(ggplot2::ggplot_build(ggplot2::autoplot(one, type = "rank"))$layout$layout), 1L)
  expect_error(ggplot2::autoplot(one, type = "reliability"), "needs thresholds")
})
