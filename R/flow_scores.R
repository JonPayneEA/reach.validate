# ============================================================ #
# Tool:         flow_scores
# Description:  Scores of simulated flow against observed: Nash-Sutcliffe and Kling-Gupta
#               efficiency, percent bias and the false alarm ratio
# Flode Module: reach.validate
# Author:       Forecasting and Warning Team
# Created:      2026-02-01
# Modified:     2026-12-27 - Moved from reach.hydro
# Tier:         TBC
# Inputs:       Observed and simulated flow, or threshold exceedances, of equal length
# Outputs:      One number for each score
# Dependencies: stats
# ============================================================ #

# The pairs with both values present.
.score_pairs <- function(obs, sim, score) {
  .check(is.numeric(obs) && is.numeric(sim), sprintf("%s: `obs` and `sim` must be numeric.", score))
  .check(length(obs) == length(sim),
         sprintf("%s: `obs` and `sim` must be the same length.", score))
  both <- !is.na(obs) & !is.na(sim)
  .check(sum(both) >= 2L, sprintf("%s: fewer than 2 non-NA pairs.", score))
  list(obs = obs[both], sim = sim[both])
}

#' Nash-Sutcliffe efficiency
#'
#' `1 - sum((obs - sim)^2) / sum((obs - mean(obs))^2)`: 1 is a perfect fit and 0 is no better
#' than the mean observed flow. Pairs with a missing value are left out.
#'
#' @param obs Observed flow, in any unit.
#' @param sim Simulated flow, in the same unit and of the same length.
#' @return One number, or `NA` where the observed flow never varies.
#' @references Nash and Sutcliffe (1970), J. Hydrol. 10(3), 282-290.
#' @examples
#' nse(obs = c(1, 2, 3), sim = c(1, 2, 4))  # 0.5
#' @seealso [kge()], [pbias()], [gof_metrics()]
#' @export
nse <- function(obs, sim) {
  d <- .score_pairs(obs, sim, "nse")
  spread <- sum((d$obs - mean(d$obs))^2)
  if (spread == 0) return(NA_real_)
  1 - sum((d$obs - d$sim)^2) / spread
}

#' Kling-Gupta efficiency
#'
#' `1 - sqrt((r - 1)^2 + (alpha - 1)^2 + (beta - 1)^2)`, from the correlation `r`, the ratio of
#' the standard deviations `alpha` and the ratio of the means `beta`. 1 is a perfect fit. This is
#' the 2009 form, which `reach.hydro` calibrates and scores with.
#'
#' The 2012 form uses the ratio of the coefficients of variation in place of `alpha`. The two
#' differ wherever the mean flow is biased, so say which one a figure is when you quote it.
#'
#' @inheritParams nse
#' @param form `"2009"` for Gupta and others, or `"2012"` for Kling and others.
#' @return One number, or `NA` where the observed mean is zero or either flow never varies.
#' @references Gupta, Kling, Yilmaz and Martinez (2009), J. Hydrol. 377(1-2), 80-91. Kling,
#'   Fuchs and Paulin (2012), J. Hydrol. 424-425, 264-277.
#' @examples
#' kge(obs = c(1, 2, 3), sim = c(2, 4, 6))  # 1 - sqrt(2): mean and spread are both doubled
#' kge(obs = c(1, 2, 3), sim = c(2, 4, 6), form = "2012")  # 0: only the mean counts as wrong
#' @seealso [nse()], [pbias()], [gof_metrics()]
#' @export
kge <- function(obs, sim, form = c("2009", "2012")) {
  form <- match.arg(form)
  d <- .score_pairs(obs, sim, "kge")
  mean_obs <- mean(d$obs)
  mean_sim <- mean(d$sim)
  if (mean_obs == 0) return(NA_real_)
  sd_obs <- stats::sd(d$obs)
  sd_sim <- stats::sd(d$sim)
  if (sd_obs == 0 || sd_sim == 0) return(NA_real_)
  r <- stats::cor(d$obs, d$sim)
  beta <- mean_sim / mean_obs
  spread <- if (form == "2009") {
    sd_sim / sd_obs
  } else {
    (sd_sim / max(mean_sim, 1e-12)) / (sd_obs / mean_obs)
  }
  1 - sqrt((r - 1)^2 + (spread - 1)^2 + (beta - 1)^2)
}

#' Percent bias
#'
#' `100 * sum(sim - obs) / sum(obs)`.
#'
#' @inheritParams nse
#' @return Percent: above 0 where the simulated flow is too high, below 0 where it is too low.
#'   `NA` where the observed flow sums to zero.
#' @examples
#' pbias(obs = c(1, 2, 3), sim = c(1, 2, 6))  # 50
#' @seealso [nse()], [kge()], [gof_metrics()]
#' @export
pbias <- function(obs, sim) {
  d <- .score_pairs(obs, sim, "pbias")
  total <- sum(d$obs)
  if (total == 0) return(NA_real_)
  100 * sum(d$sim - d$obs) / total
}

#' False alarm ratio
#'
#' The share of simulated threshold exceedances that did not happen.
#'
#' @param obs_exceed Whether the observed flow was above the threshold: `TRUE` and `FALSE`, or
#'   1 and 0.
#' @param sim_exceed Whether the simulated flow was, of the same length.
#' @return A number from 0 to 1, or `NA` where the simulation never exceeds the threshold.
#' @references WMO (2008), Forecast Verification: Issues, Methods and FAQ.
#' @examples
#' far(obs_exceed = c(TRUE, FALSE), sim_exceed = c(TRUE, TRUE))  # 0.5
#' @export
far <- function(obs_exceed, sim_exceed) {
  flag <- function(x) is.logical(x) || (is.numeric(x) && all(x %in% c(0, 1, NA)))
  .check(flag(obs_exceed) && flag(sim_exceed),
         "far: `obs_exceed` and `sim_exceed` must be TRUE and FALSE, or 1 and 0.")
  .check(length(obs_exceed) == length(sim_exceed),
         "far: `obs_exceed` and `sim_exceed` must be the same length.")
  hits <- sum(obs_exceed & sim_exceed, na.rm = TRUE)
  false_alarms <- sum(!obs_exceed & sim_exceed, na.rm = TRUE)
  if (hits + false_alarms == 0L) return(NA_real_)
  false_alarms / (hits + false_alarms)
}

#' Efficiency and bias together
#'
#' @inheritParams nse
#' @param warmup How many steps to leave out at the start.
#' @return `nse`, `kge` (the 2009 form) and `pbias`, as a named vector.
#' @examples
#' gof_metrics(obs = c(9, 1, 2, 3), sim = c(0, 1, 2, 4), warmup = 1)
#' @seealso [nse()], [kge()], [pbias()]
#' @export
gof_metrics <- function(obs, sim, warmup = 0L) {
  .check(is.numeric(warmup) && length(warmup) == 1L && warmup >= 0 && warmup < length(obs),
         "gof_metrics: `warmup` must be from 0 to less than the length of `obs`.")
  .check(length(obs) == length(sim), "gof_metrics: `obs` and `sim` must be the same length.")
  kept <- seq(warmup + 1L, length(obs))
  c(nse = nse(obs[kept], sim[kept]), kge = kge(obs[kept], sim[kept]),
    pbias = pbias(obs[kept], sim[kept]))
}
