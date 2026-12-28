# ============================================================ #
# Tool:         ensemble_scores
# Description:  Scores of ensemble and probability forecasts: CRPS (and its fair form), the
#               Brier score with its reliability, resolution and uncertainty, reliability
#               tables, rank histograms and the spread-skill ratio, by lead time
# Flode Module: reach.validate
# Author:       reach.hydro contributors
# Created:      2026-11-18
# Modified:     2026-12-27 - Moved from reach.hydro
#               2026-12-28 - Plots drawn in the reach.viz style
# Tier:         TBC
# Inputs:       An ensemble (forecasts x members), the observed values, lead times, thresholds
# Outputs:      An ensemble_scores result with a plot method
# Dependencies: graphics, stats, reach.utils, reach.viz
# ============================================================ #

#' Continuous ranked probability score of an ensemble
#'
#' For each forecast, `mean |X - y| - mean |X - X'| / 2` over the members X and X' and the
#' observed value y: the ensemble's whole distribution against what happened, in the units of
#' the flow, 0 for a perfect forecast and the absolute error for a single member. The fair form
#' (Ferro, 2014) averages the second term over distinct pairs of members only, so that a small
#' ensemble is not penalised for its size.
#'
#' @param ensemble A matrix, one row per forecast and one column per member (or a vector, one
#'   forecast).
#' @param observed The observed value of each forecast.
#' @param fair Use the fair form.
#' @return The score of each forecast: `NA` where the observed value or a member is missing.
#' @examples
#' crps_ensemble(matrix(c(0, 1), nrow = 1), 0)                # 0.25
#' crps_ensemble(matrix(c(0, 1), nrow = 1), 0, fair = TRUE)   # 0
#' @seealso [ensemble_scores()]
#' @export
crps_ensemble <- function(ensemble, observed, fair = FALSE) {
  ens <- if (is.null(dim(ensemble))) matrix(ensemble, nrow = 1L) else as.matrix(ensemble)
  .check(nrow(ens) == length(observed), "One observed value for each row of the ensemble")
  m <- ncol(ens)
  .check(!fair || m >= 2L, "The fair CRPS needs at least two members")
  vapply(seq_len(nrow(ens)), function(i) {
    # Checked before sorting, which drops a missing member.
    if (!is.finite(observed[i]) || any(!is.finite(ens[i, ]))) return(NA_real_)
    x <- sort(ens[i, ])
    first <- mean(abs(x - observed[i]))
    # Mean |X - X'| over all ordered pairs, from the sorted members: 2 / m^2 sum (2 i - m - 1) x_i
    pairs <- 2 / m^2 * sum((2 * seq_len(m) - m - 1) * x)
    if (fair) pairs <- pairs * m / (m - 1)
    first - pairs / 2
  }, numeric(1))
}

#' Brier score and its decomposition
#'
#' The mean squared difference between the forecast probability of an event (a threshold
#' crossed) and whether it happened (1 or 0). Murphy's decomposition splits it, over the bins of
#' forecast probability, into reliability (how far each bin's forecast probability lies from how
#' often the event happened when it was forecast; lower is better), resolution (how far those
#' frequencies differ from the overall frequency; higher is better) and uncertainty (the
#' overall frequency's variance, which no forecast can change): BS = reliability - resolution +
#' uncertainty, exactly when each bin holds one probability.
#'
#' @param probability Forecast probabilities.
#' @param outcome What happened: 1 (or TRUE) for the event, 0 for none.
#' @param bins Bin edges for the decomposition and the reliability table; by default each
#'   distinct probability is its own bin.
#' @return A list: `brier`, `reliability`, `resolution`, `uncertainty`, and `table`, the
#'   reliability table (bin, forecasts, mean probability, observed frequency).
#' @examples
#' brier_score(c(0.9, 0.9, 0.1, 0.1), c(1, 0, 0, 0))
#' @seealso [ensemble_scores()]
#' @export
brier_score <- function(probability, outcome, bins = NULL) {
  ok <- is.finite(probability) & !is.na(outcome)
  p <- probability[ok]
  o <- as.numeric(outcome[ok])
  .check(length(p) > 0 && all(p >= 0 & p <= 1) && all(o %in% c(0, 1)),
         "Probabilities must lie in [0, 1] and outcomes be 0 or 1")
  bin <- if (is.null(bins)) factor(p) else cut(p, bins, include.lowest = TRUE)
  table <- data.frame(
    bin = levels(droplevels(bin)),
    forecasts = as.vector(tapply(p, bin, length)[levels(droplevels(bin))]),
    probability = as.vector(tapply(p, bin, mean)[levels(droplevels(bin))]),
    observed = as.vector(tapply(o, bin, mean)[levels(droplevels(bin))])
  )
  base <- mean(o)
  w <- table$forecasts / length(p)
  list(brier = mean((p - o)^2),
       reliability = sum(w * (table$probability - table$observed)^2),
       resolution = sum(w * (table$observed - base)^2),
       uncertainty = base * (1 - base), table = table)
}

#' Scores of ensemble forecasts by lead time
#'
#' Everything needed to judge a probabilistic forecast, lead time by lead time:
#'
#' - `crps` and `crps_fair` ([crps_ensemble()]), and `crpss`, the skill of the CRPS over the
#'   ensemble mean used as a single forecast (1 is perfect, 0 no better than the mean alone);
#' - `rmse` of the ensemble mean, `spread` (the mean standard deviation of the members) and
#'   `spread_skill` (spread over rmse, times sqrt((m + 1) / m)): near 1 the ensemble is as wide
#'   as its errors, below 1 it is overconfident, above 1 too cautious;
#' - for each threshold, the Brier score of the forecast probability of crossing it (the share
#'   of members above it), with its reliability and resolution.
#'
#' The `rank` attribute holds rank histograms (where the observed value falls among the sorted
#' members: flat when the ensemble is reliable, U-shaped when it is too narrow, a hump when too
#' wide), and `reliability` the reliability tables, for `plot()`.
#'
#' @param ensemble A matrix, one row per forecast and one column per member.
#' @param observed The observed value of each forecast.
#' @param lead_h Each forecast's lead time, hours; `NULL` treats them as one lead.
#' @param thresholds Named thresholds (m3/s) for the Brier scores.
#' @param seed Random seed for breaking ties in the rank histogram.
#' @return An `ensemble_scores` data frame, one row per lead time. A forecast with a missing
#'   observed value or member is left out, and `n` counts those scored.
#' @examples
#' set.seed(1)
#' truth <- rgamma(200, 2)
#' ens <- t(vapply(truth, function(y) y * exp(rnorm(20, 0, 0.3)), numeric(20)))
#' s <- ensemble_scores(ens, truth, lead_h = rep(c(1, 6), 100), thresholds = c(high = 4))
#' s
#' plot(s, type = "rank")
#' @seealso [crps_ensemble()], [brier_score()]
#' @export
ensemble_scores <- function(ensemble, observed, lead_h = NULL, thresholds = NULL, seed = 1L) {
  ens <- as.matrix(ensemble)
  .check(nrow(ens) == length(observed) && ncol(ens) >= 2L,
         "ensemble needs one row per observed value and at least two members")
  if (is.null(lead_h)) lead_h <- rep(0, length(observed))
  .check(length(lead_h) == length(observed), "One lead time for each forecast")
  .check(is.null(thresholds) || (is.numeric(thresholds) && !is.null(names(thresholds))),
         "thresholds must be named numbers")
  whole <- is.finite(observed) & rowSums(!is.finite(ens)) == 0 & !is.na(lead_h)
  .check(any(whole), "No forecast has its observed value, lead time and every member")
  ens <- ens[whole, , drop = FALSE]
  observed <- observed[whole]
  lead_h <- lead_h[whole]
  m <- ncol(ens)
  leads <- sort(unique(lead_h))
  ranks <- reach.utils::with_seed(seed, .obs_ranks(ens, observed))
  rows <- lapply(leads, function(l) {
    i <- which(lead_h == l)
    e <- ens[i, , drop = FALSE]
    y <- observed[i]
    mu <- rowMeans(e)
    crps <- mean(crps_ensemble(e, y))
    rmse <- sqrt(mean((mu - y)^2))
    spread <- sqrt(mean(apply(e, 1, stats::var)))
    out <- data.frame(lead_h = l, n = length(i), crps = crps,
                      crps_fair = mean(crps_ensemble(e, y, fair = TRUE)),
                      crpss = 1 - crps / mean(abs(mu - y)), rmse = rmse, spread = spread,
                      spread_skill = spread / rmse * sqrt((m + 1) / m))
    for (t in names(thresholds)) {
      b <- brier_score(rowMeans(e > thresholds[[t]]), y > thresholds[[t]])
      out[[paste0("brier:", t)]] <- b$brier
      out[[paste0("reliability:", t)]] <- b$reliability
      out[[paste0("resolution:", t)]] <- b$resolution
    }
    out
  })
  rank <- lapply(leads, function(l) {
    tabulate(ranks[lead_h == l], nbins = m + 1L)
  })
  reliability <- lapply(stats::setNames(names(thresholds), names(thresholds)), function(t) {
    brier_score(rowMeans(ens > thresholds[[t]]), observed > thresholds[[t]],
                bins = seq(0, 1, by = 0.1))$table
  })
  structure(do.call(rbind, rows), class = c("ensemble_scores", "data.frame"),
            rank = stats::setNames(rank, leads), reliability = reliability, members = m)
}

# The rank of each observed value among its forecast's members, 1 to m + 1, ties broken at
# random so a tie does not always count as below.
.obs_ranks <- function(ens, observed) {
  vapply(seq_len(nrow(ens)), function(i) {
    below <- sum(ens[i, ] < observed[i])
    ties <- sum(ens[i, ] == observed[i])
    as.integer(below + 1L + if (ties > 0) sample.int(ties + 1L, 1L) - 1L else 0L)
  }, integer(1))
}

#' @rdname ensemble_scores
#' @param x,object An `ensemble_scores` result, for `plot()` and `autoplot()`.
#' @param type `"crps"` (CRPS, the mean's error and the spread against lead time), `"rank"`
#'   (rank histograms) or `"reliability"` (reliability diagram of the first threshold).
#' @param ... Not used.
#' @export
plot.ensemble_scores <- function(x, type = c("crps", "rank", "reliability"), ...) {
  switch(match.arg(type),
    crps = .plot_crps(x),
    rank = .plot_ranks(x),
    reliability = .plot_reliability(x)
  )
  invisible(x)
}

#' @rdname ensemble_scores
#' @exportS3Method ggplot2::autoplot
autoplot.ensemble_scores <- function(object, type = c("crps", "rank", "reliability"), ...) {
  switch(match.arg(type),
    crps = .gg_crps(object),
    rank = .gg_ranks(object),
    reliability = .gg_reliability(object)
  )
}

# CRPS, the ensemble mean's RMSE and the spread against lead time.
.plot_crps <- function(x) {
  old <- reach.viz::flood_par()
  on.exit(graphics::par(old), add = TRUE)
  scores <- cbind(x$crps, x$rmse, x$spread)
  col <- .colour(c("score", "error", "spread"))
  lty <- c(1, 2, 1)
  reach.viz::flood_plot(range(x$lead_h), c(0, max(scores)), type = "n",
                        xlab = "Lead time (h)", ylab = "Units of the flow")
  for (i in 1:3) {
    graphics::lines(x$lead_h, scores[, i], col = col[i], lty = lty[i], lwd = 2)
    graphics::points(x$lead_h, scores[, i], col = col[i], pch = 16)
  }
  reach.viz::flood_key(c("CRPS", "RMSE of the ensemble mean", "Spread"), col = col, lty = lty,
                       pch = 16, main = "Ensemble scores by lead time")
}

# One panel for each lead: the share of forecasts at each rank, against the flat line of a
# reliable ensemble. The panels share one scale, so the leads can be compared.
.plot_ranks <- function(x) {
  ranks <- .rank_shares(x)
  shares <- ranks$shares
  across <- min(3L, length(shares))
  old <- reach.viz::flood_par(mfrow = c(ceiling(length(shares) / across), across))
  on.exit(graphics::par(old), add = TRUE)
  top <- 1.05 * max(unlist(shares), ranks$flat)
  for (i in seq_along(shares)) {
    reach.viz::flood_bars(shares[[i]], names.arg = seq_along(shares[[i]]), space = 0.15,
                          col = .colour("score"), ylim = c(0, top),
                          xlab = "Rank of the observed value", ylab = "Share of forecasts",
                          main = ranks$titles[i],
                          sub = "Dashed: a reliable ensemble")
    graphics::abline(h = ranks$flat, lty = 2, col = .colour("ideal"))
  }
}

# The share of forecasts at each rank for each lead, the share a reliable ensemble would give, and
# each panel's title.
.rank_shares <- function(x) {
  ranks <- attr(x, "rank")
  list(shares = lapply(ranks, function(r) r / sum(r)), flat = 1 / (attr(x, "members") + 1),
       titles = if (length(ranks) > 1L) paste("Lead", names(ranks), "h") else "Rank histogram")
}

# The first threshold's reliability table, and its name.
.first_reliability <- function(x) {
  tables <- attr(x, "reliability")
  .check(length(tables) > 0, "A reliability diagram needs thresholds")
  list(table = tables[[1]], name = names(tables)[1])
}

.plot_reliability <- function(x) {
  first <- .first_reliability(x)
  t <- first$table
  old <- reach.viz::flood_par()
  on.exit(graphics::par(old), add = TRUE)
  reach.viz::flood_plot(t$probability, t$observed, type = "n", xlim = c(0, 1), ylim = c(0, 1),
                        xlab = "Forecast probability", ylab = "Observed frequency", grid = "xy",
                        main = paste("Reliability:", first$name),
                        sub = "Dashed: a perfectly reliable forecast")
  graphics::segments(0, 0, 1, 1, lty = 2, col = .colour("ideal"))
  graphics::lines(t$probability, t$observed, lwd = 2, col = .colour("score"))
  graphics::points(t$probability, t$observed, pch = 16, col = .colour("score"))
}

# ---- The same charts in ggplot2 ----------------------------------------------------------------

utils::globalVariables(c("rank", "share", "panel"))

.gg_crps <- function(x) {
  names <- c("CRPS", "RMSE of the ensemble mean", "Spread")
  col <- .colour(c("score", "error", "spread"))
  # The points repeat the lines, so they stay out of the legend: a label with a full stop does.
  # One lead makes no line, and there the points carry the names.
  one <- function(i, y) {
    if (nrow(x) == 1L) {
      return(reach.viz::flood_layer(x$lead_h, y, names[i], col[i], geom = "point", lwd = 4))
    }
    rbind(reach.viz::flood_layer(x$lead_h, y, names[i], col[i], lty = c(1, 2, 1)[i], lwd = 2),
          reach.viz::flood_layer(x$lead_h, y, paste0(".", names[i]), col[i], geom = "point",
                                 lwd = 4))
  }
  reach.viz::flood_ggplot(list(
    series = rbind(one(1, x$crps), one(2, x$rmse), one(3, x$spread)), legend = names,
    title = "Ensemble scores by lead time", xlab = "Lead time (h)", ylab = "Units of the flow"
  ))
}

.gg_ranks <- function(x) {
  s <- .rank_shares(x)
  bars <- do.call(rbind, lapply(seq_along(s$shares), function(i) {
    data.frame(rank = seq_along(s$shares[[i]]), share = s$shares[[i]], panel = s$titles[i])
  }))
  bars$panel <- factor(bars$panel, s$titles)
  g <- ggplot2::ggplot(bars, ggplot2::aes(rank, share)) +
    ggplot2::geom_col(fill = .colour("score"), width = 0.85) +
    ggplot2::geom_hline(yintercept = s$flat, linetype = 2, colour = .colour("ideal")) +
    ggplot2::scale_x_continuous(breaks = function(v) unique(round(pretty(v)))) +
    ggplot2::scale_y_continuous(expand = ggplot2::expansion(mult = c(0, 0.05))) +
    ggplot2::labs(x = "Rank of the observed value", y = "Share of forecasts",
                  title = "Rank histogram", subtitle = "Dashed: a reliable ensemble") +
    reach.viz::theme_flood()
  if (length(s$shares) == 1L) return(g)
  g + ggplot2::facet_wrap(ggplot2::vars(panel), ncol = 3L)
}

.gg_reliability <- function(x) {
  first <- .first_reliability(x)
  t <- first$table
  col <- .colour(c("ideal", "score"))
  reach.viz::flood_ggplot(list(
    series = rbind(
      reach.viz::flood_layer(c(0, 1), c(0, 1), ".Ideal", col[1], lty = 2, lwd = 1),
      reach.viz::flood_layer(t$probability, t$observed, ".Line", col[2], lwd = 2),
      reach.viz::flood_layer(t$probability, t$observed, ".Points", col[2], geom = "point",
                             lwd = 4)
    ),
    xlim = c(0, 1), ylim = c(0, 1), xlab = "Forecast probability", ylab = "Observed frequency",
    title = paste("Reliability:", first$name), subtitle = "Dashed: a perfectly reliable forecast"
  ))
}
