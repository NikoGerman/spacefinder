# The setting `density = "top_runs"`: half of the configurations are drawn evenly from
# the region, the other half close to past top configurations.
#
# In the canonical space z = A u + b, with the top configurations z_i inside the region,
# their weights w_i and one width h_j per axis,
#
#   f(z) = sum_i w_i prod_j dnorm(z_j, z_ij, h_j) / (pnorm(1, z_ij, h_j) - pnorm(-1, z_ij, h_j))
#
# on the cube [-1, 1]^p. Each coordinate is a normal distribution cut off at -1 and 1, so
# f integrates to 1. Draws follow
#
#   0.5 * uniform on S + 0.5 * f restricted to S,    S = the region inside [0, 1]^p.

# learners from before this setting existed do not have it
density_setting <- function(values) {
  if (is.null(values$density)) "uniform" else values$density
}

#' Fit the density of one region
#'
#' @param region A region.
#' @param u (`matrix`) The top configurations inside the region.
#' @param weight (`numeric()`) Their positive weights, in any unit.
#' @return A list with `centre`, a matrix with one row per configuration in the
#'   canonical space, sorted, so that the order of `u` does not matter, `weight`, which
#'   sums to 1, and `width`, one value per axis.
#' @noRd
fit_kernel <- function(region, u, weight) {
  sorted <- do.call(order, c(lapply(seq_len(ncol(u)), function(j) u[, j]), list(weight)))
  u <- u[sorted, , drop = FALSE]
  weight <- weight[sorted] / sum(weight)
  # region_contains() has a small tolerance
  centre <- pmin(pmax(unit_to_canonical(region, u), -1), 1)
  mean <- colSums(weight * centre)
  spread <- sqrt(colSums(weight * translate(centre, -mean)^2))
  n_eff <- 1 / sum(weight^2)
  list(
    centre = centre, weight = weight,
    width = pmax(spread, 0.02) * n_eff^(-1 / (ncol(u) + 4))
  )
}

# the densities of all regions, with the arguments as in `$train()` of LearnerSubspace
fit_kernels <- function(task, tops, regions, outside) {
  data <- task$data
  score <- as.double(data[[task$target]])
  if (task$direction == "minimize") {
    score <- -score
  }
  past_task <- group_codes(data, task$task_col)
  Map(function(top, region, out) {
    # the rank counts all top configurations of a task, also those left out
    weight <- rank_weight(score[top$rows], past_task[top$rows], top$weight)
    fit_kernel(region, top$u[!out, , drop = FALSE], weight[!out])
  }, tops, regions, outside)
}

#' Give the best runs of each past task more weight
#'
#' With rank 1 for the best of the `m` top configurations of a task, the weight is
#' multiplied by `log(m + 0.5) - log(rank)`, which is positive for every rank. The total
#' weight of each task stays the same, so tasks with few top configurations count as much
#' as the others.
#'
#' @param score (`numeric()`) Performance, higher is better.
#' @param task Past task of each configuration.
#' @param weight (`numeric()`) Weights from `top_unit()`.
#' @return The new weights, not normalised.
#' @noRd
rank_weight <- function(score, task, weight) {
  for (rows in split(seq_along(score), task)) {
    ranked <- weight[rows] * (log(length(rows) + 0.5) - log(tied_rank(-score[rows])))
    weight[rows] <- ranked * sum(weight[rows]) / sum(ranked)
  }
  weight
}

# Average ranks. Equal values can differ in the last bits, as in select_top().
tied_rank <- function(x) {
  sorted <- order(x)
  step <- c(0, diff(x[sorted])) > 1e-12 * max(abs(x))
  group <- integer(length(x))
  group[sorted] <- cumsum(step)
  rank(group)
}

#' Density of the kernel part
#'
#' @param kernel Result of `fit_kernel()`.
#' @param z (`matrix`) Points in the cube \[-1, 1\]^p, one per row.
#' @return f(z), one value per row. It integrates to 1 over the cube, not over the region.
#' @noRd
region_density <- function(kernel, z) {
  p <- ncol(z)
  # one row per axis from here on
  centre <- t(kernel$centre) / kernel$width
  log_mass <- colSums(log(
    stats::pnorm(1 / kernel$width - centre) - stats::pnorm(-1 / kernel$width - centre)
  ))
  log_factor <- log(kernel$weight) - log_mass - sum(log(kernel$width)) - p / 2 * log(2 * pi)
  centre_size <- colSums(centre^2)
  out <- numeric(nrow(z))
  # in blocks, because the matrix of all distances can be large
  block <- max(1, floor(1e6 / ncol(centre)))
  for (rows in split(seq_len(nrow(z)), (seq_len(nrow(z)) - 1) %/% block)) {
    at <- t(z[rows, , drop = FALSE]) / kernel$width
    # squared, one row per centre and one column per point
    distance <- translate(centre_size - 2 * crossprod(centre, at), colSums(at^2))
    out[rows] <- colSums(exp(log_factor - pmax(distance, 0) / 2))
  }
  out
}

#' Draw from the kernel part inside the region and the unit cube
#'
#' Points outside are rejected and drawn again, including their centre. If less than 1 in
#' 1000 is accepted, the missing ones are replaced by centres, which are always inside.
#'
#' @param region A region.
#' @param kernel Result of `fit_kernel()`.
#' @param n (`integer(1)`) Number of points.
#' @return Like `region_sample()`.
#' @noRd
kernel_sample <- function(region, kernel, n) {
  p <- length(region$ids)
  n_centres <- length(kernel$weight)
  accepted <- list(matrix(0, 0, p, dimnames = list(NULL, region$ids)))
  found <- 0
  drawn <- 0
  while (found < n) {
    if (drawn >= 1e5 && found < 1e-3 * drawn) {
      chosen <- sample.int(n_centres, n - found, replace = TRUE, prob = kernel$weight)
      u <- canonical_to_unit(region, kernel$centre[chosen, , drop = FALSE])
      # a centre on a bound can leave it by a rounding error
      accepted <- c(accepted, list(pmin(pmax(u, 0), 1)))
      break
    }
    batch <- ceiling(1.1 * (n - found) * (drawn + 1) / (found + 1)) + 10
    batch <- min(batch, 1e5)
    chosen <- sample.int(n_centres, batch, replace = TRUE, prob = kernel$weight)
    z <- draw_truncated(kernel$centre[chosen, , drop = FALSE], kernel$width)
    if (region$shape == "ellipsoid") {
      z <- z[rowSums(z^2) <= 1, , drop = FALSE]
    }
    u <- canonical_to_unit(region, z)
    u <- u[rowSums(u < 0 | u > 1) == 0, , drop = FALSE]
    accepted <- c(accepted, list(u))
    found <- found + nrow(u)
    drawn <- drawn + batch
  }
  do.call(rbind, accepted)[seq_len(n), , drop = FALSE]
}

# Normal distributions around the entries of `centre`, one width per column, cut off at
# -1 and 1. The side with the longer tail is drawn from the upper end of the
# distribution function, where small probabilities keep their precision.
draw_truncated <- function(centre, width) {
  width <- repeat_each(width, nrow(centre))
  side <- ifelse(centre < 0, 1, -1)
  # mirrored, so that all centres are at or below 0
  start <- -abs(centre)
  from <- stats::pnorm((1 - start) / width, lower.tail = FALSE)
  to <- stats::pnorm((-1 - start) / width, lower.tail = FALSE)
  q <- from + stats::runif(length(centre)) * (to - from)
  z <- start + width * stats::qnorm(q, lower.tail = FALSE)
  side * pmin(pmax(z, -1), 1)
}

#' Draw from the mixture of both parts
#'
#' @inheritParams kernel_sample
#' @return Like `region_sample()`.
#' @noRd
mixture_sample <- function(region, kernel, n) {
  even <- stats::runif(n) < 0.5
  u <- matrix(0, n, length(region$ids), dimnames = list(NULL, region$ids))
  u[even, ] <- region_sample(region, sum(even))
  u[!even, ] <- kernel_sample(region, kernel, sum(!even))
  u
}

#' How often each run would be drawn
#'
#' For runs that were spread evenly over the region.
#'
#' @inheritParams kernel_sample
#' @param u (`matrix`) The runs, all inside the region.
#' @return Weights that sum to 1.
#' @noRd
draw_weight <- function(region, kernel, u) {
  n <- nrow(u)
  density <- region_density(kernel, pmin(pmax(unit_to_canonical(region, u), -1), 1))
  total <- sum(density)
  if (total == 0) {
    return(rep(1 / n, n))
  }
  0.5 / n + 0.5 * density / total
}

# for outputs in which a tuner decides where to search
tell_density_unused <- function(model) {
  if (!is.null(model$kernels)) {
    message(
      "`density = \"top_runs\"` only affects `$as_sampler()` and `$as_design()`. ",
      "Here the tuner decides where to search in the region."
    )
  }
}

# The density is learned in `$train()`, so a later change has no effect yet
tell_density_changed <- function(model, values) {
  used <- density_setting(model$settings)
  if (density_setting(values) != used) {
    message(
      "The setting `density` was changed after training. The configurations are still ",
      "drawn with \"", used, "\". Train again to use the new value."
    )
  }
}
