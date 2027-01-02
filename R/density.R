# Draws close to past top configurations. With the setting `density = "top_runs"`, half of
# the configurations are drawn evenly from the region, the other half like this.
# `LearnerSubspaceDensity` does the same with the whole search space as region and with
# the share `explore` instead of one half.
#
# In the canonical space z = A u + b, with the top configurations z_i inside the region,
# their weights w_i and one width h_j per axis,
#
#   f(z) = sum_i w_i prod_j dnorm(z_j, z_ij, h_j) / (pnorm(1, z_ij, h_j) - pnorm(-1, z_ij, h_j))
#
# on the cube [-1, 1]^p. Each coordinate is a normal distribution cut off at -1 and 1, so
# f integrates to 1. Draws follow
#
#   e * uniform on S + (1 - e) * f restricted to S,    S = the region inside [0, 1]^p,
#
# with e = 0.5 or `explore`.

# a missing value means even draws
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
  Map(function(top, weight, region, out) {
    fit_kernel(region, top$u[!out, , drop = FALSE], weight[!out])
  }, tops, kernel_weights(task, tops), regions, outside)
}

# the weights of all top configurations of each region, not normalised
kernel_weights <- function(task, tops) {
  data <- task$data
  score <- as.double(data[[task$target]])
  if (task$direction == "minimize") {
    score <- -score
  }
  past_task <- group_codes(data, task$task_col)
  # the rank counts all top configurations of a task, also those the region leaves out
  lapply(tops, function(top) rank_weight(score[top$rows], past_task[top$rows], top$weight))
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
    # sorted, because on some computers the last bits of a sum depend on the order
    weight[rows] <- ranked * sum(sort(weight[rows])) / sum(sort(ranked))
  }
  weight
}

# Average ranks. Equal values can differ in the last bits, as in select_top(). Each pair of
# neighbours has its own tolerance, so that one huge value does not make all others equal.
tied_rank <- function(x) {
  sorted <- order(x)
  y <- x[sorted]
  step <- c(FALSE, diff(y) > 1e-12 * pmax(abs(y[-1]), abs(y[-length(y)])))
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
#' @param explore (`numeric(1)`) Share of even draws.
#' @return Like `region_sample()`.
#' @noRd
mixture_sample <- function(region, kernel, n, explore = 0.5) {
  even <- stats::runif(n) < explore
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
  mix_weight(region_density(kernel, pmin(pmax(unit_to_canonical(region, u), -1), 1)), 0.5)
}

# The even draws get exactly the share `explore`, and the rest follows `density`
mix_weight <- function(density, explore) {
  n <- length(density)
  total <- sum(density)
  if (total == 0) {
    return(rep(1 / n, n))
  }
  explore / n + (1 - explore) * density / total
}

#' Density along one hyperparameter, relative to even draws
#'
#' For the whole search space as region, where z = 2 u - 1. An integer owns a cell, so its
#' value is the mean over the cell: exactly how often it is drawn, compared with even draws.
#'
#' @param kernel Result of `fit_kernel()` for the whole search space.
#' @param j Number of the hyperparameter.
#' @param at (`numeric()`) Positions in `u`.
#' @param spec Result of `scaling_spec()`.
#' @return A matrix with one row per position and one column per centre. Each column has
#'   the mean 1 over \[0, 1\].
#' @noRd
axis_density <- function(kernel, j, at, spec) {
  centre <- kernel$centre[, j]
  width <- kernel$width[j]
  mass <- stats::pnorm((1 - centre) / width) - stats::pnorm((-1 - centre) / width)
  id <- spec$ids[j]
  if (spec$integer[[id]]) {
    u <- matrix(0.5, length(at), length(spec$ids))
    u[, j] <- at
    edges <- cell_edges(unit_to_original(u, spec)[[id]], id, spec)
    edges <- 2 * pmin(pmax(edges, 0), 1) - 1
    size <- edges[2, ] - edges[1, ]
    # the difference of two nearly equal values would lose its precision
    if (any(size > 1e-4 * width)) {
      below <- function(edge) stats::pnorm(outer(edge, centre, "-") / width)
      return((below(edges[2, ]) - below(edges[1, ])) / (size / 2) / repeat_each(mass, length(at)))
    }
  }
  stats::dnorm(outer(2 * at - 1, centre, "-") / width) * 2 / width / repeat_each(mass, length(at))
}

#' Density of a learner without region, relative to even draws
#'
#' @param model The model of a `LearnerSubspaceDensity`.
#' @param level Number of the level.
#' @param u (`matrix`) Configurations inside \[0, 1\]^p.
#' @return One value per row, 1 if it is as likely as with even draws. `close_density()` is
#'   the part close to top runs alone, `model_density()` includes the even draws.
#' @noRd
model_density <- function(model, level, u) {
  model$explore + (1 - model$explore) * close_density(model, level, u)
}

close_density <- function(model, level, u) {
  kernel <- model$kernels[[level]]
  integer <- which(model$spec$integer)
  # the other axes together as in region_density(), which is faster than one by one
  free <- setdiff(seq_along(kernel$width), integer)
  width <- kernel$width[free]
  # one row per axis
  centre <- t(kernel$centre[, free, drop = FALSE]) / width
  # before R 4.3, pnorm() drops the dimensions of a matrix without rows
  mass <- centre
  mass[] <- stats::pnorm(1 / width - centre) - stats::pnorm(-1 / width - centre)
  factor <- kernel$weight * exp(-colSums(log(mass * width * sqrt(2 * pi) / 2)))
  centre_size <- colSums(centre^2)
  out <- numeric(nrow(u))
  # in blocks, because the matrices can be large
  block <- max(1, floor(1e6 / length(kernel$weight)))
  for (rows in split(seq_len(nrow(u)), (seq_len(nrow(u)) - 1) %/% block)) {
    at <- t(2 * u[rows, free, drop = FALSE] - 1) / width
    # one row per centre and one column per point
    distance <- translate(centre_size - 2 * crossprod(centre, at), colSums(at^2))
    product <- exp(-pmax(distance, 0) / 2)
    for (j in integer) {
      values <- unique(u[rows, j])
      of_value <- t(axis_density(kernel, j, values, model$spec))
      product <- product * of_value[, match(u[rows, j], values), drop = FALSE]
    }
    out[rows] <- colSums(factor * product)
  }
  out
}

# The same for all combinations of positions `x` of hyperparameter `i` and `y` of `j`, or
# for `x` alone: the mean over all values of the other ones, whose factors have the mean 1
marginal_density <- function(model, level, i, x, j = NULL, y = NULL) {
  kernel <- model$kernels[[level]]
  f <- axis_density(kernel, i, x, model$spec)
  f <- if (is.null(j)) {
    drop(f %*% kernel$weight)
  } else {
    tcrossprod(f * repeat_each(kernel$weight, length(x)), axis_density(kernel, j, y, model$spec))
  }
  model$explore + (1 - model$explore) * f
}

# The range of every hyperparameter that holds the middle `share` of the draws close to top
# runs, as a matrix in `u` with two rows
kernel_range <- function(kernel, share = 0.8) {
  limits <- vapply(seq_along(kernel$width), function(j) {
    centre <- kernel$centre[, j]
    width <- kernel$width[j]
    start <- stats::pnorm((-1 - centre) / width)
    factor <- kernel$weight / (stats::pnorm((1 - centre) / width) - start)
    below <- function(z) sum(factor * (stats::pnorm((z - centre) / width) - start))
    vapply(c(1 - share, 1 + share) / 2, function(p) {
      stats::uniroot(function(z) below(z) - p, c(-1, 1), tol = 1e-10)$root
    }, numeric(1))
  }, numeric(2))
  (limits + 1) / 2
}

# share of even draws in a model with kernels
even_share <- function(model) if (is.null(model$explore)) 0.5 else model$explore

# for outputs in which a tuner decides where to search
tell_density_unused <- function(model) {
  if (!is.null(model$explore)) {
    message(
      "This is the whole original search space. The weights are only used by `$as_design()` ",
      "and `$as_sampler()`, because in a search space the tuner decides where to search."
    )
  } else if (!is.null(model$kernels)) {
    message(
      "`density = \"top_runs\"` only affects `$as_sampler()` and `$as_design()`. ",
      "Here the tuner decides where to search in the region."
    )
  }
}

# The density is learned in `$train()`, so a later change has no effect yet
tell_density_changed <- function(model, values) {
  if (!is.null(model$explore)) {
    if (!identical(values$explore, model$settings$explore)) {
      message(
        "The setting `explore` was changed after training. The configurations are still ",
        "drawn with ", format(model$explore), ". Train again to use the new value."
      )
    }
    return(invisible())
  }
  used <- density_setting(model$settings)
  if (density_setting(values) != used) {
    message(
      "The setting `density` was changed after training. The configurations are still ",
      "drawn with \"", used, "\". Train again to use the new value."
    )
  }
}
