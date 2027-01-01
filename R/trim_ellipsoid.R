# Search for a small ellipsoid that leaves out few points.
#
# Finding the smallest one is a combinatorial problem, so this is a local search,
# like trim_box():
#
# 1. Several starts, because each fails on other data: the points that trim_box()
#    keeps; the points closest to their weighted mean, measured by their
#    covariance and repeated until nothing changes; and the points around single
#    points, see around_points().
# 2. Concentrate: keep the points closest to the centre of the ellipsoid,
#    measured by its own shape, and fit again, until it stops shrinking.
# 3. Take out one point that holds the ellipsoid open, let the closest points
#    outside take its place, and return to 2. Keep the result if it is smaller.
#
# A step has to reduce the volume by about 0.05% per parameter (`min_gain`, on the
# log scale); smaller gains do not matter.
#
# The fits in between are loose on purpose, which is also faster. In an exact fit
# all points that hold the ellipsoid open are equally far from the centre. In a
# loose one those with a strong pull are slightly further out, so step 2 leaves
# them out first. With exact fits the results were up to 5% larger.
#
# Parameters are sorted by name and points by position, so the order of the input
# does not matter.

#' Choose the points that a small ellipsoid should keep
#'
#' @param u (`matrix`) One row per point and one named column per parameter.
#' @inheritParams trim_box
#' @param min_width (`numeric(1)`) Smallest width in every direction, above 0.
#' @return A logical vector, `TRUE` for the points inside the ellipsoid.
#' @noRd
trim_ellipsoid <- function(u, weight, limit, min_width) {
  if (limit == 0) {
    return(rep(TRUE, nrow(u)))
  }
  # an interval, for which trim_box() is exact
  if (ncol(u) == 1) {
    return(trim_box(u, u, weight, limit, min_width))
  }
  # equal points are kept or left out together
  points <- distinct_points(u)
  u <- points$u
  problem <- list(
    shape = "ellipsoid", u = u, weight = as.vector(rowsum(weight, points$group)),
    # the weight of one of ten tasks may add up to slightly more than 0.1
    need = 1 - limit - trim_tolerance,
    min_width = min_width, min_gain = 0.0005 * ncol(u)
  )
  fits <- c(quick_fits(problem, limit), around_points(problem))
  fits <- lapply(fits, exchange, problem = problem)
  inside <- lapply(fits, function(fit) fit$norm <= 1 + trim_tolerance)
  # exact fits, unlike in the search
  log_volume <- vapply(inside, function(kept) {
    enclose_points(u[kept, , drop = FALSE], min_width)$log_volume
  }, numeric(1))
  inside[[pick_best(-log_volume)]][points$group]
}

# The two fast starts, concentrated
quick_fits <- function(problem, limit) {
  starts <- list(
    trim_box(problem$u, problem$u, problem$weight, limit, problem$min_width),
    closest_to_mean(problem)
  )
  lapply(starts, function(kept) {
    distance <- spread_norm(problem$u, problem$weight * kept, problem$min_width)
    concentrate(fit_kept(problem, distance, kept), problem)
  })
}

# The distinct points `u`, sorted, with sorted columns. `group` is the number of
# each original point. Rounded, so that rounding errors do not decide about ties.
distinct_points <- function(u) {
  u <- round(u[, order(colnames(u), method = "radix"), drop = FALSE], 10)
  sorted <- do.call(order, lapply(seq_len(ncol(u)), function(j) u[, j]))
  u <- u[sorted, , drop = FALSE]
  first <- !duplicated(u)
  list(u = u[first, , drop = FALSE], group = cumsum(first)[order(sorted)])
}

# The functions below also serve trim_parallelotope(); `problem$shape` tells which
# region they fit.

# The smallest region around some of the points, by default the closest ones.
# `norm` and `pull` are for all points.
fit_kept <- function(problem, distance, kept = closest(distance, problem), give_up = Inf) {
  fit <- enclose_points(problem$u[kept, , drop = FALSE], problem$min_width, 0.02, give_up,
    distance[kept], problem$shape)
  if (!is.null(fit)) {
    fit$norm <- fit_norm(fit, problem$u, problem$shape)
    pull <- fit$pull
    fit$pull <- numeric(nrow(problem$u))
    fit$pull[kept] <- pull
  }
  fit
}

# The same, but NULL if this is not smaller than `fit`
fit_smaller <- function(problem, distance, fit) {
  target <- fit$log_volume - problem$min_gain
  smaller <- fit_kept(problem, distance, give_up = target)
  if (!is.null(smaller) && smaller$log_volume <= target) smaller
}

# the points with the smallest distance that have enough weight, including ties
closest <- function(distance, problem) {
  sorted <- order(distance)
  last <- sorted[which(cumsum(problem$weight[sorted]) >= problem$need)[1]]
  distance <= distance[last] * (1 + trim_tolerance)
}

# Starts from the points around one point. Every point is tried if there are few,
# where a poor result is most likely. Otherwise 20 are tried, the best three are
# concentrated and the best one is continued. With thousands of points the other
# starts are good enough.
around_points <- function(problem) {
  n <- nrow(problem$u)
  if (n > 1000) {
    return(list())
  }
  start <- function(i) {
    distance <- sqrt(rowSums(translate(problem$u, -problem$u[i, ])^2))
    fit_kept(problem, distance)
  }
  if (n <= 30) {
    return(lapply(seq_len(n), function(i) concentrate(start(i), problem)))
  }
  volumes <- function(fits) vapply(fits, `[[`, numeric(1), "log_volume")
  fits <- lapply(unique(round(seq(1, n, length.out = 20))), start)
  fits <- lapply(fits[order(volumes(fits))[1:3]], concentrate, problem = problem)
  fits[pick_best(-volumes(fits))]
}

closest_to_mean <- function(problem) {
  kept <- rep(TRUE, length(problem$weight))
  # usually settles within ten rounds
  for (round in 1:30) {
    before <- kept
    kept <- closest(spread_norm(problem$u, problem$weight * kept, problem$min_width), problem)
    if (identical(kept, before)) break
  }
  kept
}

concentrate <- function(fit, problem) {
  while (!is.null(smaller <- fit_smaller(problem, fit$norm, fit))) {
    fit <- smaller
  }
  fit
}

exchange <- function(fit, problem) {
  repeat {
    # those with the strongest pull per weight first; later ones rarely help
    holding <- which(fit$pull > 0.02)
    holding <- holding[order(-(fit$pull / problem$weight)[holding])]
    smaller <- NULL
    for (i in holding[seq_len(min(length(holding), 20))]) {
      # The shape without point i. For an ellipsoid it is estimated from the
      # remaining pull; for a parallelotope the old shape is good enough. A new fit
      # takes longer and is not better.
      distance <- if (problem$shape == "ellipsoid") {
        pull <- fit$pull
        pull[i] <- 0
        spread_norm(problem$u, pull, problem$min_width)
      } else {
        fit$norm
      }
      distance[i] <- Inf
      if (sum(problem$weight[-i]) < problem$need) next
      smaller <- fit_smaller(problem, distance, fit)
      if (!is.null(smaller)) break
    }
    if (is.null(smaller)) {
      return(fit)
    }
    fit <- concentrate(smaller, problem)
  }
}
