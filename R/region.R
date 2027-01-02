# Regions in the unit cube.
#
# A region is the set of points u with norm(z) <= 1, where z = A u + b.
#
# shape          norm      A
# box            max|z|    diagonal, positive
# parallelotope  max|z|    any invertible matrix
# ellipsoid      ||z||_2   symmetric positive definite
#
# Points are rows throughout, so z = A u + b reads z = u A' + b. A region may
# reach outside [0, 1]^p. "Clipped" always means the part inside the cube.

#' Create a region
#'
#' @param shape (`character(1)`) `"box"`, `"parallelotope"` or `"ellipsoid"`.
#' @param A (`matrix`) Square and invertible; see the top of this file for what
#'   each shape requires. An ellipsoid's `A` may be asymmetric by a relative
#'   1e-8, as returned by solvers, and is then symmetrised.
#' @param b (`numeric()`) Offset, one value per parameter.
#' @param ids (`character()`) Parameter names, in the order of the columns of
#'   `A`.
#' @return A list with `shape`, `ids`, `A`, `b`, and the derived `inverse` of
#'   `A` and `centre`. Never modify it; create a new region instead.
#' @noRd
new_region <- function(shape, A, b, ids) {
  checkmate::assert_choice(shape, c("box", "parallelotope", "ellipsoid"))
  checkmate::assert_character(ids, min.len = 1, any.missing = FALSE, min.chars = 1, unique = TRUE)
  p <- length(ids)
  checkmate::assert_matrix(A, mode = "numeric", nrows = p, ncols = p)
  checkmate::assert_numeric(b, len = p)
  if (!all(is.finite(A), is.finite(b))) {
    stop("`A` and `b` must be finite.", call. = FALSE)
  }
  A <- matrix(as.double(A), p, p, dimnames = list(NULL, ids))
  b <- as.double(b)

  if (shape == "box" && (any(diag(A) <= 0) || any(A[row(A) != col(A)] != 0))) {
    stop("`A` of a box must be diagonal with positive entries.", call. = FALSE)
  }
  if (shape == "ellipsoid") {
    if (max(abs(A - t(A))) > 1e-8 * max(abs(A))) {
      stop("`A` of an ellipsoid must be symmetric.", call. = FALSE)
    }
    A[] <- (A + t(A)) / 2
  }
  # a box is inverted directly, because its widths may differ by any factor
  inverse <- if (shape == "box") {
    diag(1 / diag(A), p)
  } else if (rcond(A) > .Machine$double.eps) {
    solve(A)
  }
  if (is.null(inverse) || !all(is.finite(inverse))) {
    stop("`A` is singular, so the region has no finite extent in some direction.", call. = FALSE)
  }
  rownames(inverse) <- ids
  if (shape == "ellipsoid" && min(eigen(A, TRUE, only.values = TRUE)$values) <= 0) {
    stop("`A` of an ellipsoid must be positive definite.", call. = FALSE)
  }
  list(
    shape = shape, ids = ids, A = A, b = b,
    inverse = inverse, centre = -drop(inverse %*% b)
  )
}

#' Create a box from its bounds
#'
#' @param lower,upper (`numeric()`) Bounds in `u`, `lower < upper`. They may lie
#'   outside \[0, 1\].
#' @param ids Parameter names, by default the names of `lower`.
#' @return A region.
#' @noRd
region_box <- function(lower, upper, ids = names(lower)) {
  checkmate::assert_numeric(lower, finite = TRUE, any.missing = FALSE, min.len = 1)
  checkmate::assert_numeric(upper, finite = TRUE, any.missing = FALSE, len = length(lower))
  checkmate::assert_character(ids, len = length(lower))
  if (any(lower >= upper)) {
    stop("`lower` must be below `upper`; it is not for ", quote_names(ids[lower >= upper]), ".",
      call. = FALSE)
  }
  width <- upper - lower
  new_region("box", diag(2 / width, length(width)), -(lower + upper) / width, ids)
}

#' Position of points relative to a region
#'
#' `region_margin()` is `1 - norm(z)`: 1 at the centre, 0 on the boundary and
#' negative outside.
#'
#' @param region A region.
#' @param u (`matrix`) One row per point. Column names are optional but must
#'   match if present.
#' @param tolerance (`numeric(1)`) How far outside a point may lie and still
#'   count as inside, as a share of the distance from the centre to the
#'   boundary. The default covers solver accuracy and the gap left by
#'   `widen_to_cells()`.
#' @return One value per row of `u`.
#' @noRd
region_margin <- function(region, u) {
  check_points(u, region$ids, "u")
  z <- unit_to_canonical(region, u)
  1 - if (region$shape == "ellipsoid") sqrt(rowSums(z^2)) else row_max(abs(z))
}

region_contains <- function(region, u, tolerance = 1e-5) {
  region_margin(region, u) >= -tolerance
}

#' Bounding box of a region
#'
#' @param region A region.
#' @param clip (`logical(1)`) Clip the bounds to \[0, 1\]? This can be larger
#'   than the bounding box of the part inside the cube. Where the region lies
#'   entirely outside, both bounds are equal.
#' @return A list with the named vectors `lower` and `upper`.
#' @noRd
region_bounds <- function(region, clip = FALSE) {
  half_width <- if (region$shape == "ellipsoid") {
    sqrt(rowSums(region$inverse^2))
  } else {
    rowSums(abs(region$inverse))
  }
  bounds <- list(lower = region$centre - half_width, upper = region$centre + half_width)
  if (clip) lapply(bounds, function(x) pmin(pmax(x, 0), 1)) else bounds
}

#' Semi-axes of an ellipsoid
#'
#' @param region A region of shape `"ellipsoid"`.
#' @return A list with the semi-axes' `length`, longest first, and their
#'   `directions` as the columns of a matrix.
#' @noRd
region_axes <- function(region) {
  if (region$shape != "ellipsoid") {
    stop("Only an ellipsoid has semi-axes, not a ", region$shape, ".", call. = FALSE)
  }
  # the eigenvalues of the inverse are the semi-axes themselves, no square root
  axes <- eigen(region$inverse, symmetric = TRUE)
  rownames(axes$vectors) <- region$ids
  list(length = axes$values, directions = axes$vectors)
}

#' Volume of a region
#'
#' The clipped volume is exact if the region lies inside the cube, covers it, or
#' is a box. Otherwise 2^17 evenly spread points are counted. They come from a
#' fixed sequence, so the result is always the same and the random number
#' generator is not involved.
#'
#' For regions fitted to points in 2 to 10 dimensions, the relative error was
#' below 0.3% in 95% of cases and about 1% at worst. It grows without limit as
#' the share of the region inside the cube approaches 0, but the absolute error
#' stays small.
#'
#' @param region A region.
#' @param clip (`logical(1)`) Only the part inside \[0, 1\]^p, that is, the share
#'   of the search space? With `FALSE`, the exact volume of the whole region.
#' @return A number.
#' @noRd
region_volume <- function(region, clip = TRUE) {
  p <- length(region$ids)
  log_unit <- if (region$shape == "ellipsoid") {
    p / 2 * log(pi) - lgamma(p / 2 + 1)
  } else {
    p * log(2)
  }
  whole <- exp(log_unit - as.double(determinant(region$A)$modulus))
  if (!clip) {
    return(whole)
  }
  bounds <- region_bounds(region, clip = TRUE)
  box <- prod(bounds$upper - bounds$lower)
  if (region$shape == "box" || box == 0) {
    return(box)
  }
  # count from the smaller of the two, which loses fewer points
  if (whole <= box) {
    u <- canonical_to_unit(region, spread_points(2^17, p, region$shape))
    whole * mean(rowSums(u < 0 | u > 1) == 0)
  } else {
    z <- spread_points(2^17, p, "box")
    u <- canonical_to_unit(region_box(bounds$lower, bounds$upper), z)
    box * mean(region_contains(region, u, tolerance = 1e-10))
  }
}

# Points spread evenly over the canonical shape: multiples of the square roots
# of primes, modulo 1
spread_points <- function(n, p, shape) {
  x <- outer(seq_len(n), sqrt(first_primes(p + 1))) %% 1
  z <- x[, -1, drop = FALSE]
  if (shape != "ellipsoid") {
    return(2 * z - 1)
  }
  z <- stats::qnorm(pmax(z, 1e-300))
  z / sqrt(rowSums(z^2)) * x[, 1]^(1 / p)
}

first_primes <- function(n) {
  primes <- 2
  candidate <- 3
  while (length(primes) < n) {
    if (all(candidate %% primes != 0)) primes <- c(primes, candidate)
    candidate <- candidate + 2
  }
  primes
}

#' Draw points uniformly from a region inside the unit cube
#'
#' Draws uniformly from the canonical shape, maps the points back and rejects
#' those outside \[0, 1\]^p. Uses R's random number generator.
#'
#' @param region A region.
#' @param n (`integer(1)`) Number of points.
#' @return A matrix with `n` rows and one named column per parameter. An error
#'   if fewer than about 1 in 10,000 points of the region lie in the cube.
#' @noRd
region_sample <- function(region, n) {
  n <- checkmate::assert_count(n, coerce = TRUE)
  p <- length(region$ids)
  accepted <- list(matrix(0, 0, p, dimnames = list(NULL, region$ids)))
  found <- 0
  drawn <- 0
  while (found < n) {
    # 10% more than needed at the acceptance rate so far
    batch <- ceiling(1.1 * (n - found) * (drawn + 1) / (found + 1)) + 10
    batch <- min(batch, 1e5)
    u <- canonical_to_unit(region, sample_canonical(batch, p, region$shape))
    u <- u[rowSums(u < 0 | u > 1) == 0, , drop = FALSE]
    accepted <- c(accepted, list(u))
    found <- found + nrow(u)
    drawn <- drawn + batch
    if (drawn >= 1e6 && found < 1e-4 * drawn) {
      stop(
        "Almost all of the region lies outside the original bounds (", found, " of ",
        format(drawn, big.mark = ",", scientific = FALSE),
        " points inside), so it cannot be sampled.", call. = FALSE
      )
    }
  }
  do.call(rbind, accepted)[seq_len(n), , drop = FALSE]
}

sample_canonical <- function(n, p, shape) {
  if (shape != "ellipsoid") {
    return(matrix(stats::runif(n * p, -1, 1), n, p))
  }
  z <- matrix(stats::rnorm(n * p), n, p)
  z / sqrt(rowSums(z^2)) * stats::runif(n)^(1 / p)
}

#' Map the cube \[-1, 1\]^p onto a region and back
#'
#' For search spaces. The map is linear for a box and a parallelotope. For an
#' ellipsoid the cube is first pulled onto the ball, which does not spread points
#' evenly, so never use this for uniform sampling.
#'
#' Nothing is clipped: if the region reaches outside \[0, 1\]^p, so do the
#' results, and callers must clip them.
#'
#' @param region A region.
#' @param z (`matrix`) One row per point in the cube.
#' @param u (`matrix`) One row per point in `u`.
#' @return `cube_to_unit()` returns `u` with named columns, `unit_to_cube()`
#'   returns `z`. Points outside the region map to points outside the cube.
#' @noRd
cube_to_unit <- function(region, z) {
  check_points(z, region$ids, "z", named = FALSE)
  if (region$shape == "ellipsoid") {
    z <- z / norm_ratio(z)
  }
  canonical_to_unit(region, z)
}

unit_to_cube <- function(region, u) {
  check_points(u, region$ids, "u")
  z <- unname(unit_to_canonical(region, u))
  if (region$shape == "ellipsoid") z * norm_ratio(z) else z
}

# ||z||_2 / ||z||_inf per row, 1 for a row of zeros. It depends on the direction
# only, so the same factor maps the cube to the ball and back.
norm_ratio <- function(z) {
  largest <- row_max(abs(z))
  largest[largest == 0] <- 1
  ratio <- sqrt(rowSums((z / largest)^2))
  ratio[ratio == 0] <- 1
  ratio
}

#' Widen a box to whole integer cells
#'
#' A bound through a stored integer cuts its cell, so the end values would be
#' drawn too rarely. This moves the bounds of integer parameters to the outer
#' edges of the cells they lie in. An upper edge belongs to the next integer, so
#' both bounds are then pulled inwards by 1e-6 of the cell width, or by the
#' rounding error if that is larger, as it is for very large integers.
#'
#' 0 on a log scale is stored on the lower edge of its cell. It ends up outside
#' the box by this gap, which the tolerance of `region_contains()` covers.
#'
#' @param lower,upper (`numeric()`) Bounds in `u`, one value per parameter in
#'   the order of the `ParamSet`. They may be equal. Integer bounds outside
#'   \[0, 1\] count as the first or last integer.
#' @param spec Result of `scaling_spec()`.
#' @return A list with the named vectors `lower` and `upper`. Continuous
#'   parameters are unchanged.
#' @noRd
widen_to_cells <- function(lower, upper, spec) {
  p <- length(spec$ids)
  checkmate::assert_numeric(lower, finite = TRUE, any.missing = FALSE, len = p)
  checkmate::assert_numeric(upper, finite = TRUE, any.missing = FALSE, len = p)
  if (any(lower > upper)) {
    stop("`lower` must not exceed `upper`.", call. = FALSE)
  }
  bounds <- rbind(lower, upper, deparse.level = 0)
  colnames(bounds) <- spec$ids
  ends <- unit_to_original(bounds, spec, clip = TRUE)
  for (id in spec$ids[spec$integer]) {
    first <- cell_edges(ends[[id]][1], id, spec)
    last <- cell_edges(ends[[id]][2], id, spec)
    range <- c(spec$lower[[id]], spec$upper[[id]])
    rounding <- max(1e-14, 8 * .Machine$double.eps * max(abs(range)) / diff(range))
    bounds[1, id] <- first[1] + max(1e-6 * diff(first), rounding)
    bounds[2, id] <- last[2] - max(1e-6 * diff(last), rounding)
  }
  list(lower = bounds[1, ], upper = bounds[2, ])
}

# lower and upper edges in `u` of the cells that belong to the integers k, one
# column per integer
cell_edges <- function(k, id, spec) {
  edges <- if (spec$logscale[[id]]) {
    rbind(log(pmax(k, 0.5)), log(k + 1))
  } else {
    rbind(k - 0.5, k + 0.5)
  }
  (edges - spec$lower[[id]]) / (spec$upper[[id]] - spec$lower[[id]])
}

canonical_to_unit <- function(region, z) {
  u <- translate(tcrossprod(z, region$inverse), region$centre)
  dimnames(u) <- list(NULL, region$ids)
  u
}

unit_to_canonical <- function(region, u) translate(tcrossprod(u, region$A), region$b)

# add a vector to every row
translate <- function(x, by) x + repeat_each(by, nrow(x))

# rep(x, each = times), but three times as fast, which matters in the searches
repeat_each <- function(x, times) rep.int(x, rep.int(times, length(x)))

row_max <- function(x) {
  do.call(pmax, lapply(seq_len(ncol(x)), function(j) x[, j]))
}

check_points <- function(x, ids, name, named = TRUE) {
  checkmate::assert_matrix(x, mode = "numeric", ncols = length(ids), .var.name = name)
  if (!all(is.finite(x))) {
    stop("`", name, "` has missing or infinite values. All must be finite.", call. = FALSE)
  }
  if (named && !is.null(colnames(x)) && !identical(colnames(x), ids)) {
    stop(
      "The column names of `", name, "` must be ", quote_names(ids), ", in this order.",
      call. = FALSE
    )
  }
}
