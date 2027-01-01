# Smallest ellipsoid or parallelotope around points, without an external solver.
#
# The problem in z = A u + b, with A symmetric and positive definite:
#
#   minimise    -log det A                (the log volume, up to a constant)
#   subject to  norm(A u + b) <= 1        for every point u
#               eigenvalues of A <= 2 / min_width
#
# The norm is ||z||_2 for an ellipsoid and max|z| for a parallelotope. The last
# line keeps the region at least `min_width` wide in every direction, because it
# contains the ellipsoid ||z||_2 <= 1, whose semi-axes are the eigenvalues of
# A^-1. It also gives the problem a solution if the points lie in a plane or are
# all the same.
#
# The problem is convex and is solved with a barrier method, which minimises
#
#   -t log det A - sum(log(slack)) - log det(2 / min_width I - A)
#
# for growing t. The slack is 1 - ||z||^2 for each point of an ellipsoid, and
# 1 - z_k^2 for each point and each k of a parallelotope. Every step stays
# strictly inside the constraints, so the result always contains the points, and
# the distance from the optimum is at most (number of slacks + p) / t.
#
# Each sum is minimised with Newton-like steps in the symmetric matrix
# B = [A b; b' 0], where (z, .) = (u, 1) B; the last column of that product is not
# used. Training solves hundreds of these problems, so this part is written in C,
# see src/enclose_points.c.

#' Smallest ellipsoid or parallelotope around points
#'
#' @param u (`matrix`) One row per point.
#' @param min_width (`numeric(1)`) Smallest width in every direction.
#' @param gap (`numeric(1)`) Accuracy: about how much larger than the optimum the
#'   log volume may be. The default means a volume within about 0.0001%.
#' @param give_up (`numeric(1)`) Stop as soon as it is certain that the log volume
#'   is larger than this.
#' @param distance (`numeric()`) A guess of how far out each point is, to find the
#'   ones that matter. It affects only the speed.
#' @param shape (`character(1)`) `"ellipsoid"` or `"parallelotope"`. For the
#'   latter, `A` is symmetric too, so the result depends on the axes of `u`, see
#'   `enclose_in_frames()`.
#' @return `NULL` after giving up, otherwise a list with `A`, `b`, `log_volume`
#'   (-log det A) and `pull`, one value per point: how strongly it holds the
#'   region open (its Lagrange multiplier). They sum to about p at most, and are close
#'   to 0 for points away from the boundary.
#' @noRd
enclose_points <- function(u, min_width, gap = 1e-6, give_up = Inf,
                           distance = spread_norm(u, rep(1, nrow(u)), min_width),
                           shape = "ellipsoid") {
  if (solver$choice == "R" || is.null(solver$compiled)) {
    return(enclose_points_r(u, min_width, gap, give_up, distance, shape))
  }
  solver$compiled(u, min_width, gap, give_up, distance, shape == "ellipsoid")
}

# `compiled` calls the C code, or is NULL if the package was installed without it, see
# .onLoad(). `choice` is the learner's setting `solver` during training.
solver <- new.env(parent = emptyenv())
solver$compiled <- NULL
solver$choice <- "auto"

# evaluate `code` with the solver "auto", "C" or "R"
with_solver <- function(choice, code) {
  if (choice == "C" && is.null(solver$compiled)) {
    stop(
      "`solver = \"C\"` is not available, because spacefinder was installed without its C ",
      "code. Use `solver = \"auto\"` or \"R\", or install it again with a compiler.",
      call. = FALSE
    )
  }
  before <- solver$choice
  on.exit(solver$choice <- before)
  solver$choice <- choice
  code
}

# norm(A u + b) per point, for a symmetric A
fit_norm <- function(fit, u, shape = "ellipsoid") {
  z <- translate(u %*% fit$A, fit$b)
  if (shape == "ellipsoid") sqrt(rowSums(z^2)) else row_max(abs(z))
}

# Distance of each point from the weighted mean, measured by the weighted
# covariance. With the `pull` of the smallest ellipsoid as weights, this is
# proportional to its norm.
spread_norm <- function(u, weight, min_width) {
  weight <- weight / sum(weight)
  centred <- translate(u, -colSums(u * weight))
  axes <- eigen(crossprod(centred * weight, centred), symmetric = TRUE)
  variance <- pmax(axes$values, min_width^2 / (4 * ncol(u)))
  sqrt(rowSums(stretch(centred %*% axes$vectors, 1 / sqrt(variance))^2))
}

# multiply every row by a vector, see translate()
stretch <- function(x, by) x * repeat_each(by, nrow(x))
