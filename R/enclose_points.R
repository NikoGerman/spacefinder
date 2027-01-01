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
# The problem is convex and is solved with a barrier method: Newton steps on
#
#   -t log det A - sum(log(slack)) - log det(2 / min_width I - A)
#
# for growing t. The slack is 1 - ||z||^2 for each point of an ellipsoid, and
# 1 - z_k^2 for each point and each k of a parallelotope. Every step stays
# strictly inside the constraints, so the result always contains the points, and
# the distance from the optimum is at most (number of slacks + p) / t.
#
# The unknowns are stored as the symmetric matrix B = [A b; b' 0], so that
# (z, .) = (u, 1) B. The last column of that product is not used.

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
#'   region open (its Lagrange multiplier). They sum to at most p, and are close
#'   to 0 for points away from the boundary.
#' @noRd
enclose_points <- function(u, min_width, gap = 1e-6, give_up = Inf,
                           distance = spread_norm(u, rep(1, nrow(u)), min_width),
                           shape = "ellipsoid") {
  p <- ncol(u)
  n <- nrow(u)
  # Few points touch the region. Start with the outermost ones and add those
  # that end up outside.
  size <- p * (p + 3)
  active <- seq_len(n)
  if (n > 1.5 * size) {
    active <- order(-distance)[seq_len(size + 4)]
  }
  repeat {
    fit <- solve_barrier(u[active, , drop = FALSE], min_width, gap, give_up, shape)
    if (is.null(fit)) {
      return(NULL)
    }
    if (shape == "parallelotope") {
      # The best b for this A. It matters where the minimum width leaves room.
      z <- u %*% fit$A
      fit$b <- -(apply(z, 2, min) + apply(z, 2, max)) / 2
    }
    norm <- fit_norm(fit, u, shape)
    missed <- setdiff(which(norm > 1 + gap / (4 * p)), active)
    if (length(missed) == 0) break
    furthest <- order(-norm[missed])[seq_len(min(length(missed), size / 2))]
    active <- c(active, missed[furthest])
  }
  scale <- max(norm, 1)
  pull <- numeric(n)
  pull[active] <- fit$pull
  list(
    A = fit$A / scale, b = fit$b / scale,
    log_volume = fit$log_volume + p * log(scale), pull = pull
  )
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
stretch <- function(x, by) x * rep(by, each = nrow(x))

solve_barrier <- function(u, min_width, gap, give_up, shape) {
  p <- ncol(u)
  m <- nrow(u)
  own <- seq_len(p)
  largest <- 2 / min_width
  centre <- (apply(u, 2, min) + apply(u, 2, max)) / 2
  # without centring, A and b nearly cancel for a tiny ellipsoid far from 0
  u <- cbind(translate(u, -centre), 1, deparse.level = 0)

  # One unknown per pair i <= j, which fills B[i, j] and B[j, i]. The last pair is
  # the fixed 0. A diagonal element would be counted twice, hence the factor 0.5.
  pair <- which(upper.tri(diag(p + 1), diag = TRUE), arr.ind = TRUE)
  pair <- unname(pair[-nrow(pair), , drop = FALSE])
  i <- pair[, 1]
  j <- pair[, 2]
  half <- ifelse(i == j, 0.5, 1)
  halves <- 2 * tcrossprod(half)
  u_i <- stretch(u[, i, drop = FALSE], half)
  u_j <- stretch(u[, j, drop = FALSE], half)
  first_p <- diag(rep(1:0, c(p, 1)))
  # second derivative of tr(X B Y B) / 2 for symmetric X and Y
  curvature <- function(X, Y) X[i, i] * Y[j, j] + X[i, j] * Y[j, i]
  # pairs that make up B[, k], one column per k
  column <- matrix(0L, p + 1, p + 1)
  column[pair] <- column[pair[, 2:1]] <- seq_along(i)
  # gradient and Hessian of -sum(log(slack))
  slack_terms <- if (shape == "ellipsoid") {
    function(z, slack) {
      slope <- (z[, i, drop = FALSE] * u_j + z[, j, drop = FALSE] * u_i) / slack
      moments <- crossprod(u / sqrt(slack))
      list(
        gradient = 2 * colSums(slope),
        hessian = 4 * crossprod(slope) +
          halves * (curvature(first_p, moments) + curvature(moments, first_p))
      )
    }
  } else {
    function(z, slack) {
      gradient <- numeric(length(i))
      hessian <- matrix(0, length(i), length(i))
      for (k in own) {
        # z[, k] is u %*% B[, k]
        at <- column[, k]
        gradient[at] <- gradient[at] + crossprod(u, 2 * z[, k] / slack[, k])
        hessian[at, at] <- hessian[at, at] +
          crossprod(u * (sqrt(2 * (1 + z[, k]^2)) / slack[, k]))
      }
      list(gradient = gradient, hessian = hessian)
    }
  }
  pad <- function(axes, values) {
    out <- matrix(0, p + 1, p + 1)
    out[own, own] <- axes %*% (t(axes) / values)
    out
  }

  # NULL if a constraint is violated
  evaluate <- function(B) {
    axes <- eigen(B[own, own, drop = FALSE], symmetric = TRUE)
    if (axes$values[p] <= 0 || axes$values[1] >= largest) {
      return(NULL)
    }
    z <- u %*% B
    z[, p + 1] <- 0
    slack <- 1 - if (shape == "ellipsoid") rowSums(z^2) else z[, own, drop = FALSE]^2
    if (min(slack) <= 0) {
      return(NULL)
    }
    list(
      B = B, z = z, slack = slack, axes = axes, log_volume = -sum(log(axes$values)),
      barrier = -sum(log(slack)) - sum(log(largest - axes$values))
    )
  }

  # one Newton step, or NULL if it would not help any more
  improve <- function(now, t) {
    inverse <- pad(now$axes$vectors, now$axes$values)
    upper <- pad(now$axes$vectors, largest - now$axes$values)
    terms <- slack_terms(now$z, now$slack)
    gradient <- terms$gradient + 2 * half * (upper - t * inverse)[pair]
    hessian <- terms$hessian +
      halves * (t * curvature(inverse, inverse) + curvature(upper, upper))
    unit <- 1 / sqrt(diag(hessian))
    root <- tryCatch(chol(hessian * tcrossprod(unit)), error = function(e) NULL)
    if (is.null(root)) {
      # rounding error dominates; the current point is feasible
      return(NULL)
    }
    step <- -unit * backsolve(root, backsolve(root, unit * gradient, transpose = TRUE))
    decrease <- -sum(gradient * step)
    if (decrease < gap) {
      return(NULL)
    }
    change <- matrix(0, p + 1, p + 1)
    change[pair] <- change[pair[, 2:1]] <- step
    for (size in 2^-(0:30)) {
      after <- evaluate(now$B + size * change)
      if (!is.null(after) && t * (after$log_volume - now$log_volume) +
        after$barrier - now$barrier < -0.1 * size * decrease) {
        return(after)
      }
    }
    NULL
  }

  # a ball around all points
  radius <- 1.5 * max(sqrt(rowSums(u[, own, drop = FALSE]^2)), min_width / 2)
  B <- diag(rep(c(1 / radius, 0), c(p, 1)))
  now <- evaluate(B)
  constraints <- length(now$slack) + p
  t <- constraints
  last <- constraints / gap
  repeat {
    while (!is.null(after <- improve(now, t))) now <- after
    # the factor covers that the Newton steps stop slightly early
    if (now$log_volume - 1.3 * constraints / t > give_up) {
      return(NULL)
    }
    if (t >= last) break
    t <- min(20 * t, last)
  }
  A <- now$B[own, own, drop = FALSE]
  list(
    A = A, b = now$B[own, p + 1] - drop(A %*% centre),
    log_volume = now$log_volume,
    pull = if (shape == "ellipsoid") {
      2 / (t * now$slack)
    } else {
      rowSums(2 * abs(now$z[, own, drop = FALSE]) / (t * now$slack))
    }
  )
}
