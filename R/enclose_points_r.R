# The solver of src/enclose_points.c in R, for users who prefer it or have no compiler,
# see `enclose_points()`. The tests compare the two. It solves the same problem, but
# takes plain Newton steps (the C code is primal-dual) and uses eigenvalues instead of
# Cholesky factors. If the problem changes, change both.

enclose_points_r <- function(u, min_width, gap, give_up, distance, shape) {
  check_problem(u, min_width, gap, give_up, distance)
  p <- ncol(u)
  n <- nrow(u)
  # Few points touch the region. Start with the outermost ones and add those
  # that end up outside.
  size <- p * (p + 3)
  active <- seq_len(n)
  if (n > 1.5 * size && n > size + 4) {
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
    furthest <- order(-norm[missed])[seq_len(min(length(missed), ceiling(size / 2)))]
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

# The same checks as in the C code
check_problem <- function(u, min_width, gap, give_up, distance) {
  fail <- function(...) stop(..., call. = FALSE)
  if (!is.double(u) || !is.matrix(u) || nrow(u) < 1 || ncol(u) < 1) {
    fail("`u` must be a numeric matrix with at least one row and column.")
  }
  if (!is.finite(min_width) || min_width <= 0 || !is.finite(gap) || gap <= 0) {
    fail("`min_width` and `gap` must be positive numbers.")
  }
  if (is.na(give_up)) fail("`give_up` must not be missing.")
  if (length(distance) != nrow(u)) fail("`distance` must have one number per point.")
  if (!all(is.finite(u))) fail("`u` must not have missing or infinite values.")
  if (anyNA(distance)) fail("`distance` must not have missing values.")
}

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
  if (is.null(now)) {
    stop("The values of `u` are too large.", call. = FALSE)
  }
  constraints <- length(now$slack) + p
  t <- constraints
  last <- constraints / gap
  repeat {
    # far fewer steps are needed; the limit is only a safeguard
    for (step in 1:1000) {
      after <- improve(now, t)
      if (is.null(after)) break
      now <- after
    }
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
