# A version of src/enclose_points.c in R, as an independent reference for the tests.
# It was the solver of the package before the C code. It is plain Newton (the C code
# is primal-dual), uses eigenvalues instead of Cholesky factors, and always works
# with all points.

stretch <- function(x, by) x * rep(by, each = nrow(x))

reference_barrier <- function(u, min_width, gap = 1e-6, give_up = Inf, shape = "ellipsoid") {
  p <- ncol(u)
  m <- nrow(u)
  own <- seq_len(p)
  largest <- 2 / min_width
  centre <- (apply(u, 2, min) + apply(u, 2, max)) / 2
  # without centring, A and b nearly cancel for a tiny ellipsoid far from 0
  u <- cbind(sweep(u, 2, centre), 1, deparse.level = 0)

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
