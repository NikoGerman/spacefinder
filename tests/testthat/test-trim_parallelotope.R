named <- function(u) {
  colnames(u) <- letters[seq_len(ncol(u))]
  u
}

rotate <- function(degrees) {
  turn <- degrees * pi / 180
  cbind(c(cos(turn), sin(turn)), c(-sin(turn), cos(turn)))
}

# corners of the cube [-1, 1]^p
corners <- function(p) unname(as.matrix(expand.grid(rep(list(c(-1, 1)), p))))

on_cran <- function() !identical(Sys.getenv("NOT_CRAN"), "true")

max_norm <- function(fit, u) max(abs(sweep(u %*% t(fit$A), 2, -fit$b)))

log_size <- function(u, min_width = 0.01) enclose_in_frames(u, min_width)$log_volume

# --- the convex problem, in given axes ---------------------------------------

# Weak duality: a lower bound of -log det A over all symmetric A > 0 that satisfy
# the constraints. It holds for any matrix `pull` with columns that sum to 0.
dual_bound <- function(u, pull, min_width) {
  G <- crossprod(u, pull)
  d <- eigen((G + t(G)) / 2, TRUE, only.values = TRUE)$values
  smallest <- min_width / 2
  logs <- ifelse(d >= smallest, log(pmax(d, smallest)), log(smallest) + d / smallest - 1)
  sum(logs) + ncol(u) - sum(abs(pull))
}

# Multipliers from the optimality conditions, without the solver: only points on
# a side pull, A^-1 is the symmetric part of u' pull, and the columns of pull sum
# to 0. Any error only makes the bound lower.
pull_from_contacts <- function(u, fit) {
  p <- ncol(u)
  z <- sweep(u %*% fit$A, 2, -fit$b)
  touch <- which(abs(z) > 1 - 1e-5, arr.ind = TRUE)
  equations <- apply(touch, 1, function(at) {
    G <- matrix(0, p, p)
    G[, at[2]] <- u[at[1], ]
    c((G + t(G)) / 2, diag(p)[at[2], ])
  })
  y <- qr.coef(qr(matrix(equations, ncol = nrow(touch))), c(solve(fit$A), numeric(p)))
  y[is.na(y) | y * z[touch] < 0] <- 0
  pull <- matrix(0, nrow(u), p)
  pull[touch] <- y
  up <- colSums(pmax(pull, 0))
  down <- colSums(pmax(-pull, 0))
  even <- (up + down) / 2
  sweep(pmax(pull, 0), 2, ifelse(up > 0, even / up, 0), "*") -
    sweep(pmax(-pull, 0), 2, ifelse(down > 0, even / down, 0), "*")
}

test_that("the dual gives a valid lower bound", {
  withr::with_seed(1, for (i in 1:50) {
    u <- matrix(runif(24), 8)
    pull <- scale(matrix(rnorm(24), 8), scale = FALSE) * rexp(1, 5)
    half <- max(abs(u - 0.5))
    expect_lte(dual_bound(u, pull, 0.1), 3 * log(half))
  })
})

test_that("the smallest symmetric fit is found, as its dual proves", {
  withr::with_seed(2, for (p in c(1, 2, 3, 5)) {
    for (n in c(p + 3, 60, 60)) {
      u <- matrix(runif(n * p), n)
      fit <- enclose_points(u, 1e-3, shape = "parallelotope")
      expect_lte(max_norm(fit, u), 1 + 1e-12)
      expect_equal(fit$A, t(fit$A))
      expect_equal(fit$log_volume, -as.double(determinant(fit$A)$modulus))
      expect_equal(sum(fit$pull), p, tolerance = 1e-3)
      gap <- fit$log_volume - dual_bound(u, pull_from_contacts(u, fit), 1e-3)
      expect_lt(gap, 1e-4)
      expect_gt(gap, -1e-9)
    }
  })
})

test_that("a sheared shape is recovered from its corners", {
  # every parallelotope around the corners contains the whole shape, so it is the
  # smallest one of all
  withr::with_seed(3, for (p in c(2, 4)) {
    turn <- qr.Q(qr(matrix(rnorm(p^2), p)))
    P <- turn %*% (t(turn) * seq(3, 12, length.out = p))
    centre <- rep(0.5, p)
    u <- named(sweep(corners(p) %*% solve(P), 2, -centre))
    inner <- sweep(matrix(runif(20 * p, -1, 1), 20) %*% solve(P), 2, -centre)
    fit <- enclose_in_frames(rbind(u, inner), 0.01)
    expect_equal(unname(fit$A), P, tolerance = 1e-4)
    expect_equal(fit$b, -drop(P %*% centre), tolerance = 1e-4)
  })
})

# --- several frames ------------------------------------------------------------

test_that("the area of a rectangle does not depend on its rotation", {
  inner <- withr::with_seed(4, matrix(runif(600, -1, 1), 300))
  volume <- function(z, degrees) {
    u <- 0.5 + tcrossprod(sweep(z, 2, c(0.3, 0.05), "*"), rotate(degrees))
    log_size(named(u))
  }
  angles <- c(0, 15, 30, 45, 60, 75)
  exact <- vapply(angles, volume, numeric(1), z = rbind(corners(2), inner))
  expect_equal(exact, rep(log(0.3 * 0.05), 6), tolerance = 1e-5)
  # without its corners, the axes have to be estimated
  sampled <- exp(vapply(angles, volume, numeric(1), z = inner))
  expect_lt(max(sampled) / min(sampled), 1.05)
  expect_lt(max(sampled), 1.05 * 0.3 * 0.05)
  # the names are not in alphabetical order
  u <- 0.5 + tcrossprod(sweep(corners(2), 2, c(0.3, 0.05), "*"), rotate(30))
  colnames(u) <- c("b", "a")
  expect_equal(log_size(u), log(0.3 * 0.05), tolerance = 1e-5)
})

test_that("the axes of a tilted square or cube are found", {
  # It is about equally long in all directions, so the estimated axes are useless:
  # without turning them, the volume is up to 1.6 (square) or 5 times too large
  withr::with_seed(12, {
    for (degrees in c(10, 30, 45, 80)) {
      z <- rbind(corners(2), matrix(runif(200, -1, 1), 100))
      u <- named(0.5 + tcrossprod(sweep(z, 2, c(0.2, 0.18), "*"), rotate(degrees)))
      expect_lt(exp(log_size(u)) / (0.2 * 0.18), 1.05)
    }
    for (p in c(3, if (!on_cran()) 5)) {
      turn <- qr.Q(qr(matrix(rnorm(p^2), p)))
      u <- named(0.5 + 0.2 * tcrossprod(matrix(runif(200 * p, -1, 1), 200), turn))
      expect_lt(exp(log_size(u)) / 0.2^p, 1.05)
    }
  })
})

test_that("it is never larger than a box or the fit in the original axes", {
  withr::with_seed(5, for (i in 1:15) {
    p <- sample(1:5, 1)
    n <- sample(c(1, 4, 40), 1)
    u <- named(matrix(runif(n * p), n) %*% matrix(rnorm(p^2, sd = 0.3), p) + 0.5)
    if (i %% 3 == 0) u <- round(4 * u) / 4
    fit <- enclose_in_frames(u, 0.05)
    expect_lte(max_norm(fit, u), 1 + 1e-9)
    width <- pmax(apply(u, 2, max) - apply(u, 2, min), 0.05)
    expect_lte(fit$log_volume, sum(log(width / 2)) + 1e-4)
    original <- enclose_points(u, 0.05, shape = "parallelotope")
    expect_lte(fit$log_volume, original$log_volume + 1e-4)
    # A = P V', with P symmetric and at least the minimum width in all directions
    P <- fit$A %*% fit$frame
    expect_equal(P, t(P))
    expect_equal(crossprod(fit$frame), diag(p))
    expect_lte(max(eigen(P, TRUE, only.values = TRUE)$values), 40 * (1 + 1e-9))
    expect_gt(min(eigen(P, TRUE, only.values = TRUE)$values), 0)
  })
})

test_that("each frame is needed, and equal ones are skipped", {
  fits <- function(u) {
    vapply(candidate_frames(u, 0.01), function(frame) {
      enclose_points(u %*% frame, 0.01, shape = "parallelotope")$log_volume
    }, numeric(1))
  }
  # which frame is clearly best differs between random point sets
  best <- vapply(1:12, function(seed) {
    volume <- fits(withr::with_seed(seed, named(matrix(runif(24), 12))))
    if (min(volume) < sort(volume)[2] - 0.01) which.min(volume) else 0L
  }, integer(1))
  expect_true(all(1:3 %in% best))
  # an upright rectangle has the same axes three times
  u <- named(0.5 + sweep(corners(2), 2, c(0.3, 0.05), "*"))
  expect_length(candidate_frames(u, 0.01), 1)
  expect_length(candidate_frames(named(matrix(runif(5), 5)), 0.01), 1)
})

test_that("points without an extent in some direction get the minimum width", {
  one <- named(cbind(0.3, 0.6))
  fit <- enclose_in_frames(one, 0.02)
  expect_equal(unname(fit$A), diag(100, 2), tolerance = 1e-5)
  expect_equal(fit$b, c(-30, -60), tolerance = 1e-5)
  x <- seq(0.2, 0.8, length.out = 9)
  # a constant column
  expect_equal(log_size(named(cbind(x, 0.5))), log(0.3 * 0.005), tolerance = 1e-5)
  # A diagonal line: two corners of a diamond are its ends. Its area is half that
  # of the rectangle along the line.
  expect_equal(log_size(named(cbind(x, x))), log(0.3 * 0.005), tolerance = 1e-5)
  # points closer than the minimum width
  close <- named(cbind(0.5 + c(0, 0, 0, 0.004), 0.5))
  fit <- enclose_in_frames(close, 0.01)
  expect_equal(fit$log_volume, 2 * log(0.005), tolerance = 1e-5)
  # centred, although most points lie on one side
  expect_equal(-solve(fit$A, fit$b), c(0.502, 0.5), tolerance = 1e-5)
})

# --- leaving out points --------------------------------------------------------

random_set <- function(n, p, kind) {
  u <- named(matrix(runif(n * p), n, p))
  if (kind == "cluster") {
    far <- seq_len(sample(0:2, 1))
    u[] <- 0.4 + (u - 0.5) / 5
    u[, p] <- (u[, p] + u[, 1]) / 2
    u[far, ] <- runif(length(far) * p)
  } else if (kind == "integer") {
    u[] <- (floor(6 * u) + 0.5) / 6
  }
  u
}

# Volume relative to the smallest one over all choices of points. It can be
# slightly below 1, because keeping more points can lead to better axes.
excess <- function(cases, n, p, out) {
  vapply(rep_len(c("uniform", "cluster", "integer"), cases), function(kind) {
    u <- random_set(n, p, kind)
    kept <- trim_parallelotope(u, rep(1 / n, n), out / n, 0.01)
    expect_lte(sum(!kept), out)
    best <- min(utils::combn(n, n - out, function(i) log_size(u[i, , drop = FALSE])))
    exp(log_size(u[kept, , drop = FALSE]) - best)
  }, numeric(1))
}

test_that("the parallelotope is close to the smallest possible", {
  ratio <- withr::with_seed(1, excess(3, 7, 2, 2))
  expect_gte(min(ratio), 0.9)
  expect_gte(mean(ratio < 1.003), 0.8)
  expect_lte(mean(ratio), 1.03)
})

test_that("the parallelotope is close to the smallest possible, more cases", {
  skip_on_cran()
  ratio <- withr::with_seed(2, c(excess(6, 9, 2, 2), excess(3, 8, 3, 2)))
  expect_gte(min(ratio), 0.9)
  expect_gte(mean(ratio < 1.003), 0.8)
  expect_lte(mean(ratio), 1.03)
})

test_that("improving the starts makes the result smaller", {
  # the best start alone is 6% larger
  u <- withr::with_seed(25, named(matrix(runif(80), 40)))
  kept <- trim_parallelotope(u, rep(1 / 40, 40), 0.15, 0.01)
  expect_lt(log_size(u[kept, ]), -1.965 + 0.02)
})

test_that("the result is not larger than what the other searches keep", {
  withr::with_seed(6, for (kind in c("cluster", "uniform")) {
    u <- random_set(35, 2, kind)
    weight <- rep(1 / 35, 35)
    volume <- function(kept) log_size(u[kept, ])
    found <- volume(trim_parallelotope(u, weight, 0.15, 0.01))
    expect_lte(found, volume(trim_box(u, u, weight, 0.15, 0.01)) + 1e-4)
    # it starts from a quicker search for the ellipsoid
    expect_lte(found, volume(trim_ellipsoid(u, weight, 0.15, 0.01)) + 0.05)
  })
})

test_that("points outside a tilted rectangle are found", {
  inner <- withr::with_seed(7, rbind(corners(2), matrix(runif(66, -1, 1), 33)))
  u <- 0.5 + tcrossprod(sweep(inner, 2, c(0.4, 0.05), "*"), rotate(30))
  # each value on its own is common
  u <- named(rbind(u, c(0.25, 0.65), c(0.7, 0.4), c(0.3, 0.62)))
  kept <- trim_parallelotope(u, rep(1 / 40, 40), 3 / 40, 0.01)
  expect_identical(which(!kept), 38:40)
  expect_equal(log_size(u[kept, ]), log(0.4 * 0.05), tolerance = 1e-5)
})

test_that("with one parameter the result is the shortest interval", {
  withr::with_seed(8, for (kind in c("uniform", "integer")) {
    u <- random_set(25, 1, kind)
    kept <- trim_parallelotope(u, rep(1 / 25, 25), 0.2, 0.01)
    expect_identical(kept, trim_box(u, u, rep(1 / 25, 25), 0.2, 0.01))
    expect_equal(log_size(u[kept, , drop = FALSE]), log(diff(range(u[kept])) / 2),
      tolerance = 1e-5)
  })
})

test_that("the order of points and parameters does not matter", {
  withr::with_seed(9, {
    u <- random_set(35, 2, "integer")
    weight <- runif(35)
    weight <- weight / sum(weight)
    kept <- trim_parallelotope(u, weight, 0.15, 0.01)
    i <- sample(35)
    j <- 2:1
    expect_identical(trim_parallelotope(u[i, j], weight[i], 0.15, 0.01), kept[i])
    # the same region, not only the same volume
    fit <- enclose_in_frames(u[kept, ], 0.01)
    other <- enclose_in_frames(u[i, j][kept[i], ], 0.01)
    region <- new_region("parallelotope", fit$A, fit$b, colnames(u))
    turned <- new_region("parallelotope", other$A, other$b, colnames(u)[j])
    expect_equal(region_margin(turned, u[, j]), region_margin(region, u), tolerance = 1e-4)
  })
})

test_that("axes that are not unique do not make the result depend on the order", {
  # a square grid has no main direction
  u <- named(as.matrix(expand.grid(1:3, 1:3)) / 5)
  u <- rbind(u[-1, ], c(0.95, 0.9))
  kept <- trim_parallelotope(u, rep(1 / 9, 9), 0.12, 0.01)
  expect_identical(which(!kept), 9L)
  expect_identical(trim_parallelotope(u[9:1, 2:1], rep(1 / 9, 9), 0.12, 0.01), rev(kept))
})

test_that("a limit of 0.1 allows one of ten tasks despite rounding", {
  size <- c(3, 7, 9, 11, 13, 17, 19, 23, 29, 31)
  task <- rep(1:10, size)
  u <- withr::with_seed(10, named(matrix(runif(2 * length(task), 0.4, 0.5), ncol = 2)))
  u[task == 4, ] <- u[task == 4, ] + 0.4
  expect_identical(trim_parallelotope(u, 1 / (10 * size[task]), 0.1, 0.01), task != 4)
})

test_that("trimming works for points without an extent in some direction", {
  same <- named(matrix(0.3, 20, 2))
  weight <- rep(0.05, 20)
  expect_true(all(trim_parallelotope(same, weight, 0.5, 0.01)))
  expect_true(trim_parallelotope(same[1, , drop = FALSE], 1, 0.5, 0.01))
  line <- named(cbind(c(1:19, 100), c(1:19, 100)) / 100)
  expect_identical(which(!trim_parallelotope(line, weight, 0.05, 0.01)), 20L)
  expect_true(all(trim_parallelotope(line, weight, 0, 0.01)))
})

test_that("large problems work", {
  skip_on_cran()
  u <- withr::with_seed(11, random_set(3000, 8, "cluster"))
  u[1:200, ] <- withr::with_seed(12, runif(1600))
  kept <- trim_parallelotope(u, rep(1 / 3000, 3000), 0.1, 0.01)
  expect_lte(sum(!kept), 300)
  expect_true(all(!kept[1:200]))
})
