rotation <- function(p) qr.Q(qr(matrix(rnorm(p^2), p)))

# shortest first
semi_axes <- function(fit) 1 / eigen(fit$A, TRUE, only.values = TRUE)$values

# Largest value that weak duality allows as a lower bound of the log volume, from
# the multipliers alone. Leaving out min_width, this is the classic dual
# log det sum(pull (u - mean)(u - mean)'). The minimum width replaces log(d) by its
# tangent below the smallest squared semi-axis.
lower_bound <- function(u, pull, min_width) {
  centred <- sweep(u, 2, colSums(u * pull) / sum(pull))
  d <- eigen(crossprod(centred * sqrt(pull)), TRUE, only.values = TRUE)$values
  smallest <- min_width^2 / 4
  logs <- ifelse(d >= smallest, log(pmax(d, smallest)), log(smallest) + d / smallest - 1)
  (sum(logs) + ncol(u) - sum(pull)) / 2
}

expect_optimal <- function(u, min_width) {
  fit <- enclose_points(u, min_width)
  expect_lte(max(fit_norm(fit, u)), 1 + 1e-12)
  expect_gte(min(semi_axes(fit)), min_width / 2 * (1 - 1e-12))
  expect_true(all(fit$pull >= 0))
  expect_equal(fit$log_volume, -as.double(determinant(fit$A)$modulus))
  gap <- fit$log_volume - lower_bound(u, fit$pull, min_width)
  expect_lt(gap, 1e-5)
  expect_gt(gap, -1e-9)
}

test_that("the dual gives a valid lower bound", {
  # so that expect_optimal() does not depend on the solver: for any multipliers
  # the bound is below the volume of a known enclosing ball
  withr::with_seed(1, for (i in 1:50) {
    u <- matrix(runif(24), 8)
    radius <- max(sqrt(rowSums((u - 0.5)^2)))
    expect_lte(lower_bound(u, rexp(8), 0.1), 3 * log(radius))
  })
})

test_that("the smallest ellipsoid is found, as its dual proves", {
  withr::with_seed(2, for (p in c(1, 2, 3, 5, 10)) {
    for (n in c(p + 1, 60)) {
      expect_optimal(matrix(runif(n * p), n), 0.01)
    }
  })
  withr::with_seed(3, expect_optimal(matrix(rnorm(3000 * 4), 3000) / 10, 1e-4))
})

test_that("it is found for points without an extent in some direction", {
  withr::with_seed(4, {
    x <- runif(30)
    y <- runif(30)
    for (min_width in c(1e-4, 0.01, 1)) {
      expect_optimal(cbind(x, 0.5), min_width)
      expect_optimal(cbind(x, y, x / 2 + y / 3, 0), min_width)
      expect_optimal(matrix(0.3, 20, 3), min_width)
      expect_optimal(cbind(0.2, 0.9), min_width)
      expect_optimal(rbind(c(0, 0), c(1, 1)), min_width)
      # points closer than the minimum width
      expect_optimal(0.5 + cbind(x, y) * 1e-6, min_width)
    }
    # integer grid with repeated points
    expect_optimal((matrix(sample(4, 300, TRUE), 100) - 0.5) / 4, 0.01)
  })
})

test_that("semi-axes 3 and 1 are recovered in any rotation", {
  angle <- 2 * pi * (0:39) / 40
  for (turn in c(0, 17, 45, 90, 133) * pi / 180) {
    axes <- cbind(c(cos(turn), sin(turn)), c(-sin(turn), cos(turn)))
    # scaled into the unit cube
    u <- 0.5 + tcrossprod(cbind(3 * cos(angle), sin(angle)), axes) / 7
    fit <- enclose_points(u, 0.01)
    region <- new_region("ellipsoid", fit$A, fit$b, c("a", "b"))
    expect_equal(region_axes(region)$length, c(3, 1) / 7, tolerance = 1e-5)
    expect_equal(abs(drop(crossprod(region_axes(region)$directions, axes[, 1]))), c(1, 0),
      tolerance = 1e-5)
    expect_equal(unname(region$centre), c(0.5, 0.5), tolerance = 1e-5)
  }
})

test_that("a known ellipsoid in 4 dimensions is recovered", {
  withr::with_seed(5, {
    # points on the axes, plus some inside
    ball <- rbind(diag(4), -diag(4), matrix(runif(200, -0.5, 0.5), 50))
    u <- 0.5 + tcrossprod(sweep(ball, 2, c(0.4, 0.3, 0.1, 0.02), "*"), rotation(4))
  })
  expect_equal(semi_axes(enclose_points(u, 0.01)), c(0.02, 0.1, 0.3, 0.4), tolerance = 1e-5)
  # a larger minimum width changes only the short axis: with it, the points on the
  # other axes still touch
  expect_equal(semi_axes(enclose_points(u, 0.1)), c(0.05, 0.1, 0.3, 0.4), tolerance = 1e-5)
})

test_that("a constant column gets the minimum width and leaves the rest alone", {
  u <- withr::with_seed(6, matrix(runif(60), 30))
  plane <- enclose_points(u, 0.01)
  fit <- enclose_points(cbind(u, 0.7), 0.05)
  expect_equal(fit$A[3, ], c(0, 0, 40), tolerance = 1e-4)
  expect_equal(fit$A[1:2, 1:2], plane$A, tolerance = 1e-5)
})

test_that("the last accuracy step ends despite rounding", {
  # x / (x / gap) is above this gap for x = 7, which once caused an endless loop
  gap <- 0.0006 / 1.5
  expect_gt(7 / (7 / gap), gap)
  u <- withr::with_seed(8, matrix(runif(10), 5))
  expect_lt(enclose_points(u, 0.01, gap)$log_volume - enclose_points(u, 0.01)$log_volume, gap)
})

test_that("giving up happens only if the ellipsoid is larger", {
  withr::with_seed(7, for (i in 1:20) {
    u <- matrix(runif(40), 20)
    best <- enclose_points(u, 0.01)$log_volume
    expect_null(enclose_points(u, 0.01, gap = 0.01, give_up = best - 0.05))
    found <- enclose_points(u, 0.01, gap = 0.01, give_up = best)
    expect_false(is.null(found))
    expect_lt(found$log_volume, best + 0.01)
  })
})

test_that("tiny ellipsoids far from 0 work with a small minimum width", {
  for (seed in 1:15) {
    withr::with_seed(seed, {
      p <- sample(2:8, 1)
      u <- matrix(runif(1, 0.1, 0.9) + runif(60 * p) * 10^-runif(1, 2, 4.5), 60)
    })
    fit <- enclose_points(u, 1e-4)
    expect_lte(max(fit_norm(fit, u)), 1 + 1e-9)
    expect_lte(max(eigen(fit$A, TRUE, only.values = TRUE)$values), 2e4 * (1 + 1e-9))
  }
})

test_that("the first selection is not larger than the number of points", {
  # this once failed for 7 points with one parameter
  withr::with_seed(1, for (n in 5:12) {
    u <- matrix(runif(n), n)
    for (shape in c("ellipsoid", "parallelotope")) {
      expect_equal(enclose_points(u, 0.01, shape = shape)$log_volume,
        log(diff(range(u)) / 2), tolerance = 1e-5)
    }
  })
})

test_that("points missed by the first selection are added", {
  # the first selection is by a guess that is wrong on purpose
  u <- withr::with_seed(1, matrix(runif(400), 200))
  far <- order(-rowSums((u - 0.5)^2))
  guess <- numeric(200)
  guess[far] <- 1:200
  fit <- enclose_points(u, 0.01, distance = guess)
  expect_lte(max(fit_norm(fit, u)), 1 + 1e-12)
  expect_equal(fit$log_volume, enclose_points(u, 0.01)$log_volume, tolerance = 1e-5)
})

original <- enclose_points_r

# --- the solver in C against the one in R -------------------------------------

has_c <- function() !is.null(solver$compiled)
in_r <- function(...) with_solver("R", enclose_points(...))

test_that("the C code is installed, unless it was left out on purpose", {
  # Otherwise a build problem would only show as a slow package
  skip_if(nzchar(Sys.getenv("SPACEFINDER_WITHOUT_C")))
  expect_true(has_c())
})

shapes <- c("ellipsoid", "parallelotope")

expect_same <- function(u, min_width, gap = 1e-6) {
  for (shape in shapes) {
    fit <- enclose_points(u, min_width, gap, shape = shape)
    reference <- in_r(u, min_width, gap, shape = shape)
    expect_lt(abs(fit$log_volume - reference$log_volume), 2 * gap)
    # inside all constraints, not only almost
    expect_lte(max(fit_norm(fit, u, shape)), 1 + 1e-9)
    values <- eigen(fit$A, TRUE, only.values = TRUE)$values
    expect_gt(min(values), 0)
    expect_lte(max(values), 2 / min_width * (1 + 1e-9))
    expect_equal(fit$A, t(fit$A))
    expect_true(all(fit$pull >= 0))
    expect_lte(sum(fit$pull), ncol(u) * (1 + 1e-3 + 10 * gap))
  }
}

test_that("C and R agree for 1 to 10 parameters", {
  withr::with_seed(11, for (p in 1:10) {
    expect_same(matrix(runif(3 * p * p), 3 * p), 0.01)
    # more points than it starts with
    if (p <= 6) expect_same(matrix(rnorm(200 * p), 200) / 10, 0.01)
  })
})

test_that("they agree for points without an extent in some direction", {
  withr::with_seed(12, {
    x <- runif(12)
    y <- runif(12)
    cases <- list(
      constant = cbind(x, 0.5), collinear = cbind(x, y, x / 2 + y / 3),
      duplicate = cbind(x, y)[rep(1:3, 4), ], equal = matrix(0.3, 5, 3),
      single = cbind(0.2, 0.9, 0.4, 0.1), one_value = matrix(0.4),
      few = matrix(runif(12), 2), close = 0.5 + cbind(x, y) * 1e-6,
      integer = round(cbind(3 * x, 2 * y))
    )
  })
  for (u in cases) {
    for (min_width in c(1e-4, 0.01, 1)) expect_same(unname(u), min_width)
  }
})

test_that("they agree with a large gap, and about giving up", {
  withr::with_seed(13, for (p in c(1, 2, 4, 7)) {
    u <- matrix(runif(15 * p), 15)
    expect_same(u, 0.01, gap = 0.02)
    for (shape in shapes) {
      best <- in_r(u, 0.01, shape = shape)$log_volume
      for (size in c(1e-3, 0.1, 3)) {
        # certain that it is larger, and certain that it is not
        give_up <- function(limit) {
          enclose_points(u, 0.01, size / 10, limit, shape = shape)
        }
        expect_null(give_up(best - size))
        expect_false(is.null(give_up(best + 1e-5)))
      }
    }
  })
})

test_that("unusable input stops with an error", {
  u <- withr::with_seed(14, matrix(runif(20), 10))
  distance <- rep(1, 10)
  for (choice in c("auto", "R")) for (shape in shapes) with_solver(choice, {
    for (bad in c(NA, NaN, Inf, -Inf)) {
      expect_error(enclose_points(replace(u, 3, bad), 0.01, 1e-3, Inf, distance, shape),
        "missing or infinite")
    }
    # finite, but the squares are not
    expect_error(enclose_points(u * 1e200, 0.01, 1e-3, Inf, distance, shape), "too large")
    expect_error(enclose_points(u[0, ], 0.01, 1e-3, Inf, numeric(), shape), "at least one row")
    expect_error(enclose_points(u, 0.01, 1e-3, Inf, 1, shape), "one number per point")
    expect_error(enclose_points(u, 0.01, 1e-3, Inf, distance * NA, shape), "missing values")
    for (bad in c(0, -1, NA, Inf)) {
      expect_error(enclose_points(u, bad, 1e-3, Inf, distance, shape), "positive")
      expect_error(enclose_points(u, 0.01, bad, Inf, distance, shape), "positive")
    }
    expect_error(enclose_points(u, 0.01, 1e-3, NA, distance, shape), "give_up")
  })
})

test_that("the user can choose the solver", {
  task <- svm_task()
  used <- character()
  local_mocked_bindings(enclose_points_r = function(...) {
    used <<- "R"
    original(...)
  })
  for (class in list(LearnerSubspaceEllipsoid, LearnerSubspaceParallelotope)) {
    learner <- class$new(top_frac = 0.03, max_outlier_frac = 0)
    expect_identical(learner$param_set$values$solver, "auto")
    used <- "C"
    learner$train(task)
    expect_identical(used, if (has_c()) "C" else "R")
    bounds <- learner$bounds
    volume <- learner$volume
    learner$param_set$values$solver <- "R"
    learner$train(task)
    expect_identical(used, "R")
    expect_equal(learner$volume, volume, tolerance = 1e-4)
    expect_equal(learner$bounds, bounds, tolerance = 1e-3)
    expect_error(class$new(solver = "fortran"), "`solver` must be")
  }
  # back to the default, also after an error
  expect_error(with_solver("R", stop("x")), "x")
  expect_identical(solver$choice, "auto")
})

test_that("without the C code, R is used and C is an error", {
  compiled <- solver$compiled
  withr::defer(solver$compiled <- compiled)
  solver$compiled <- NULL
  learner <- LearnerSubspaceEllipsoid$new(top_frac = 0.03)$train(svm_task())
  expect_true(learner$is_trained)
  expect_message(.onAttach("", "spacefinder"), "was not compiled")
  learner <- LearnerSubspaceEllipsoid$new(solver = "C")
  expect_error(learner$train(svm_task()), "installed without its C code")
})
