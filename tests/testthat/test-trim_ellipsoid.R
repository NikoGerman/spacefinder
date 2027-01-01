# weights as in $top(): every task counts equally
random_points <- function(n, p, kind) {
  u <- matrix(runif(n * p), n, p, dimnames = list(NULL, letters[seq_len(p)]))
  if (kind == "cluster") {
    far <- seq_len(sample(0:3, 1))
    u[] <- 0.4 + (u - 0.5) / 5
    u[, p] <- (u[, p] + u[, 1]) / 2
    u[far, ] <- rep(runif(p), each = length(far)) + runif(length(far) * p) / 100
  } else if (kind == "integer") {
    u[] <- (floor(6 * u) + 0.5) / 6
  }
  task <- sample(3, n, TRUE)
  list(u = u, weight = 1 / (length(unique(task)) * tabulate(task)[task]))
}

log_volume <- function(u, gap = 1e-3) enclose_points(u, 0.01, gap)$log_volume

# smallest log volume over all choices of points
brute_force <- function(points, limit) {
  n <- length(points$weight)
  left_out <- as.matrix(expand.grid(rep(list(c(FALSE, TRUE)), n)))
  lost <- drop(left_out %*% points$weight)
  allowed <- lost <= limit + 1e-9
  left_out <- left_out[allowed, , drop = FALSE]
  lost <- lost[allowed]
  # choices to which another point could be added are never better
  full <- vapply(seq_along(lost), function(i) {
    all(lost[i] + points$weight[!left_out[i, ]] > limit + 1e-9)
  }, logical(1))
  min(apply(left_out[full, , drop = FALSE], 1, function(out) {
    log_volume(points$u[!out, , drop = FALSE])
  }))
}

excess <- function(cases, n, p) {
  kinds <- rep_len(c("uniform", "cluster", "integer"), cases)
  unname(vapply(kinds, function(kind) {
    points <- random_points(n, p, kind)
    limit <- sample(c(0.1, 0.2, 0.35), 1)
    kept <- trim_ellipsoid(points$u, points$weight, limit, 0.01)
    expect_lte(sum(points$weight[!kept]), limit + 2e-9)
    exp(log_volume(points$u[kept, , drop = FALSE]) - brute_force(points, limit))
  }, numeric(1)))
}

test_that("the ellipsoid is close to the smallest possible", {
  withr::with_seed(1, ratio <- excess(9, 9, 2))
  expect_gte(min(ratio), 1 - 1e-3)
  expect_gte(mean(ratio < 1.003), 0.9)
  expect_lte(mean(ratio), 1.01)
})

test_that("each part of the search is needed", {
  # Without the start from the mean (58), from the box (46) or without
  # concentrating (44), these three are 1.3 to 3.7 times too large
  for (seed in c(58, 46, 44)) {
    points <- withr::with_seed(seed, random_points(10, 2, "cluster"))
    kept <- trim_ellipsoid(points$u, points$weight, 0.35, 0.01)
    expect_equal(log_volume(points$u[kept, ]), brute_force(points, 0.35), tolerance = 1e-3)
  }
})

test_that("concentrating makes the ellipsoid smaller and keeps enough weight", {
  points <- withr::with_seed(9, random_points(60, 3, "cluster"))
  problem <- list(shape = "ellipsoid", u = points$u, weight = points$weight, need = 0.8,
    min_width = 0.01, min_gain = 0.0015)
  before <- fit_kept(problem, rowSums(points$u))
  after <- concentrate(before, problem)
  expect_lt(after$log_volume, before$log_volume)
  expect_gte(sum(points$weight[after$norm <= 1]), 0.8)
  expect_identical(concentrate(after, problem), after)
})

test_that("the ellipsoid is close to the smallest possible, more cases", {
  skip_on_cran()
  withr::with_seed(2, ratio <- list(excess(30, 11, 2), excess(18, 10, 3)))
  for (r in ratio) {
    # On 180 other cases each: smallest in 96% and 88%, on average 0.3% and 2%
    # larger. Single cases can be far off, so there is no test for the largest.
    expect_gte(min(r), 1 - 1e-3)
    expect_gte(mean(r < 1.003), 0.8)
    expect_lte(mean(r), 1.1)
  }
})

test_that("with one parameter the result is the shortest interval", {
  withr::with_seed(3, for (kind in rep(c("uniform", "cluster", "integer"), 8)) {
    points <- random_points(25, 1, kind)
    range_of <- function(kept) diff(range(points$u[kept]))
    expect_equal(
      range_of(trim_ellipsoid(points$u, points$weight, 0.2, 0.01)),
      range_of(trim_box(points$u, points$u, points$weight, 0.2, 0.01))
    )
  })
})

test_that("groups of close outliers are found", {
  angle <- 2 * pi * (1:18) / 18
  u <- cbind(a = c(0.3 + 0.1 * cos(angle), 0.95, 0.951), b = c(0.4 + 0.1 * sin(angle), 0.9, 0.9))
  expect_identical(which(!trim_ellipsoid(u, rep(1 / 20, 20), 0.1, 0.01)), 19:20)
})

test_that("a point off the diagonal is found although each of its values is common", {
  x <- seq(0.1, 0.9, length.out = 19)
  u <- cbind(a = c(x, 0.2), b = c(x + rep_len(c(-0.02, 0.02, 0.01), 19), 0.8))
  expect_identical(which(!trim_ellipsoid(u, rep(1 / 20, 20), 0.05, 0.01)), 20L)
  # a box does not notice it
  expect_true(trim_box(u, u, rep(1 / 20, 20), 0.05, 0.01)[20])
})

test_that("the order of points and parameters and the direction of an axis do not matter", {
  withr::with_seed(4, for (kind in c("uniform", "cluster", "integer")) {
    points <- random_points(40, 3, kind)
    kept <- trim_ellipsoid(points$u, points$weight, 0.15, 0.01)
    i <- sample(40)
    j <- sample(3)
    expect_identical(trim_ellipsoid(points$u[i, j], points$weight[i], 0.15, 0.01), kept[i])
    flipped <- points$u
    flipped[, 2] <- 1 - flipped[, 2]
    expect_identical(trim_ellipsoid(flipped, points$weight, 0.15, 0.01), kept)
  })
})

test_that("a limit of 0.1 allows one of ten tasks despite rounding", {
  size <- c(3, 7, 9, 11, 13, 17, 19, 23, 29, 31)
  task <- rep(1:10, size)
  for (odd in c(1, 4, 10)) {
    u <- withr::with_seed(odd, matrix(runif(2 * length(task), 0.4, 0.5), ncol = 2))
    colnames(u) <- c("a", "b")
    u[task == odd, ] <- u[task == odd, ] + 0.4
    expect_identical(trim_ellipsoid(u, 1 / (10 * size[task]), 0.1, 0.01), task != odd)
  }
})

test_that("points without an extent in some direction work", {
  same <- matrix(0.3, 20, 2, dimnames = list(NULL, c("a", "b")))
  weight <- rep(0.05, 20)
  expect_true(all(trim_ellipsoid(same, weight, 0.5, 0.01)))
  one <- same[1, , drop = FALSE]
  expect_true(trim_ellipsoid(one, 1, 0.5, 0.01))
  # two points, one of which may be left out
  two <- rbind(one, one + 0.5)
  expect_identical(sum(trim_ellipsoid(two, c(0.5, 0.5), 0.5, 0.01)), 1L)
  line <- cbind(a = c(1:19, 100) / 100, b = c(1:19, 100) / 100)
  expect_identical(which(!trim_ellipsoid(line, weight, 0.05, 0.01)), 20L)
  # everything stays with a limit of 0
  expect_true(all(trim_ellipsoid(line, weight, 0, 0.01)))
})

test_that("large problems work", {
  skip_on_cran()
  points <- withr::with_seed(5, random_points(5000, 10, "cluster"))
  kept <- trim_ellipsoid(points$u, points$weight, 0.1, 0.01)
  expect_lte(sum(points$weight[!kept]), 0.1 + 2e-9)
  expect_lt(log_volume(points$u[kept, ]), log_volume(points$u) - 1)
})

test_that("starts around single points find small clusters", {
  skip_on_cran()
  ratio <- vapply(1:15, function(seed) {
    u <- withr::with_seed(5000 + seed, matrix(runif(18), 9, dimnames = list(NULL, c("a", "b"))))
    volume <- function(kept) enclose_points(u[kept, , drop = FALSE], 0.01)$log_volume
    best <- min(utils::combn(9, 6, volume))
    exp(volume(trim_ellipsoid(u, rep(1 / 9, 9), 3 / 9, 0.01)) - best)
  }, numeric(1))
  expect_lt(max(ratio), 1.01)
})
