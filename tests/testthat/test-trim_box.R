# weights as in $top(): every task counts equally
random_points <- function(n, p, kind) {
  u <- matrix(runif(n * p), n, p, dimnames = list(NULL, letters[seq_len(p)]))
  half <- 0
  if (kind == "cluster") {
    far <- seq_len(sample(0:3, 1))
    u[] <- 0.4 + (u - 0.5) / 5
    u[far, ] <- rep(runif(p), each = length(far)) + runif(length(far) * p) / 100
  } else if (kind == "integer") {
    u[] <- (floor(6 * u) + 0.5) / 6
    half <- 1 / 12
  }
  task <- sample(3, n, TRUE)
  list(lower = u - half, upper = u + half,
    weight = 1 / (length(unique(task)) * tabulate(task)[task]))
}

box_volume <- function(points, kept, min_width) {
  high <- apply(points$upper[kept, , drop = FALSE], 2, max)
  low <- apply(points$lower[kept, , drop = FALSE], 2, min)
  prod(pmax(high - low, min_width))
}

# smallest volume over all boxes with one point on each side
brute_force <- function(points, limit, min_width) {
  volume <- 1
  inside <- matrix(1, 1, length(points$weight))
  for (j in seq_len(ncol(points$lower))) {
    ends <- expand.grid(low = unique(points$lower[, j]), high = unique(points$upper[, j]))
    ends <- ends[ends$low <= ends$high, ]
    within <- outer(ends$low, points$lower[, j], "<=") & outer(ends$high, points$upper[, j], ">=")
    pairs <- expand.grid(old = seq_along(volume), new = seq_len(nrow(ends)))
    inside <- inside[pairs$old, , drop = FALSE] * within[pairs$new, , drop = FALSE]
    volume <- volume[pairs$old] * pmax(ends$high - ends$low, min_width)[pairs$new]
    # every further parameter can only lose weight
    enough <- drop(inside %*% points$weight) >= 1 - limit - 1e-9
    volume <- volume[enough]
    inside <- inside[enough, , drop = FALSE]
  }
  min(volume)
}

trim <- function(points, limit, min_width = 0.01) {
  trim_box(points$lower, points$upper, points$weight, limit, min_width)
}

excess <- function(cases, n, p) {
  kinds <- rep_len(c("uniform", "cluster", "integer"), cases)
  vapply(kinds, function(kind) {
    points <- random_points(n, p, kind)
    limit <- sample(c(0.05, 0.1, 0.2, 0.35, 0.5), 1)
    kept <- trim(points, limit)
    expect_lte(sum(points$weight[!kept]), limit + 2e-9)
    box_volume(points, kept, 0.01) / brute_force(points, limit, 0.01)
  }, numeric(1))
}

test_that("with one parameter the box is the smallest possible", {
  withr::with_seed(1, ratio <- c(excess(90, 15, 1), excess(60, 40, 1)))
  expect_equal(unname(ratio), rep(1, 150))
})

test_that("with more parameters the box is close to the smallest possible", {
  skip_on_cran()
  withr::with_seed(2, ratio <- list(excess(90, 13, 2), excess(24, 9, 3)))
  for (r in ratio) {
    expect_gte(min(r), 1 - 1e-9)
    # measured on these cases: 94% and 100%, at worst 9.8% larger
    expect_gte(mean(r < 1 + 1e-9), 0.94)
    expect_lte(max(r), 1.1)
  }
})

test_that("groups of close outliers are found", {
  # each point alone would not make the box smaller
  u <- cbind(a = c(seq(0.3, 0.5, length.out = 18), 0.95, 0.951), b = seq(0.4, 0.6, length.out = 20))
  points <- list(lower = u, upper = u, weight = rep(1 / 20, 20))
  expect_identical(which(!trim(points, 0.1)), 19:20)
  # not enough room for both
  expect_true(all(trim(points, 0.09)[19:20]) || sum(!trim(points, 0.09)) == 1)
})

test_that("the order of points and parameters and the direction of an axis do not matter", {
  withr::with_seed(3, for (kind in rep(c("uniform", "cluster", "integer"), 10)) {
    points <- random_points(40, 3, kind)
    # equal volumes are common for integers, so leave the weights unequal
    points$weight <- prop.table(runif(40))
    kept <- trim(points, 0.15)
    i <- sample(40)
    j <- sample(3)
    shuffled <- list(lower = points$lower[i, j], upper = points$upper[i, j],
      weight = points$weight[i])
    expect_identical(trim(shuffled, 0.15), kept[i])
    flipped <- points
    flipped$lower[, 2] <- 1 - points$upper[, 2]
    flipped$upper[, 2] <- 1 - points$lower[, 2]
    expect_identical(trim(flipped, 0.15), kept)
  })
})

test_that("ties between parameters do not depend on their order", {
  withr::with_seed(6, for (i in 1:50) {
    u <- matrix((sample(6, 36, TRUE) - 0.5) / 6, 12, 3, dimnames = list(NULL, c("a", "b", "c")))
    points <- list(lower = u - 1 / 12, upper = u + 1 / 12, weight = rep(1 / 12, 12))
    j <- sample(3)
    shuffled <- list(lower = points$lower[, j], upper = points$upper[, j], weight = points$weight)
    expect_identical(trim(shuffled, 0.2), trim(points, 0.2))
  })
})

test_that("a limit of 0.1 allows one of ten tasks despite rounding", {
  # weights as computed by $top(); each task has its own number of points
  size <- c(3, 7, 9, 11, 13, 17, 19, 23, 29, 31)
  task <- rep(1:10, size)
  for (odd in 1:10) {
    u <- cbind(a = withr::with_seed(odd, runif(length(task), 0.4, 0.5)))
    u[task == odd, ] <- u[task == odd, ] + 0.4
    points <- list(lower = u, upper = u, weight = 1 / (10 * size[task]))
    expect_identical(trim(points, 0.1), task != odd)
  }
})

test_that("of two equally short intervals the one with more weight is kept", {
  # integers 1 to 6; positions and weights of the points
  tied <- function(k, weight, limit) {
    u <- cbind(k = (k - 0.5) / 6)
    trim(list(lower = u - 1 / 12, upper = u + 1 / 12, weight = weight), limit)
  }
  # 1 to 3 keep 13/18, 3 to 5 only 12/18 but lie closer to the mean
  expect_identical(tied(c(1, 2, 3, 5), c(2, 4, 7, 5) / 18, 0.35), c(TRUE, TRUE, TRUE, FALSE))
  # the two starts end with 1 to 2 (11/22) and 2 to 3 (12/22)
  expect_identical(tied(1:5, c(3, 8, 4, 3, 4) / 22, 0.5), c(FALSE, TRUE, TRUE, FALSE, FALSE))
})

test_that("remaining ties go to the interval closest to the mean, in both directions", {
  # three intervals of the same width and weight; the mean is 0.4 or 0.6
  position <- c(0.1, 0.3, 0.5, 0.7)
  shortest <- function(position) {
    weight <- rep(0.25, 4)
    axis <- new_axis(position, position, weight, 0.5, 0.01)
    found <- shortest_interval(axis, weight, list(need = 0.5, min_width = 0.01))
    axis$lower[c(found$first, found$last)]
  }
  expect_equal(shortest(position), c(0.3, 0.5))
  expect_equal(shortest(1 - position), c(0.5, 0.7))
})

test_that("points within the minimum width are free", {
  position <- c(0.3, 0.305, 0.309, 0.9)
  weight <- c(0.6, 0.1, 0.1, 0.2)
  axis <- new_axis(position, position, weight, 0.5, 0.01)
  found <- shortest_interval(axis, weight, list(need = 0.5, min_width = 0.01))
  expect_equal(found, list(first = 1, last = 3, width = 0.01))
})

test_that("nothing is left out without a gain", {
  same <- matrix(0.3, 20, 2, dimnames = list(NULL, c("a", "b")))
  points <- list(lower = same, upper = same, weight = rep(0.05, 20))
  expect_true(all(trim(points, 0.5)))
  # within the minimum width
  points$lower[1, 1] <- points$upper[1, 1] <- 0.305
  expect_true(all(trim(points, 0.5)))
  one <- list(lower = same[1, , drop = FALSE], upper = same[1, , drop = FALSE], weight = 1)
  expect_true(trim(one, 0.5))
  points <- withr::with_seed(4, random_points(20, 2, "uniform"))
  expect_true(all(trim(points, 0)))
})

test_that("large problems work", {
  skip_on_cran()
  points <- withr::with_seed(5, random_points(5000, 10, "uniform"))
  for (limit in c(0.1, 0.5)) {
    kept <- trim(points, limit)
    expect_lte(sum(points$weight[!kept]), limit + 2e-9)
    expect_lt(box_volume(points, kept, 0.01), 0.9 * box_volume(points, TRUE, 0.01))
  }
})

test_that("the shortest interval is the best of all intervals", {
  # the search looks only near the ends
  withr::with_seed(6, for (i in 1:40) {
    x <- sort(sample(20, 12, replace = TRUE)) / 20
    weight <- rexp(12)
    weight <- weight / sum(weight)
    need <- sample(c(0.5, 0.7, 0.95), 1)
    axis <- new_axis(x, x, weight, need, 0.01)
    # some points are outside because of other parameters
    left <- weight * (cumsum(weight) > 0.1)
    found <- shortest_interval(axis, left, list(need = need, min_width = 0.01))
    pairs <- expand.grid(from = unique(x), to = unique(x))
    pairs <- pairs[pairs$from <= pairs$to, ]
    enough <- mapply(function(from, to) sum(left[x >= from & x <= to]) >= need,
      pairs$from, pairs$to)
    if (!any(enough)) {
      expect_null(found)
    } else {
      expect_equal(found$width, max(0.01, min((pairs$to - pairs$from)[enough])))
      inside <- x >= axis$lower[found$first] & x <= axis$lower[found$last]
      expect_gte(sum(left[inside]), need)
    }
  })
})
