# Independent helpers: none of them call the functions under test, except to
# build the region.

random_rotation <- function(p) {
  qr.Q(qr(matrix(rnorm(p * p), p)))
}

# ellipsoid with the given centre, semi-axes and orientation (in columns)
ellipsoid <- function(centre, axes, directions = diag(length(axes))) {
  A <- directions %*% diag(1 / axes, length(axes)) %*% t(directions)
  new_region("ellipsoid", A, -A %*% centre, letters[seq_along(axes)])
}

# parallelotope with the given centre and edges centre + M z (M in columns)
parallelotope <- function(centre, M) {
  A <- solve(M)
  new_region("parallelotope", A, -A %*% centre, letters[seq_along(centre)])
}

rotation2 <- function(degrees) {
  a <- degrees * pi / 180
  matrix(c(cos(a), sin(a), -sin(a), cos(a)), 2)
}

unit_points <- function(n, p) matrix(runif(n * p), n, p)

ball_volume <- function(p) pi^(p / 2) / gamma(p / 2 + 1)

# Clip a polygon (corners in order) to the unit square, then the shoelace formula
clipped_area <- function(corners) {
  for (j in 1:2) {
    for (side in c(-1, 1)) {
      distance <- if (side == 1) 1 - corners[, j] else corners[, j]
      kept <- NULL
      for (i in seq_len(nrow(corners))) {
        k <- i %% nrow(corners) + 1
        if (distance[i] >= 0) kept <- rbind(kept, corners[i, ])
        if (distance[i] * distance[k] < 0) {
          share <- distance[i] / (distance[i] - distance[k])
          kept <- rbind(kept, corners[i, ] + share * (corners[k, ] - corners[i, ]))
        }
      }
      if (is.null(kept)) return(0)
      corners <- kept
    }
  }
  following <- corners[c(seq_len(nrow(corners))[-1], 1), , drop = FALSE]
  abs(sum(corners[, 1] * following[, 2] - corners[, 2] * following[, 1])) / 2
}

square_corners <- cbind(c(-1, 1, 1, -1), c(-1, -1, 1, 1))

test_that("invalid regions are errors", {
  I <- diag(2)
  expect_error(new_region("circle", I, c(0, 0), c("a", "b")), "shape")
  expect_error(new_region("box", matrix(1, 2, 3), c(0, 0), c("a", "b")), "A")
  expect_error(new_region("box", I, 0, c("a", "b")), "b")
  expect_error(new_region("box", I, c(0, 0), c("a", "a")), "ids")
  expect_error(new_region("box", I, c(0, 0), "a"), "")
  expect_error(new_region("box", diag(c(1, Inf)), c(0, 0), c("a", "b")), "finite")
  expect_error(new_region("box", I, c(0, NA), c("a", "b")), "")
  expect_error(new_region("box", rotation2(10), c(0, 0), c("a", "b")), "diagonal")
  expect_error(new_region("box", diag(c(1, -1)), c(0, 0), c("a", "b")), "diagonal")
  expect_error(new_region("box", diag(c(1, 0)), c(0, 0), c("a", "b")), "diagonal")
  expect_error(new_region("ellipsoid", rotation2(10), c(0, 0), c("a", "b")), "symmetric")
  expect_error(new_region("ellipsoid", diag(c(1, -1)), c(0, 0), c("a", "b")), "positive definite")
  expect_error(new_region("ellipsoid", matrix(1, 2, 2), c(0, 0), c("a", "b")), "singular")
  expect_error(new_region("parallelotope", matrix(1:4 %/% 3, 2), c(0, 0), c("a", "b")), "singular")
  expect_error(new_region("parallelotope", matrix(1e-320), 0, "a"), "singular")

  expect_error(region_box(c(a = 0, b = 0.5), c(1, 0.5)), "'b'")
  expect_error(region_box(c(a = 0), c(1, 1)), "")
  expect_error(region_box(0, 1), "ids")
  expect_error(region_box(c(a = NA_real_), 1), "")
})

test_that("valid regions keep their definition", {
  A <- matrix(c(2, 1, 0, -3), 2)
  region <- new_region("parallelotope", A, c(1, 2), c("a", "b"))
  expect_equal(unname(region$A), A)
  expect_equal(region$centre, c(a = -0.5, b = 0.5)) # solves A u + b = 0 by hand

  box <- region_box(c(a = 0.2, b = -1), c(0.4, 3))
  expect_equal(unname(box$A), diag(c(10, 0.5)))
  expect_equal(unname(box$b), c(-3, -0.5))
  expect_equal(box$centre, c(a = 0.3, b = 1))

  # rounding error in a symmetric matrix, as solvers return it
  S <- matrix(c(2, 1, 1 + 1e-12, 2), 2)
  A <- unname(new_region("ellipsoid", S, c(0, 0), c("a", "b"))$A)
  expect_identical(A, t(A))
})

test_that("points of the wrong form are errors", {
  region <- region_box(c(a = 0, b = 0), c(1, 1))
  expect_error(region_margin(region, c(0.5, 0.5)), "matrix")
  expect_error(region_margin(region, matrix(0.5, 1, 3)), "2 cols")
  expect_error(region_margin(region, matrix(c(NA, 1), 1)), "missing|finite")
  expect_error(region_margin(region, matrix(c(Inf, 1), 1)), "finite")
  expect_error(region_margin(region, cbind(b = 0.5, a = 0.5)), "column names")
  expect_identical(region_margin(region, matrix(0, 0, 2)), numeric())
  expect_identical(region_contains(region, matrix(0, 0, 2)), logical())
})

test_that("known shapes are recovered", {
  directions <- rotation2(30)
  region <- ellipsoid(c(0.5, 0.4), c(0.3, 0.1), directions)
  axes <- region_axes(region)
  expect_equal(axes$length, c(0.3, 0.1))
  expect_equal(abs(unname(crossprod(axes$directions, directions))), diag(2))
  expect_equal(region$centre, c(a = 0.5, b = 0.4))
  tips <- rbind(c(0.5, 0.4) + 0.3 * directions[, 1], c(0.5, 0.4) - 0.1 * directions[, 2])
  expect_equal(region_margin(region, tips), c(0, 0))

  # the squared equation of an ellipse, written out
  u <- withr::with_seed(1, unit_points(2000, 2))
  along <- (u[, 1] - 0.5) * cos(pi / 6) + (u[, 2] - 0.4) * sin(pi / 6)
  across <- -(u[, 1] - 0.5) * sin(pi / 6) + (u[, 2] - 0.4) * cos(pi / 6)
  expect_identical(region_contains(region, u), (along / 0.3)^2 + (across / 0.1)^2 <= 1)

  box <- region_box(c(a = 0.2, b = 0.1), c(0.4, 0.9))
  expect_identical(
    region_contains(box, u),
    u[, 1] >= 0.2 & u[, 1] <= 0.4 & u[, 2] >= 0.1 & u[, 2] <= 0.9
  )

  # a diamond is the 1-norm ball
  diamond <- parallelotope(c(0.5, 0.5), cbind(c(0.2, 0.2), c(-0.2, 0.2)))
  expect_identical(region_contains(diamond, u), abs(u[, 1] - 0.5) + abs(u[, 2] - 0.5) <= 0.4)
  expect_error(region_axes(diamond), "ellipsoid")
})

test_that("margin falls linearly from the centre to the boundary and beyond", {
  withr::with_seed(2, for (p in c(1, 2, 6)) {
    M <- matrix(rnorm(p * p), p)
    centre <- runif(p)
    sphere <- matrix(rnorm(20 * p), 20)
    sphere <- sphere / sqrt(rowSums(sphere^2))
    cube <- sphere / apply(abs(sphere), 1, max)
    S <- crossprod(M) + diag(p) # positive definite: maps the ball to the ellipsoid
    cases <- list(
      list(parallelotope(centre, M), cube %*% t(M)),
      list(new_region("ellipsoid", solve(S), -solve(S, centre), letters[1:p]), sphere %*% S)
    )
    for (case in cases) {
      for (t in c(0, 0.3, 1, 2)) {
        u <- sweep(t * case[[2]], 2, centre, "+")
        expect_equal(region_margin(case[[1]], u), rep(1 - t, 20), tolerance = 1e-9)
        expect_identical(region_contains(case[[1]], u), rep(t <= 1, 20))
      }
    }
  })
})

test_that("contains accepts points within the tolerance only", {
  box <- region_box(c(a = 0), 1)
  u <- matrix(c(1 + 4e-6, 1 + 6e-6, -4e-6, -6e-6))
  expect_identical(region_contains(box, u), c(TRUE, FALSE, TRUE, FALSE))
  expect_identical(region_contains(box, u, tolerance = 0), rep(FALSE, 4))
})

test_that("bounding boxes match corners and boundary points", {
  withr::with_seed(3, for (p in c(1, 2, 5)) {
    M <- matrix(rnorm(p * p), p) / 5
    centre <- runif(p)
    region <- parallelotope(centre, M)
    corners <- sweep(as.matrix(expand.grid(rep(list(c(-1, 1)), p))) %*% t(M), 2, centre, "+")
    bounds <- region_bounds(region)
    expect_equal(unname(bounds$lower), apply(corners, 2, min))
    expect_equal(unname(bounds$upper), apply(corners, 2, max))
    clipped <- region_bounds(region, clip = TRUE)
    expect_equal(unname(clipped$lower), pmax(apply(corners, 2, min), 0))
    expect_equal(unname(clipped$upper), pmin(apply(corners, 2, max), 1))
  })

  region <- ellipsoid(c(0.5, 0.9), c(0.4, 0.05), rotation2(20))
  angle <- seq(0, 2 * pi, length.out = 1e4)
  boundary <- cbind(0.4 * cos(angle), 0.05 * sin(angle)) %*% t(rotation2(20))
  boundary <- sweep(boundary, 2, c(0.5, 0.9), "+")
  bounds <- region_bounds(region)
  expect_equal(unname(bounds$lower), apply(boundary, 2, min), tolerance = 1e-6)
  expect_equal(unname(bounds$upper), apply(boundary, 2, max), tolerance = 1e-6)
  expect_identical(names(bounds$lower), c("a", "b"))

  withr::with_seed(4, {
    region <- ellipsoid(rep(0.5, 5), c(0.5, 0.4, 0.3, 0.2, 0.1), random_rotation(5))
    # climb to the largest value of each coordinate instead of using a formula
    z <- matrix(rnorm(5e4), ncol = 5)
    z <- z / sqrt(rowSums(z^2))
  })
  u <- sweep(z %*% t(solve(region$A)), 2, 0.5, "+")
  bounds <- region_bounds(region)
  expect_true(all(t(u) >= bounds$lower & t(u) <= bounds$upper))
  expect_lt(max(bounds$upper - apply(u, 2, max), apply(u, 2, min) - bounds$lower), 0.03)
})

test_that("clipped bounds of a region outside the cube have width zero", {
  bounds <- region_bounds(region_box(c(a = 1.2, b = 0.1), c(1.5, 0.3)), clip = TRUE)
  expect_equal(bounds$upper - bounds$lower, c(a = 0, b = 0.2))
})

test_that("unclipped volumes match known formulas", {
  expect_equal(region_volume(region_box(c(a = 0.2, b = -1), c(0.4, 3)), clip = FALSE), 0.8)
  expect_equal(region_volume(parallelotope(c(0, 0), cbind(c(2, 0), c(1, 3))), clip = FALSE), 24)
  expect_equal(region_volume(ellipsoid(c(0, 0), c(3, 1)), clip = FALSE), 3 * pi)
  expect_equal(region_volume(ellipsoid(rep(0, 3), 1:3), clip = FALSE), 8 * pi)
  expect_equal(region_volume(ellipsoid(0.5, 0.2), clip = FALSE), 0.4)
})

test_that("clipped volumes are exact where the answer is simple", {
  exact <- function(region, volume) {
    expect_equal(region_volume(region), volume, tolerance = 1e-10)
  }
  exact(region_box(c(a = 0.2, b = -1), c(0.4, 3)), 0.2)
  exact(region_box(c(a = -1, b = -1), c(2, 2)), 1)
  exact(region_box(c(a = 1.1, b = 0), c(1.2, 1)), 0)
  exact(ellipsoid(0.9, 0.2), 0.3)
  # inside the cube
  exact(ellipsoid(c(0.5, 0.5), c(0.3, 0.1), rotation2(30)), 0.03 * pi)
  exact(parallelotope(c(0.5, 0.5), 0.2 * rotation2(45)), 0.16)
  exact(ellipsoid(rep(0.5, 10), rep(0.01, 10)), ball_volume(10) * 1e-20)
  # covering the cube
  exact(ellipsoid(rep(0.5, 10), rep(1.6, 10)), 1)
  exact(parallelotope(c(0.5, 0.5), 3 * rotation2(20)), 1)
  # a box with its axes swapped and flipped
  exact(parallelotope(c(0.5, 0.9), cbind(c(0, 0.2), c(-0.3, 0))), 0.18)
})

test_that("clipped volumes match known values within 1.5%", {
  skip_on_cran()
  close <- function(region, volume) {
    expect_equal(region_volume(region), volume, tolerance = 0.015)
  }
  # a ball around a corner keeps 1 / 2^p of its volume, around a face half
  for (p in c(2, 5, 10)) {
    corner <- rep_len(0:1, p)
    close(ellipsoid(corner, rep(0.4, p)), ball_volume(p) * 0.4^p / 2^p)
    close(ellipsoid(c(0, rep(0.5, p - 1)), rep(0.4, p)), ball_volume(p) * 0.4^p / 2)
  }
  # polygons, including small and mostly outside ones
  withr::with_seed(5, for (i in 1:25) {
    M <- matrix(rnorm(4), 2) * exp(runif(1, -3, 0.5))
    centre <- runif(2, -0.1, 1.1)
    area <- clipped_area(sweep(square_corners %*% t(M), 2, centre, "+"))
    if (area > 0.01 * 4 * abs(det(M))) close(parallelotope(centre, M), area)
  })
  # five tilted parallelograms side by side in ten dimensions
  withr::with_seed(6, {
    M <- matrix(0, 10, 10)
    centre <- runif(10, 0.2, 0.8)
    volume <- 1
    for (k in 1:5) {
      j <- 2 * k - 1:0
      M[j, j] <- matrix(rnorm(4), 2) / 4
      volume <- volume *
        clipped_area(sweep(square_corners %*% t(M[j, j]), 2, centre[j], "+"))
    }
    swap <- sample(10)
  })
  close(parallelotope(centre[swap], M[swap, sample(10)]), volume)
})

test_that("clipped volumes match brute-force counts", {
  withr::with_seed(7, {
    regions <- list(
      ellipsoid(c(0.9, 0.5, 0.1), c(0.6, 0.4, 0.2), random_rotation(3)),
      parallelotope(runif(4), matrix(rnorm(16), 4) / 3),
      ellipsoid(rep(0.6, 6), rep(c(0.9, 0.5), 3), random_rotation(6))
    )
    for (region in regions) {
      n <- 2e5
      z <- unit_points(n, length(region$b)) %*% t(region$A)
      z <- sweep(z, 2, region$b, "+")
      norm <- if (region$shape == "ellipsoid") sqrt(rowSums(z^2)) else do.call(pmax, asplit(abs(z), 2))
      share <- mean(norm <= 1)
      error <- sqrt(share * (1 - share) / n)
      expect_lt(abs(region_volume(region) - share), 4 * error + 0.015 * share)
    }
  })
})

test_that("volume is deterministic and leaves the RNG alone", {
  region <- withr::with_seed(8, ellipsoid(c(0.9, 0.5, 0.1), c(0.6, 0.4, 0.2), random_rotation(3)))
  withr::with_seed(9, {
    before <- .Random.seed
    first <- region_volume(region)
    expect_identical(.Random.seed, before)
  })
  withr::with_seed(10, expect_identical(region_volume(region), first))
  withr::with_preserve_seed({
    rm(".Random.seed", envir = globalenv())
    region_volume(region)
    expect_false(exists(".Random.seed", envir = globalenv()))
  })
})

test_that("relabelling the parameters changes nothing", {
  withr::with_seed(11, {
    M <- matrix(rnorm(16), 4) / 4
    S <- crossprod(matrix(rnorm(16), 4)) + diag(4)
    centre <- runif(4)
    order <- c(3, 1, 4, 2)
    u <- unit_points(500, 4)
  })
  A <- solve(M)
  pairs <- list(
    list("parallelotope", A, A[, order]),
    list("ellipsoid", S, S[order, order])
  )
  for (pair in pairs) {
    one <- new_region(pair[[1]], pair[[2]], -pair[[2]] %*% centre, letters[1:4])
    two <- new_region(pair[[1]], pair[[3]], -pair[[3]] %*% centre[order], letters[order])
    expect_equal(region_margin(two, u[, order]), region_margin(one, u))
    expect_equal(region_bounds(two)$upper, region_bounds(one)$upper[order])
    expect_equal(region_volume(two, clip = FALSE), region_volume(one, clip = FALSE))
    expect_equal(region_volume(two), region_volume(one), tolerance = 0.015)
  }
})

test_that("samples are uniform in the canonical shape", {
  uniform <- function(x) stats::ks.test(x, "punif")$p.value
  withr::with_seed(12, for (p in c(1, 2, 5)) {
    n <- 5000
    Q <- random_rotation(p)
    A <- diag(20, p) %*% t(Q)
    region <- new_region("parallelotope", A, -A %*% rep(0.5, p), letters[1:p])
    u <- region_sample(region, n)
    expect_identical(dimnames(u), list(NULL, letters[1:p]))
    expect_identical(nrow(u), 5000L)
    z <- sweep(u %*% t(A), 2, region$b, "+")
    expect_true(all(abs(z) <= 1 + 1e-9))
    for (j in 1:p) expect_gt(uniform((z[, j] + 1) / 2), 0.001)
    if (p > 1) expect_gt(stats::cor.test(z[, 1], z[, 2])$p.value, 0.001)

    region <- ellipsoid(rep(0.5, p), 0.05 * seq_len(p), Q)
    z <- sweep(region_sample(region, n) %*% t(region$A), 2, region$b, "+")
    radius <- sqrt(rowSums(z^2))
    expect_lte(max(radius), 1 + 1e-9)
    expect_gt(uniform(radius^p), 0.001)
    # one coordinate of a uniform direction: its square is Beta distributed
    if (p > 1) {
      square <- (z[, p] / radius)^2
      expect_gt(stats::ks.test(square, "pbeta", 0.5, (p - 1) / 2)$p.value, 0.001)
    }
    expect_gt(stats::binom.test(sum(z[, p] > 0), n)$p.value, 0.001)
  })
})

test_that("samples of regions that leave the cube are uniform in the overlap", {
  withr::with_seed(13, {
    regions <- list(
      ellipsoid(c(1, 0.3), c(0.7, 0.2), rotation2(40)),
      parallelotope(c(0.1, 0.9), cbind(c(0.8, 0.5), c(-0.1, 0.3)))
    )
    for (region in regions) {
      u <- region_sample(region, 20000)
      expect_true(all(u >= 0 & u <= 1))
      expect_true(all(region_contains(region, u)))
      # reference: uniform on the square, kept if inside
      reference <- unit_points(2e5, 2)
      reference <- reference[region_contains(region, reference), ]
      cells <- function(x) factor(floor(x[, 1] * 6) * 6 + floor(x[, 2] * 6), 0:35)
      counts <- rbind(table(cells(u)), table(cells(reference)))
      counts <- counts[, colSums(counts) > 20]
      expect_gt(stats::chisq.test(counts)$p.value, 0.001)
    }
  })
})

test_that("sampling uses the seed and handles edge cases", {
  region <- ellipsoid(c(0.5, 0.5), c(0.3, 0.1))
  one <- withr::with_seed(14, region_sample(region, 10))
  expect_identical(withr::with_seed(14, region_sample(region, 10)), one)
  expect_false(identical(withr::with_seed(15, region_sample(region, 10)), one))
  expect_identical(region_sample(region, 0), matrix(0, 0, 2, dimnames = list(NULL, c("a", "b"))))
  expect_identical(dim(withr::with_seed(1, region_sample(region, 1))), c(1L, 2L))
  expect_error(region_sample(region, -1), "n")
  # the cube holds only 0.4% of a ball around it in ten dimensions
  wide <- ellipsoid(rep(0.5, 10), rep(sqrt(10) / 2, 10))
  u <- withr::with_seed(16, region_sample(wide, 200))
  expect_identical(dim(u), c(200L, 10L))
  expect_true(all(u >= 0 & u <= 1))
})

test_that("sampling fails clearly without overlap", {
  expect_error(region_sample(region_box(c(a = 1.2), 1.5), 5), "outside the original bounds")
  # bounding box overlaps, region does not
  touching <- ellipsoid(c(1.25, 1.25), c(0.3, 0.3))
  expect_error(withr::with_seed(17, region_sample(touching, 5)), "outside the original bounds")
  expect_equal(region_volume(touching), 0)
  # touches the cube up to rounding error
  for (x in -0.3 * (1 + (-3:3) * .Machine$double.eps)) {
    expect_equal(region_volume(ellipsoid(c(x, 0.5), c(0.3, 0.2))), 0)
  }
})

test_that("the cube is mapped into the region and back", {
  withr::with_seed(18, for (p in c(1, 2, 5)) {
    M <- matrix(rnorm(p * p), p)
    regions <- list(
      region_box(stats::setNames(rep(0.1, p), letters[1:p]), rep(0.3, p)),
      parallelotope(runif(p), M),
      ellipsoid(runif(p), exp(rnorm(p)), random_rotation(p))
    )
    z <- rbind(0, 1, matrix(runif(50 * p, -1, 1), 50))
    faces <- z[-1, , drop = FALSE] / apply(abs(z[-1, , drop = FALSE]), 1, max)
    for (region in regions) {
      u <- cube_to_unit(region, z)
      expect_equal(unit_to_cube(region, u), z, tolerance = 1e-9)
      expect_true(all(region_margin(region, u) >= -1e-9))
      expect_equal(u[1, ], region$centre)
      expect_equal(region_margin(region, cube_to_unit(region, faces)), rep(0, 51), tolerance = 1e-9)
      # the margin is the distance to the faces of the cube
      expect_equal(region_margin(region, u), 1 - apply(abs(z), 1, max), tolerance = 1e-9)
    }
    expect_equal(cube_to_unit(regions[[2]], z), sweep(z %*% t(M), 2, regions[[2]]$centre, "+"),
      ignore_attr = TRUE)
  })
  # by hand: (1, 1) is pulled back to length 1, (0.5, 0) stays, tiny values survive
  ball <- ellipsoid(c(0, 0), c(1, 1))
  z <- rbind(c(1, 1), c(0.5, 0), c(1e-200, 0), c(0, 0))
  expected <- rbind(c(1, 1) / sqrt(2), c(0.5, 0), c(1e-200, 0), c(0, 0))
  expect_equal(unname(cube_to_unit(ball, z)), expected)
})

test_that("widened boxes cover whole cells and decode to their end integers", {
  spec <- scaling_spec(paradox::ps(
    lin = paradox::p_int(1, 5),
    log = paradox::p_int(0, 50, logscale = TRUE),
    dbl = paradox::p_dbl(0, 1)
  ))
  ends <- list(
    list(low = c(2, 3), high = c(4, 7)),     # inner integers
    list(low = c(1, 0), high = c(5, 50)),    # first and last
    list(low = c(1, 0), high = c(1, 0)),     # a single one, first
    list(low = c(5, 50), high = c(5, 50)),   # last
    list(low = c(3, 1), high = c(3, 1))      # inner
  )
  for (end in ends) {
    u <- to_unit(data.frame(lin = c(end$low[1], end$high[1]),
      log = c(end$low[2], end$high[2]), dbl = c(0.3, 0.7)), spec)
    box <- widen_to_cells(u[1, ], u[2, ], spec)
    expect_equal(c(box$lower["dbl"], box$upper["dbl"]), c(dbl = 0.3, dbl = 0.7))
    # cells written out by hand
    expect_equal(box$lower[["lin"]], (end$low[1] - 1) / 5, tolerance = 1e-5)
    expect_equal(box$upper[["lin"]], end$high[1] / 5, tolerance = 1e-5)
    log_position <- function(k) log(max(k, 0.5) / 0.5) / log(51 / 0.5)
    expect_equal(box$lower[["log"]], log_position(end$low[2]), tolerance = 1e-5)
    expect_equal(box$upper[["log"]], log_position(end$high[2] + 1), tolerance = 1e-5)

    region <- region_box(box$lower, box$upper)
    edges <- cube_to_unit(region, rbind(rep(-1, 3), rep(1, 3)))
    x <- unit_to_original(edges, spec)
    expect_identical(x$lin, as.integer(c(end$low[1], end$high[1])))
    expect_identical(x$log, as.integer(c(end$low[2], end$high[2])))
    # the training points are inside, also 0 on a log scale
    expect_true(all(region_contains(region, u)))
    # widening twice changes nothing
    expect_equal(widen_to_cells(box$lower, box$upper, spec), box, tolerance = 1e-12)
  }
})

test_that("widening works for huge ranges and bounds outside the cube", {
  top <- .Machine$integer.max - 1L
  spec <- scaling_spec(paradox::ps(
    lin = paradox::p_int(1, top), log = paradox::p_int(1, top, logscale = TRUE)
  ))
  for (k in c(1L, 2L, 123456789L, top - 1L, top)) {
    u <- to_unit(data.frame(lin = k, log = k), spec)
    box <- widen_to_cells(u[1, ], u[1, ], spec)
    edges <- cube_to_unit(region_box(box$lower, box$upper), rbind(c(-1, -1), c(1, 1)))
    x <- unit_to_original(edges, spec, clip = TRUE)
    expect_identical(x$lin, c(k, k))
    expect_identical(x$log, c(k, k))
  }
  spec <- scaling_spec(paradox::ps(k = paradox::p_int(1, 4)))
  box <- widen_to_cells(c(k = -0.2), c(k = 1.3), spec)
  expect_equal(c(box$lower, box$upper), c(k = 0, k = 1), tolerance = 1e-5)
  expect_error(widen_to_cells(c(k = 0.5), c(k = 0.2), spec), "lower")
})

test_that("a widened box gives every integer in it the same share", {
  spec <- scaling_spec(paradox::ps(k = paradox::p_int(1, 10)))
  u <- to_unit(data.frame(k = c(4, 6)), spec)
  box <- widen_to_cells(u[1, ], u[2, ], spec)
  sample <- withr::with_seed(19, region_sample(region_box(box$lower, box$upper), 6000))
  counts <- table(unit_to_original(sample, spec)$k)
  expect_identical(names(counts), c("4", "5", "6"))
  expect_gt(stats::chisq.test(counts)$p.value, 0.001)
})

test_that("widened bounds decode correctly for large integers in a narrow log range", {
  for (range in list(c(1e9, 1.1e9), c(3e8, 3.3e8), c(2147483645, 2147483646))) {
    spec <- scaling_spec(paradox::ps(k = paradox::p_int(range[1], range[2], logscale = TRUE)))
    values <- unique(round(seq(range[1], range[2], length.out = 50)))
    for (k in values) {
      u <- to_unit(data.frame(k = k), spec)[1, ]
      bounds <- widen_to_cells(u, u, spec)
      ends <- unit_to_original(matrix(c(bounds$lower, bounds$upper)), spec)$k
      expect_identical(ends, rep(as.integer(k), 2))
    }
  }
})
