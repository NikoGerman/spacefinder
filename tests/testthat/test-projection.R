# a tilted region of each shape in `p` dimensions
some_region <- function(shape, p) {
  withr::with_seed(p, {
    M <- matrix(rnorm(p * p), p)
    A <- if (shape == "box") {
      diag(runif(p, 1, 4), p)
    } else if (shape == "ellipsoid") {
      crossprod(M) + diag(p)
    } else {
      M + diag(3, p)
    }
    new_region(shape, A, -drop(A %*% runif(p, 0.3, 0.7)), letters[seq_len(p)])
  })
}

# Is each point inside the convex, counterclockwise polygon?
in_polygon <- function(points, polygon, tolerance) {
  after <- polygon[c(2:nrow(polygon), 1), , drop = FALSE]
  inside <- rep(TRUE, nrow(points))
  for (k in seq_len(nrow(polygon))) {
    edge <- after[k, ] - polygon[k, ]
    length <- sqrt(sum(edge^2))
    if (length > 0) {
      cross <- edge[1] * (points[, 2] - polygon[k, 2]) - edge[2] * (points[, 1] - polygon[k, 1])
      inside <- inside & cross / length >= -tolerance
    }
  }
  inside
}

test_that("the projection contains the region and every part of the outline is reached", {
  angle <- seq(0, 2 * pi, length.out = 50)
  directions <- cbind(cos(angle), sin(angle))
  for (shape in c("box", "parallelotope", "ellipsoid")) {
    for (p in c(2, 3, 5)) {
      region <- some_region(shape, p)
      points <- withr::with_seed(1, canonical_to_unit(region, sample_canonical(2000, p, shape)))
      for (pair in list(c(1, 2), c(p, 1))) {
        outline <- project_region(region, pair[1], pair[2])
        expect_true(all(in_polygon(points[, pair], outline, 1e-4)))
        # the furthest point of the region in each direction, computed exactly
        B <- region$inverse[pair, ]
        reach <- apply(directions, 1, function(d) {
          w <- drop(d %*% B)
          sum(d * region$centre[pair]) + if (shape == "ellipsoid") sqrt(sum(w^2)) else sum(abs(w))
        })
        expect_equal(apply(outline %*% t(directions), 2, max), reach, tolerance = 1e-4)
      }
    }
  }
})

test_that("polygons are cut to the unit square", {
  square <- function(lower, upper) {
    cbind(c(lower, upper, upper, lower), c(lower, lower, upper, upper))
  }
  area <- function(p) {
    after <- p[c(2:nrow(p), 1), ]
    sum(p[, 1] * after[, 2] - after[, 1] * p[, 2]) / 2
  }
  expect_equal(area(clip_polygon(square(0.2, 0.4))), 0.04)
  expect_equal(area(clip_polygon(square(-1, 2))), 1)
  expect_equal(area(clip_polygon(square(0.5, 2))), 0.25)
  expect_identical(nrow(clip_polygon(square(2, 3))), 0L)
  diamond <- cbind(c(0, 1, 0, -1), c(-1, 0, 1, 0))
  expect_equal(area(clip_polygon(diamond)), 0.5)
})

test_that("the outline of a square and of a hexagon", {
  expect_equal(nrow(zonogon(diag(2))), 4)
  expect_setequal(paste(zonogon(diag(2))[, 1], zonogon(diag(2))[, 2]), c("-1 -1", "1 -1", "1 1", "-1 1"))
  hexagon <- zonogon(cbind(c(1, 0), c(0, -1), c(-1, -1), c(0, 0)))
  expect_equal(nrow(hexagon), 6)
  expect_equal(apply(hexagon, 2, range), cbind(c(-2, 2), c(-2, 2)))
})

test_that("labels stand at the positions of their values, also for log and integer axes", {
  spec <- scaling_spec(paradox::ps(
    a = paradox::p_dbl(1e-5, 1, logscale = TRUE), b = paradox::p_int(1, 20),
    c = paradox::p_int(1, 5000, logscale = TRUE), d = paradox::p_dbl(2^-10, 2^10, logscale = TRUE),
    e = paradox::p_dbl(0.1, 0.3, logscale = TRUE), f = paradox::p_int(3, 4)
  ))
  for (id in spec$ids) {
    ticks <- axis_ticks(id, spec)
    expect_gte(length(ticks$values), 2)
    back <- unit_to_original(
      matrix(ticks$at, length(ticks$at), length(spec$ids), dimnames = list(NULL, spec$ids)),
      spec, clip = TRUE
    )[[id]]
    expect_equal(back, ticks$values, tolerance = 1e-10)
    shown <- if (is.expression(ticks$labels)) {
      vapply(ticks$labels, eval, numeric(1))
    } else {
      as.numeric(ticks$labels)
    }
    expect_equal(shown, ticks$values, tolerance = 1e-2)
  }
  expect_identical(axis_ticks("a", spec)$values, 10^c(-5, -3, -1))
  expect_identical(log2(axis_ticks("d", spec)$values), c(-10, -5, 0, 5, 10))
  expect_identical(axis_ticks("f", spec)$values, c(3, 4))
})
