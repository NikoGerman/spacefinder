library(paradox)

# Random ParamSet mixing doubles and integers, linear and log scale
random_space <- function(p) {
  domains <- lapply(seq_len(p), function(j) {
    log_lower <- runif(1, -12, 5)
    int_lower <- sample(0:20, 1)
    int_upper <- int_lower + sample(c(1, 5, 1000), 1)
    switch(sample(5, 1),
      p_dbl(-exp(log_lower), runif(1, 0, 1000)),
      p_dbl(exp(log_lower), exp(log_lower + runif(1, 0.1, 15)), logscale = TRUE),
      p_int(-int_upper, int_lower),
      p_int(int_lower, int_upper),
      p_int(int_lower, int_upper, logscale = TRUE)
    )
  })
  names(domains) <- sample(letters, p)
  ParamSet$new(domains)
}

random_unit <- function(n, p, seed = 1) {
  u <- withr::with_seed(seed, matrix(runif(n * p), n, p))
  u[1, ] <- 0
  u[n, ] <- 1
  u
}

transpose <- function(param_set, x) {
  Design$new(param_set, data.table::copy(x), remove_dupl = FALSE)$transpose()
}

rows <- function(x) {
  lapply(seq_len(nrow(x)), function(i) lapply(as.list(x), `[`, i))
}

mixed_space <- function() {
  ps(
    lr = p_dbl(1e-5, 1, logscale = TRUE),
    depth = p_int(1, 20),
    trees = p_int(1, 100, logscale = TRUE),
    drop = p_dbl(0, 0.5)
  )
}

test_that("supported spaces are accepted and classified", {
  space <- mixed_space()
  expect_identical(assert_scalable_space(space), space)
  spec <- scaling_spec(space)
  expect_identical(spec$ids, c("lr", "depth", "trees", "drop"))
  expect_identical(unname(spec$logscale), c(TRUE, FALSE, TRUE, FALSE))
  expect_identical(unname(spec$integer), c(FALSE, TRUE, TRUE, FALSE))
})

test_that("search spaces built from tune tokens and unions work", {
  learner_space <- ps(size = p_int(1), rate = p_dbl(0, 1), k = p_int(1))
  learner_space$set_values(
    size = to_tune(1, 100, logscale = TRUE),
    rate = to_tune(1e-4, 1, logscale = TRUE),
    k = to_tune(2, 9)
  )
  spec <- scaling_spec(learner_space$search_space())
  expect_identical(unname(spec$integer[c("size", "rate", "k")]), c(TRUE, FALSE, TRUE))

  union <- ps_union(list(a = mixed_space(), b = ps(k = p_int(1, 9, logscale = TRUE))))
  spec <- scaling_spec(union)
  x <- unit_to_original(random_unit(20, 5), spec)
  expect_identical(names(x), union$ids())
  expect_equal(unit_to_original(to_unit(x, spec), spec), x, tolerance = 1e-10)
})

test_that("unsupported spaces fail and name the parameter", {
  expect_error(assert_scalable_space(list()), "param_set")
  expect_error(assert_scalable_space(ps()), "no parameters")
  ok <- p_dbl(0, 1)
  expect_error(
    assert_scalable_space(ps(ok = ok, opt = p_fct(c("a", "b")))),
    "Non-numeric.*'opt'.*p_dbl"
  )
  expect_error(assert_scalable_space(ps(ok = ok, flag = p_lgl())), "'flag'")
  expect_error(assert_scalable_space(ps(ok = ok, any = p_uty())), "'any'")
  expect_error(
    assert_scalable_space(ps(ok = ok, a = p_dbl(0), b = p_int())),
    "Unbounded.*'a', 'b'.*bounds"
  )
  expect_error(assert_scalable_space(ps(ok = ok, a = p_int(1, logscale = TRUE))), "Unbounded.*'a'")
  expect_error(
    assert_scalable_space(ps(ok = ok, a = p_dbl(-3, 0, trafo = function(x) 10^x))),
    "trafo.*'a'.*logscale = TRUE"
  )
  expect_error(assert_scalable_space(ps(ok = ok, a = p_dbl(0, 1, trafo = exp))), "trafo.*'a'")
  expect_error(
    assert_scalable_space(ps(ok = ok, .extra_trafo = function(x, param_set) x)),
    "extra_trafo"
  )
  expect_error(assert_scalable_space(ps(ok = ok, .constraint = function(x) TRUE)), "constraint")
  expect_error(
    assert_scalable_space(ps(k = p_int(1, 5), a = p_dbl(0, 1, depends = k == 2))),
    "Dependent.*'a'"
  )
})

test_that("parameters with a set value fail", {
  space <- mixed_space()
  space$values <- list(depth = 3L)
  expect_error(assert_scalable_space(space), "set value.*'depth'.*values <- list\\(\\)")
  space$values <- list()
  expect_identical(assert_scalable_space(space), space)

  tokens <- ps(rate = p_dbl(0, 1))
  tokens$set_values(rate = to_tune(0.1, 0.5))
  expect_error(assert_scalable_space(tokens), "'rate'.*search_space\\(\\)")
})

test_that("parameters with a single possible value fail", {
  for (domain in list(
    p_dbl(2, 2), p_int(2, 2),
    p_dbl(2, 2, logscale = TRUE), p_int(2, 2, logscale = TRUE),
    p_int(0, 0, logscale = TRUE)
  )) {
    space <- ps(ok = p_dbl(0, 1), a = domain)
    expect_error(assert_scalable_space(space), "single possible value.*'a'")
  }
})

test_that("known values map to known positions", {
  spec <- scaling_spec(mixed_space())
  u <- to_unit(data.frame(lr = 10^-(5:0), depth = 1, trees = 1, drop = 0.25), spec)
  expect_equal(u[, "lr"], 0:5 / 5, tolerance = 1e-12)
  expect_equal(u[1, "depth"], c(depth = 0.5 / 20))
  expect_equal(u[1, "trees"], c(trees = log(1.5) / log(101)), tolerance = 1e-12)
  expect_equal(u[1, "drop"], c(drop = 0.5))

  spec <- scaling_spec(ps(k = p_int(-2, 1)))
  expect_equal(to_unit(data.frame(k = -2:1), spec)[, "k"], c(1, 3, 5, 7) / 8)

  spec <- scaling_spec(ps(k = p_int(0, 10, logscale = TRUE)))
  u <- to_unit(data.frame(k = c(0, 10)), spec)
  expect_equal(u[, "k"], c(0, log(21) / log(22)), tolerance = 1e-12)
})

test_that("round trips are exact over random spaces", {
  withr::with_seed(1, {
    for (i in 1:60) {
      p <- sample(1:5, 1)
      spec <- scaling_spec(random_space(p))
      u <- random_unit(30, p, seed = i)
      colnames(u) <- spec$ids
      continuous <- !spec$integer

      original <- unit_to_original(u, spec)
      back <- to_unit(original, spec)
      expect_true(all(back >= 0 & back <= 1))
      expect_lt(max(0, abs(back - u)[, continuous]), 1e-10)

      again <- unit_to_original(back, spec)
      for (id in spec$ids) {
        if (spec$integer[[id]]) {
          expect_identical(again[[id]], original[[id]])
        } else {
          expect_equal(again[[id]], original[[id]], tolerance = 1e-10)
        }
      }

      x <- as.matrix(unit_to_internal(u, spec, round = FALSE))
      width <- spec$upper - spec$lower
      expect_lt(max(abs(sweep(sweep(x, 2, spec$lower), 2, width, "/") - u)), 1e-10)
    }
  })
})

test_that("every integer survives, on linear and log scale", {
  for (lower in c(0, 1, 7)) {
    k <- lower:500
    spec <- scaling_spec(ps(
      lin = p_int(lower, 500),
      log = p_int(lower, 500, logscale = TRUE)
    ))
    x <- unit_to_original(to_unit(data.frame(lin = k, log = k), spec), spec)
    expect_identical(x$lin, k)
    expect_identical(x$log, k)
  }

  k <- 0:200000
  spec <- scaling_spec(ps(k = p_int(0, 200000, logscale = TRUE)))
  expect_identical(unit_to_original(to_unit(data.frame(k = k), spec), spec)$k, k)

  top <- .Machine$integer.max
  spec <- scaling_spec(ps(k = p_int(1, top, logscale = TRUE), l = p_int(-top, top)))
  k <- c(1:3, top - 2:0)
  x <- unit_to_original(to_unit(data.frame(k = k, l = k), spec), spec)
  expect_identical(x$k, k)
  expect_identical(x$l, k)
})

test_that("paradox decodes log(k + 0.5) to k", {
  skip_on_cran()
  k <- 0:1000
  space <- ps(k = p_int(0, 1000, logscale = TRUE))
  decoded <- transpose(space, data.table::data.table(k = log(k + 0.5)))
  expect_identical(vapply(decoded, `[[`, integer(1), "k"), k)
})

test_that("uniform u gives every integer its share, as in paradox", {
  u <- matrix((seq_len(60000) - 0.5) / 60000, dimnames = list(NULL, "k"))
  for (bounds in list(c(1, 3), c(0, 1), c(-2, 2), c(1, 20))) {
    space <- ps(k = p_int(bounds[1], bounds[2]))
    k <- unit_to_original(u, scaling_spec(space))$k
    expect_identical(sort(unique(k)), as.integer(bounds[1]:bounds[2]))
    expect_true(all(table(k) == 60000 / (diff(bounds) + 1)))
    expect_identical(k, space$qunif(data.table::as.data.table(u))$k)
  }

  # on a log scale the share of k is the width of its cell
  space <- ps(k = p_int(1, 5, logscale = TRUE))
  k <- unit_to_original(u, scaling_spec(space))$k
  expect_equal(as.vector(table(k)) / 60000, log(2:6 / 1:5) / log(6), tolerance = 1e-4)
})

test_that("continuous integer coordinates decode to the same integer", {
  spec <- scaling_spec(ps(k = p_int(1, 4)))
  u <- matrix(c(0, 0.1, 0.4, 0.6, 1))
  x <- unit_to_internal(u, spec, round = FALSE)$k
  expect_equal(x, c(0.5, 0.9, 2.1, 2.9, 4.5))
  expect_identical(unit_to_internal(u, spec)$k, c(1L, 1L, 2L, 3L, 4L))
  # a point on the edge between two cells belongs to the upper one
  expect_identical(unit_to_internal(matrix(0:4 / 4), spec)$k, c(1L, 2L, 3L, 4L, 4L))
})

test_that("the transformation is identical to paradox's", {
  skip_on_cran()
  for (bounds in list(c(0, 700), c(1, 100), c(90, 1e5), c(1, .Machine$integer.max))) {
    space <- ps(
      int = p_int(bounds[1], bounds[2], logscale = TRUE),
      dbl = p_dbl(max(bounds[1], 1e-8), bounds[2], logscale = TRUE)
    )
    spec <- scaling_spec(space)
    u <- cbind(c(0, seq(0, 1, length.out = 300), 1), c(1, seq(1, 0, length.out = 300), 0))
    expect_identical(rows(unit_to_original(u, spec)), transpose(space, unit_to_internal(u, spec)))
    # decoding the continuous coordinate gives the same integer as well
    continuous <- unit_to_internal(u, spec, round = FALSE)
    expect_identical(rows(unit_to_original(u, spec)), transpose(space, continuous))
  }
})

test_that("results agree with paradox's own transformation", {
  skip_on_cran()
  withr::with_seed(2, {
    for (i in 1:20) {
      p <- sample(1:4, 1)
      space <- random_space(p)
      spec <- scaling_spec(space)

      u <- random_unit(15, p, seed = i)
      internal <- unit_to_internal(u, spec)
      expect_true(space$check_dt(internal))
      expect_identical(rows(unit_to_original(u, spec)), transpose(space, internal))

      # paradox maps [0, 1] to continuous parameters with its quantile function
      colnames(u) <- spec$ids
      continuous <- names(which(space$class == "ParamDbl"))
      expect_equal(
        as.list(unit_to_internal(u, spec, round = FALSE))[continuous],
        as.list(space$qunif(data.table::as.data.table(u)))[continuous],
        tolerance = 1e-12
      )
      integers <- names(which(space$class == "ParamInt"))
      expect_identical(
        as.list(internal)[integers],
        as.list(space$qunif(data.table::as.data.table(u)))[integers]
      )

      # values drawn by paradox, which are not on our integer grid
      design <- SamplerUnif$new(space)$sample(15)
      drawn <- data.table::rbindlist(design$transpose())
      expect_equal(unit_to_original(to_unit(drawn, spec), spec), drawn, tolerance = 1e-10)
    }
  })
})

test_that("changing units leaves u unchanged", {
  time <- withr::with_seed(3, c(0.1, exp(runif(50, log(0.1), log(10))), 10))
  for (logscale in c(FALSE, TRUE)) {
    seconds <- scaling_spec(ps(time = p_dbl(0.1, 10, logscale = logscale)))
    millis <- scaling_spec(ps(time = p_dbl(100, 10000, logscale = logscale)))
    expect_equal(
      to_unit(data.frame(time = time), seconds),
      to_unit(data.frame(time = 1000 * time), millis),
      tolerance = 1e-12
    )
  }
})

test_that("column types match the parameter", {
  spec <- scaling_spec(mixed_space())
  u <- random_unit(5, 4)
  types <- function(x) unname(vapply(x, typeof, character(1)))
  internal <- unit_to_internal(u, spec)
  expect_s3_class(internal, "data.table")
  expect_identical(types(internal), c("double", "integer", "double", "double"))
  expect_identical(types(unit_to_internal(u, spec, round = FALSE)), rep("double", 4))
  original <- unit_to_original(u, spec)
  expect_s3_class(original, "data.table")
  expect_identical(types(original), c("double", "integer", "integer", "double"))
})

test_that("single parameter, single row and zero rows work", {
  one <- scaling_spec(ps(lr = p_dbl(1e-3, 1, logscale = TRUE)))
  u <- to_unit(data.frame(lr = 1e-3), one)
  expect_identical(dim(u), c(1L, 1L))
  expect_equal(unit_to_original(u, one)$lr, 1e-3)

  spec <- scaling_spec(mixed_space())
  row <- unit_to_original(matrix(0.3, 1, 4), spec)
  expect_identical(dim(to_unit(row, spec)), c(1L, 4L))

  empty <- to_unit(head(as.data.frame(row), 0), spec)
  expect_identical(empty, matrix(numeric(), 0, 4, dimnames = list(NULL, spec$ids)))
  for (f in list(unit_to_internal, unit_to_original)) {
    x <- f(empty, spec)
    expect_identical(nrow(x), 0L)
    expect_identical(lapply(x, typeof), lapply(f(matrix(0.3, 1, 4), spec), typeof))
  }
})

test_that("column order and extra columns do not matter", {
  spec <- scaling_spec(mixed_space())
  data <- as.data.frame(unit_to_original(random_unit(10, 4), spec))
  u <- to_unit(data, spec)
  expect_identical(colnames(u), spec$ids)
  shuffled <- cbind(task = "a", data[, c(3, 1, 4, 2)], auc = NA)
  expect_identical(to_unit(shuffled, spec), u)
  expect_identical(to_unit(data.table::as.data.table(shuffled), spec), u)
})

test_that("inputs are not modified by reference", {
  space <- mixed_space()
  spec <- scaling_spec(space)
  data <- unit_to_original(random_unit(10, 4), spec)
  data_before <- data.table::copy(data)
  u <- to_unit(data, spec)
  expect_identical(data, data_before)

  u_before <- u + 0
  unit_to_internal(u, spec)
  original <- unit_to_original(u, spec)
  expect_identical(u, u_before)

  # later changes to the ParamSet do not reach the spec
  space$extra_trafo <- function(x, param_set) stop("not used")
  expect_identical(unit_to_original(u, spec), original)
})

test_that("invalid data fails and names the column", {
  spec <- scaling_spec(mixed_space())
  data <- data.frame(lr = c(0.1, 0.2, 0.3), depth = 1:3, trees = 1:3, drop = 0.1)
  broken <- function(...) to_unit(utils::modifyList(data, list(...)), spec)

  expect_error(to_unit(data[, c("lr", "trees")], spec), "'depth', 'drop'")
  expect_error(broken(lr = c(NA, 0.1, NaN)), "'lr' has 2 missing")
  expect_error(broken(drop = c(Inf, 0.1, 0.1)), "'drop' has 1 missing or infinite")
  expect_error(broken(lr = c("a", "b", "c")), "'lr'.*numeric.*character")
  expect_error(broken(lr = factor(1:3)), "'lr'.*numeric.*factor")
  expect_error(broken(depth = c(1, 2.5, 3)), "'depth' has 1 non-integer")
  expect_error(broken(trees = c(1.5, 2.5, 3)), "'trees' has 2 non-integer")
  expect_error(broken(depth = c(0, 21, 3)), "'depth' has 2 value.*\\[1, 20\\].*from 0 to 21")
  expect_error(broken(trees = c(0, 5, 5)), "'trees' has 1 value.*\\[1, 100\\]")
  expect_error(broken(drop = c(0.6, 0.1, 0.1)), "'drop' has 1 value.*\\[0, 0.5\\]")
  # zero and negative values on a log scale give an error, not a warning
  expect_no_warning(expect_error(broken(lr = c(-3, 0, 0.1)), "'lr' has 2 value.*original scale"))
  expect_error(
    to_unit(data.frame(k = -1), scaling_spec(ps(k = p_int(0, 10, logscale = TRUE)))),
    "'k' has 1 value"
  )
})

test_that("values on a bound up to floating point error are accepted", {
  spec <- scaling_spec(ps(
    lin = p_dbl(0.1, 0.3),
    log = p_dbl(1e-5, 0.3, logscale = TRUE),
    far = p_dbl(1e6, 1e6 + 1e-3),
    int = p_int(1, 3)
  ))
  eps <- .Machine$double.eps
  u <- to_unit(data.frame(
    lin = c(0.1 * (1 - eps), 0.1 + 0.2),
    log = c(1e-5 * (1 - 2 * eps), 0.1 + 0.2),
    far = c(1e6 * (1 - eps), (1e6 + 1e-3) * (1 + eps)),
    int = c(1 - 1e-12, 3 + 1e-12)
  ), spec)
  expect_identical(unname(u[, c("lin", "log", "far")]), matrix(c(0, 1), 2, 3))
  expect_equal(u[, "int"], c(1, 5) / 6)
  expect_error(to_unit(data.frame(lin = 0.3 + 1e-6, log = 0.1, far = 1e6, int = 1), spec), "'lin'")
})

test_that("u outside the unit cube is an error unless clipped", {
  spec <- scaling_spec(mixed_space())
  u <- rbind(rep(-0.2, 4), rep(0.5, 4), rep(1.1, 4))
  for (f in list(unit_to_internal, unit_to_original)) {
    expect_error(f(u, spec), "2 of 3 points.*-0.2 to 1.1")
    expect_identical(f(u, spec, clip = TRUE), f(pmin(pmax(u, 0), 1), spec))
    # rounding error does not need `clip`
    expect_identical(f(matrix(c(-1e-12, 1 + 1e-12), 2, 4), spec), f(matrix(c(0, 1), 2, 4), spec))
  }
  x <- unit_to_internal(u, spec, round = FALSE, clip = TRUE)
  expect_identical(vapply(x, `[`, numeric(1), 1), spec$lower)
  expect_identical(vapply(x, `[`, numeric(1), 3), spec$upper)
})

test_that("malformed u is an error", {
  spec <- scaling_spec(mixed_space())
  expect_error(unit_to_internal(rep(0.5, 4), spec), "matrix")
  expect_error(unit_to_internal(matrix(0.5, 1, 3), spec), "4 cols")
  expect_error(unit_to_internal(matrix(NaN, 1, 4), spec, clip = TRUE), "missing")
  expect_error(
    unit_to_internal(matrix(0.5, 1, 4, dimnames = list(NULL, rev(spec$ids))), spec),
    "column names"
  )
})

test_that("integer64 columns are refused instead of misread", {
  spec <- scaling_spec(paradox::ps(k = paradox::p_int(0, 10)))
  # the integer64 values 3 and 5, built without the bit64 package
  k <- structure(c(1.482197e-323, 2.470328e-323), class = "integer64")
  expect_error(to_unit(data.table::data.table(k = k), spec), "integer64")
})

test_that("large integers with floating point error are accepted", {
  spec <- scaling_spec(paradox::ps(k = paradox::p_int(1, 2e9, logscale = TRUE)))
  u <- to_unit(data.frame(k = exp(log(123456789))), spec)
  expect_identical(unit_to_original(u, spec)$k, 123456789L)
  expect_error(to_unit(data.frame(k = 1e9 - 0.5), spec), "non-integer")
})

test_that("duplicated columns and overflowing bounds are errors", {
  spec <- scaling_spec(paradox::ps(k = paradox::p_int(1, 3)))
  data <- stats::setNames(data.frame(1, 2), c("k", "k"))
  expect_error(to_unit(data, spec), "Duplicated column")
  expect_error(scaling_spec(paradox::ps(x = paradox::p_dbl(-1.7e308, 1.7e308))), "Unbounded")
})

test_that("points just outside the unit cube are errors without clip", {
  spec <- scaling_spec(paradox::ps(x = paradox::p_dbl(0, 1)))
  expect_error(unit_to_internal(matrix(1 + 1e-6), spec), "outside")
  expect_error(unit_to_internal(matrix(-1e-6), spec), "outside")
})

test_that("messages show small violations of the bounds", {
  spec <- scaling_spec(paradox::ps(k = paradox::p_int(1, 1e7)))
  expect_error(to_unit(data.frame(k = 10000001), spec), "10000001")
})

test_that("with extend, values outside the bounds continue the scale", {
  spec <- scaling_spec(paradox::ps(
    x = paradox::p_dbl(0, 10), r = paradox::p_dbl(0.01, 1, logscale = TRUE),
    k = paradox::p_int(1, 10), l = paradox::p_int(0, 9, logscale = TRUE)
  ))
  data <- data.frame(x = c(5, 20, -10), r = c(0.1, 100, 0), k = c(1, 11, 0), l = c(0, 99, -1))
  u <- to_unit(data, spec, extend = TRUE)
  expect_equal(u[, "x"], c(0.5, 2, -1))
  expect_equal(u[, "r"], c(0.5, 2, -Inf))
  expect_equal(u[, "k"], c(0.05, 1.05, -0.05))
  expect_equal(u[, "l"], c(0, log(99.5 / 0.5) / log(10 / 0.5), -Inf))
  # inside the bounds nothing changes, and other errors remain
  expect_identical(u[1, , drop = FALSE], to_unit(data[1, ], spec))
  expect_error(to_unit(data, spec), "outside the bounds")
  expect_error(to_unit(transform(data, x = NA_real_), spec, extend = TRUE), "missing")
})
