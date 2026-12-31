space <- function() {
  paradox::ps(
    learning_rate = paradox::p_dbl(1e-5, 1, logscale = TRUE),
    max_depth = paradox::p_int(1, 20)
  )
}

benchmark_task <- function(data = benchmark_data, by = "optimizer", ...) {
  as_task_subspace(data, target = "auc", direction = "maximize", param_set = space(),
    task_col = "task", by = by, ...)
}

svm_task <- function() {
  as_task_subspace(svm_runs, target = "auc", direction = "maximize", task_col = "task",
    param_set = paradox::ps(
      cost = paradox::p_dbl(2^-10, 2^10, logscale = TRUE),
      gamma = paradox::p_dbl(2^-10, 2^10, logscale = TRUE)
    ))
}

# every configuration counts as good, one task
plain_task <- function(data, param_set) {
  data$score <- 0
  as_task_subspace(data, target = "score", direction = "maximize", param_set = param_set)
}

box <- function(...) LearnerSubspaceBox$new(...)

test_that("changing units leaves the region unchanged", {
  data <- withr::with_seed(1, data.frame(
    time = c(runif(57, 2, 3), 0.5, 7, 9), rate = 10^runif(60, -3, -1), score = runif(60)
  ))
  make <- function(factor) {
    data$time <- data$time * factor
    data$rate <- data$rate * factor
    as_task_subspace(data, target = "score", direction = "maximize", param_set = paradox::ps(
      time = paradox::p_dbl(0.1 * factor, 10 * factor),
      rate = paradox::p_dbl(1e-4 * factor, 1 * factor, logscale = TRUE)
    ))
  }
  seconds <- box(top_frac = 1)$train(make(1))
  for (factor in c(1000, 1 / 3600)) {
    other <- box(top_frac = 1)$train(make(factor))
    expect_equal(other$volume, seconds$volume)
    expect_identical(other$outliers$.row, seconds$outliers$.row)
    expect_equal(other$bounds$lower, seconds$bounds$lower * factor)
    expect_equal(other$bounds$upper, seconds$bounds$upper * factor)
    expect_equal(other$predict(make(factor)), seconds$predict(make(1)))
  }
})

test_that("the order of rows and hyperparameters does not matter", {
  learner <- box()$train(benchmark_task())
  shuffled <- benchmark_data[withr::with_seed(2, sample(nrow(benchmark_data))), ]
  other <- box()$train(as_task_subspace(shuffled, target = "auc", direction = "maximize",
    param_set = space()$subset(c("max_depth", "learning_rate")), task_col = "task",
    by = "optimizer"))
  expect_equal(other$volume, learner$volume)
  expect_equal(other$bounds[c(2, 1, 4, 3, 6, 5), ], learner$bounds)
})

test_that("minimising 1 - auc gives the same region", {
  data <- data.table::copy(benchmark_data)
  data$error <- 1 - data$auc
  task <- as_task_subspace(data, target = "error", direction = "minimize", param_set = space(),
    task_col = "task", by = "optimizer")
  expect_equal(box()$train(task)$bounds, box()$train(benchmark_task())$bounds)
})

test_that("the known area of Adam is recovered when outliers are discarded", {
  adam <- benchmark_task(benchmark_data[benchmark_data$optimizer == "Adam", ], by = NULL)
  # the truth: learning_rate from 1e-4 to 1e-2, max_depth from 5 to 12
  learner <- box(max_outlier_frac = 0.05)$train(adam)
  expect_false(any(learner$outliers$good))
  expect_equal(log10(unlist(learner$bounds[1, 2:3])), c(lower = -4, upper = -2), tolerance = 0.05)
  expect_equal(unlist(learner$bounds[2, 2:3]), c(lower = 5, upper = 12))

  learner <- box(max_outlier_frac = 0.1)$train(adam)
  expect_equal(unlist(learner$bounds[2, 2:3]), c(lower = 5, upper = 12))
  # without outliers it is several times too large
  expect_gt(box(max_outlier_frac = 0)$train(adam)$volume, 4 * learner$volume)
})

test_that("every top configuration is inside or an outlier", {
  data <- data.table::copy(benchmark_data)
  data$id <- seq_len(nrow(data))
  task <- benchmark_task(data)
  for (frac in c(0, 0.03, 0.1, 0.3, 0.5)) {
    learner <- box(max_outlier_frac = frac)$train(task)
    top <- task$top(0.1)
    inside <- learner$predict(top)$inside
    outliers <- learner$outliers
    expect_identical(outliers$id, top$id[!inside])
    expect_identical(outliers$.row, outliers$id)
    expect_equal(outliers$.weight, top$.weight[!inside])
    expect_named(outliers, c(names(data), ".row", ".weight"))
    expect_true(all(tapply(outliers$.weight, outliers$optimizer, sum) <= frac + 1e-8))
    if (frac == 0) expect_identical(nrow(outliers), 0L)
  }
})

test_that("without outliers the box runs from the smallest to the largest value", {
  task <- svm_task()
  top <- task$top(0.05)
  learner <- box(top_frac = 0.05, max_outlier_frac = 0)$train(task)
  expect_identical(learner$bounds$parameter, c("cost", "gamma"))
  expect_equal(learner$bounds$lower, c(min(top$cost), min(top$gamma)))
  expect_equal(learner$bounds$upper, c(max(top$cost), max(top$gamma)))
})

test_that("real tuning runs work from data to prediction", {
  task <- svm_task()
  learner <- box()
  expect_identical(learner$train(task), learner)
  # volume and margin, computed by hand from the bounds
  bounds <- learner$bounds
  range <- 20 * log(2)
  expect_equal(learner$volume, prod(log(bounds$upper / bounds$lower)) / range^2)
  prediction <- learner$predict(svm_runs)
  z <- sapply(1:2, function(j) {
    x <- log(svm_runs[[bounds$parameter[j]]])
    centre <- log(bounds$lower[j] * bounds$upper[j]) / 2
    abs(x - centre) / (log(bounds$upper[j] / bounds$lower[j]) / 2)
  })
  expect_equal(prediction$margin, 1 - pmax(z[, 1], z[, 2]))
  expect_identical(prediction$inside, prediction$margin >= 0)
  expect_equal(learner$predict(task), prediction)
  # a small part of the good configurations takes up a large part of the space
  expect_lt(learner$volume, 0.7 * box(max_outlier_frac = 0)$train(task)$volume)
})

test_that("each level gets its own region", {
  learner <- box()$train(benchmark_task())
  expect_named(learner$bounds, c("level", "parameter", "lower", "upper"))
  expect_named(learner$volume, c("Adam", "RMSprop", "SGD"))
  for (one in names(learner$volume)) {
    part <- benchmark_data[benchmark_data$optimizer == one, ]
    alone <- box()$train(benchmark_task(part, by = NULL))
    expect_equal(alone$bounds, learner$bounds[learner$bounds$level == one, -1])
    expect_equal(alone$volume, learner$volume[[one]])
    expect_equal(alone$predict(part), learner$predict(part))
  }
  # mixed levels come back in the order of the input
  i <- withr::with_seed(1, sample(nrow(benchmark_data), 200))
  expect_equal(learner$predict(benchmark_data[i, ]), learner$predict(benchmark_data)[i, ])
})

test_that("a level with a single configuration gets a box of minimum width", {
  data <- data.frame(kind = c(rep("many", 30), "one"), x = c(seq(0, 1, length.out = 30), 0.4),
    k = 5L, score = 1)
  task <- as_task_subspace(data, target = "score", direction = "maximize", by = "kind",
    param_set = paradox::ps(x = paradox::p_dbl(0, 1), k = paradox::p_int(1, 10)))
  learner <- box(max_outlier_frac = 0.5, min_width = 0.02)$train(task)
  one <- learner$bounds[learner$bounds$level == "one", ]
  expect_equal(one$lower, c(0.39, 5))
  expect_equal(one$upper, c(0.41, 5))
  expect_equal(learner$volume[["one"]], 0.02 * 0.1, tolerance = 1e-5)
  expect_equal(learner$predict(data[31, ])$margin, 1, tolerance = 1e-5)
})

test_that("a constant column gets the minimum width, also at a bound", {
  data <- data.frame(x = seq(0.2, 0.8, length.out = 20), constant = 0.5, edge = 0)
  space <- paradox::ps(x = paradox::p_dbl(0, 1), constant = paradox::p_dbl(0, 1),
    edge = paradox::p_dbl(0, 1))
  learner <- box(max_outlier_frac = 0, min_width = 0.1)$train(plain_task(data, space))
  expect_equal(learner$bounds$lower, c(0.2, 0.45, 0))
  expect_equal(learner$bounds$upper, c(0.8, 0.55, 0.1))
  expect_equal(learner$volume, 0.6 * 0.1 * 0.1)
  expect_true(all(learner$predict(data)$inside))
  beyond <- learner$predict(data.frame(x = 0.5, constant = 0.5, edge = c(0.01, -0.01)))
  expect_identical(beyond$inside, c(TRUE, FALSE))
  expect_lt(beyond$margin[2], 0)
})

test_that("integers get whole numbers that belong to the box", {
  space <- paradox::ps(a = paradox::p_int(1, 10), b = paradox::p_int(0, 1000, logscale = TRUE),
    c = paradox::p_int(1, 1000))
  data <- expand.grid(a = 4:6, b = c(0L, 3L, 20L), c = c(300L, 301L))
  learner <- box(max_outlier_frac = 0)$train(plain_task(data, space))
  bounds <- learner$bounds
  expect_equal(bounds$lower[1:2], c(4, 0))
  expect_equal(bounds$upper[1:2], c(6, 20))
  # widened to at least 1% of 1000 values, around 300.5
  expect_true(bounds$lower[3] %in% 295:296 && bounds$upper[3] %in% 305:306)
  # three of ten integers, and the cells of 0 to 20 on the log scale
  cells <- bounds$upper[3] - bounds$lower[3] + 1
  expect_equal(learner$volume, 0.3 * log(21 / 0.5) / log(1001 / 0.5) * cells / 1000,
    tolerance = 1e-5)
  for (j in 1:3) {
    at <- function(value) {
      point <- data.frame(a = 5, b = 3, c = 300)
      point[[j]] <- value
      learner$predict(point)$inside
    }
    expect_true(at(bounds$lower[j]))
    expect_true(at(bounds$upper[j]))
    expect_false(at(bounds$upper[j] + 1))
    expect_false(at(bounds$lower[j] - 1))
  }
})

test_that("the search uses the width of integer cells", {
  # Leaving out k = 6 cuts 3 cells to 2, leaving out x = 0.7 cuts the width from
  # 0.5 to 0.3, which is more. Measured between the integers, 0.2 to 0.1 would
  # look better.
  data <- data.frame(k = c(rep(4:5, 9), 6, 4), x = c(seq(0.2, 0.5, length.out = 18), 0.4, 0.7))
  space <- paradox::ps(k = paradox::p_int(1, 10), x = paradox::p_dbl(0, 1))
  learner <- box(top_frac = 1, max_outlier_frac = 0.05)$train(plain_task(data, space))
  expect_identical(learner$outliers$.row, 20L)
  expect_equal(learner$volume, 0.3 * 0.3, tolerance = 1e-5)
})

test_that("outliers among integers are discarded", {
  space <- paradox::ps(a = paradox::p_int(1, 10), b = paradox::p_int(1, 10))
  data <- data.frame(a = c(rep(4:6, 6), 10, 10), b = c(rep(2:4, each = 6), 3, 3))
  learner <- box(top_frac = 1)$train(plain_task(data, space))
  expect_identical(learner$outliers$.row, 19:20)
  expect_equal(learner$bounds$upper, c(6, 4))
})

test_that("predict() accepts values outside the bounds", {
  space <- paradox::ps(x = paradox::p_dbl(0, 1), r = paradox::p_dbl(0.01, 1, logscale = TRUE),
    k = paradox::p_int(0, 9, logscale = TRUE))
  data <- data.frame(x = c(0, 1), r = c(0.01, 1), k = c(0L, 9L))
  learner <- box(max_outlier_frac = 0)$train(plain_task(data, space))
  expect_equal(learner$volume, 1, tolerance = 1e-5)
  new <- data.frame(
    x = c(0, 1, 0.5, 1.5, -1e300, 0.5, 0.5, 0.5, 0.5, 0.5),
    r = c(0.01, 1, 0.1, 0.1, 0.1, 0, -5, 10, 0.1, 0.1),
    k = c(0, 9, 3, 3, 3, 3, 3, 3, -1, 10)
  )
  out <- learner$predict(new)
  expect_identical(out$inside, rep(c(TRUE, FALSE), c(3, 7)))
  expect_identical(out$inside, out$margin >= 0)
  expect_equal(out$margin[4], -1)
  expect_identical(out$margin[c(6, 7, 9)], rep(-Inf, 3))
  expect_false(anyNA(out$margin))
  # but tasks still refuse them
  expect_error(plain_task(new, space), "outside the bounds")
})

test_that("the part of a region outside the search space is never inside", {
  # semi-axes 0.5 and 0.3 around (0.9, 0.5), so u1 reaches up to 1.4
  A <- diag(1 / c(0.5, 0.3))
  region <- new_region("ellipsoid", A, -A %*% c(0.9, 0.5), c("a", "b"))
  u <- cbind(a = c(0.9, 1, 1.05, 1.2, 3, -Inf, 0.2), b = 0.5)
  expect_true(all(region_contains(region, u[1:4, ])))
  out <- search_margin(region, u)
  expect_identical(out$inside, rep(c(TRUE, FALSE), c(2, 5)))
  expect_equal(out$margin, c(1, 0.8, -0.1, -0.4, -4, -Inf, -0.4))
})

test_that("predict() ignores the column order and extra columns, and accepts no rows", {
  learner <- box()$train(svm_task())
  new <- data.frame(cost = c(1, 1e-3), gamma = c(0.1, 500))
  out <- learner$predict(new)
  expect_s3_class(out, "data.table")
  expect_identical(learner$predict(cbind(z = "a", new[2:1])), out)
  empty <- learner$predict(new[0, ])
  expect_identical(dim(empty), c(0L, 2L))
  expect_type(empty$inside, "logical")
})

test_that("predict() explains wrong input", {
  learner <- box()$train(benchmark_task())
  good <- data.frame(optimizer = "SGD", learning_rate = 0.01, max_depth = 5)
  expect_error(learner$predict(1:3), "must be a data.frame.*not integer")
  expect_error(learner$predict(good[-1]), "Missing column 'optimizer'")
  expect_error(learner$predict(good[-2]), "Missing column.*'learning_rate'")
  expect_error(learner$predict(rbind(good, transform(good, optimizer = "Lion"))),
    "without a region: 'Lion'.*'Adam', 'RMSprop', 'SGD'")
  expect_error(learner$predict(transform(good, optimizer = NA)), "without a region")
  expect_error(learner$predict(transform(good, max_depth = NA_real_)), "missing")
  expect_error(learner$predict(transform(good, max_depth = 2.5)), "non-integer")
})

test_that("settings are validated when created, changed and used", {
  learner <- box(top_frac = 0.2, max_outlier_frac = 0, min_width = 0.05)
  expect_identical(learner$param_set$values,
    list(top_frac = 0.2, max_outlier_frac = 0, min_width = 0.05))
  for (bad in list(0, -0.1, 1.1, NA_real_, c(0.1, 0.2), "a", NULL)) {
    expect_error(box(top_frac = bad), "top_frac")
    expect_error(box(min_width = bad), "min_width")
  }
  for (bad in list(-0.1, 0.51, NA_real_, NULL)) {
    expect_error(box(max_outlier_frac = bad), "max_outlier_frac")
  }
  expect_error(learner$param_set$values$top_frac <- 2, "top_frac")
  expect_error(learner$param_set$values$lambda <- 2, "lambda")
  expect_identical(learner$param_set$values$top_frac, 0.2)

  learner$param_set$values$max_outlier_frac <- 0.3
  task <- svm_task()
  expect_equal(learner$train(task)$bounds,
    box(top_frac = 0.2, max_outlier_frac = 0.3, min_width = 0.05)$train(task)$bounds)
  learner$param_set$values$top_frac <- NULL
  expect_error(learner$train(task), "Missing setting.*'top_frac'")
  expect_error(learner$param_set <- paradox::ps(), "cannot|read-only")
})

test_that("the constructor explains the range and meaning of a setting", {
  expect_error(box(top_frac = 10), "`top_frac` must be a single number between 1e-06 and 1.*best")
  expect_error(box(max_outlier_frac = 0.6), "`max_outlier_frac` .* between 0 and 0.5.*leave out")
  expect_error(box(min_width = 1e-5), "`min_width` .* between 1e-04 and 1.*smallest width")
})

test_that("an untrained learner and wrong tasks give clear errors", {
  learner <- box()
  expect_false(learner$is_trained)
  expect_error(learner$bounds, "not trained.*train\\(task\\)")
  expect_error(learner$volume, "not trained")
  expect_error(learner$outliers, "not trained")
  expect_error(learner$predict(svm_runs), "not trained")
  expect_error(learner$train(svm_runs), "must be a TaskSubspace, not data.table.*as_task_subspace")
  expect_error(learner$train(NULL), "must be a TaskSubspace")
  expect_false(learner$is_trained)
})

test_that("training again replaces the model, and a failure keeps the old one", {
  learner <- box()$train(benchmark_task())
  task <- svm_task()
  learner$train(task)
  expect_equal(learner$bounds, box()$train(task)$bounds)
  expect_named(learner$outliers, c(names(svm_runs), ".row", ".weight"))
  before <- learner$bounds
  expect_error(learner$train("no task"))
  expect_equal(learner$bounds, before)
})

test_that("results are read-only", {
  learner <- box()$train(svm_task())
  expect_error(learner$bounds <- 1, "read-only")
  expect_error(learner$volume <- 1, "read-only")
  expect_error(learner$outliers <- 1, "read-only")
  expect_error(learner$is_trained <- FALSE, "read-only")
  # changing the returned table by reference leaves the learner alone
  cost <- learner$outliers$cost + 0
  table <- learner$outliers
  data.table::set(table, j = "cost", value = 0)
  expect_identical(learner$outliers$cost, cost)
})

test_that("a deep clone is independent", {
  learner <- box()$train(svm_task())
  copy <- learner$clone(deep = TRUE)
  copy$param_set$values$top_frac <- 0.5
  expect_identical(learner$param_set$values$top_frac, 0.1)
  before <- learner$bounds
  copy$train(svm_task())
  expect_identical(learner$bounds, before)
  expect_gt(copy$volume, learner$volume)
})

test_that("print() shows settings and result", {
  learner <- box(top_frac = 0.05)
  expect_output(print(learner), "<LearnerSubspaceBox>.*top_frac = 0.05.*Not trained")
  learner$train(benchmark_task())
  text <- paste(capture.output(print(learner)), collapse = "\n")
  expect_no_match(text, "changed since training")
  expect_output(print(learner), "outliers, 9.*% of the weight\\).*Adam [0-9.]+%, RMSprop [0-9.]+%.*learning_rate")
  expect_output(expect_identical(print(learner), learner))
  learner$param_set$values$top_frac <- 0.1
  expect_output(print(learner), "changed since training")
})

test_that("the base class cannot be used directly and is shared by the learners", {
  expect_error(LearnerSubspace$new(), "LearnerSubspaceBox")
  Fixed <- R6::R6Class("Fixed", inherit = LearnerSubspace,
    public = list(initialize = function(size = 0.5) {
      extra <- paradox::ps(size = paradox::p_dbl(0, 1, tags = "required"))
      super$initialize(c(common_settings(), extra),
        list(top_frac = 0.1, max_outlier_frac = 0.5, min_width = 0.01, size = size))
    }),
    private = list(.fit = function(u, weight, spec, settings) {
      region_box(rep(0.5 - settings$size / 2, 2), rep(0.5 + settings$size / 2, 2), spec$ids)
    })
  )
  learner <- Fixed$new(size = 1)$train(svm_task())
  expect_equal(learner$volume, 1)
  expect_identical(learner_model(learner)$spec$ids, c("cost", "gamma"))
  # a region that misses more than allowed is not accepted
  learner$param_set$values$size <- 0.01
  expect_error(learner$train(svm_task()), "max_outlier_frac")
  expect_equal(learner$volume, 1)
})

test_that("a narrow box at the edge of the search space stays inside it", {
  space <- paradox::ps(x = paradox::p_dbl(0, 1), y = paradox::p_dbl(0, 1))
  data <- data.frame(x = 0, y = 1, score = 1:20)
  learner <- LearnerSubspaceBox$new(top_frac = 1, max_outlier_frac = 0, min_width = 0.1)
  learner$train(as_task_subspace(data, "score", "maximize", space))
  expect_equal(learner$bounds$lower, c(0, 0.9))
  expect_equal(learner$bounds$upper, c(0.1, 1))
  expect_equal(learner$volume, 0.01)
  expect_true(all(learner$predict(data)$inside))
})
