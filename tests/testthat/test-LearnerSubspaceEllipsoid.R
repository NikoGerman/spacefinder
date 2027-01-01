ellipsoid <- function(...) LearnerSubspaceEllipsoid$new(...)

region_of <- function(learner, level = 1) learner_model(learner)$regions[[level]]

unit_space <- function(...) {
  do.call(paradox::ps, lapply(c(...), function(i) paradox::p_dbl(0, 1)))
}

test_that("semi-axes 3 and 1 are recovered through the learner", {
  angle <- 2 * pi * (1:40) / 40
  turn <- 0.4
  x <- 3 * cos(angle)
  y <- sin(angle)
  data <- data.frame(a = x * cos(turn) - y * sin(turn), b = x * sin(turn) + y * cos(turn))
  # both ranges are 10 wide, so 1 becomes 0.1
  space <- paradox::ps(a = paradox::p_dbl(-5, 5), b = paradox::p_dbl(-6, 4))
  learner <- ellipsoid(max_outlier_frac = 0)$train(plain_task(data, space))
  axes <- region_axes(region_of(learner))
  expect_equal(axes$length, c(0.3, 0.1), tolerance = 1e-5)
  expect_equal(abs(axes$directions[, 1]), c(a = cos(turn), b = sin(turn)), tolerance = 1e-5)
  expect_equal(learner$volume, pi * 0.3 * 0.1, tolerance = 1e-5)
  extent <- sqrt((3 * cos(turn))^2 + sin(turn)^2)
  expect_equal(unlist(learner$bounds[1, 2:3]), c(lower = -extent, upper = extent),
    tolerance = 1e-5)
})

test_that("the known ellipse of SGD is recovered when outliers are discarded", {
  sgd <- benchmark_task(benchmark_data[benchmark_data$optimizer == "SGD", ], by = NULL)
  # the truth: semi-axes 0.42 and 0.12 at 45 degrees around (0.5, 0.5)
  learner <- ellipsoid(max_outlier_frac = 0.05)$train(sgd)
  axes <- region_axes(region_of(learner))
  expect_equal(axes$length, c(0.42, 0.12), tolerance = 0.06)
  expect_equal(unname(axes$directions[1, 1] / axes$directions[2, 1]), 1, tolerance = 0.05)
  expect_equal(unname(region_of(learner)$centre), c(0.5, 0.5), tolerance = 0.03)
  # both misleading runs among the top configurations are left out
  expect_false(any(sgd$top(0.1)$good == FALSE & learner$predict(sgd$top(0.1))$inside))
  # without outliers it is several times too large, and a box is much larger
  expect_gt(ellipsoid(max_outlier_frac = 0)$train(sgd)$volume, 2.5 * learner$volume)
  box <- LearnerSubspaceBox$new(max_outlier_frac = 0.05)$train(sgd)
  expect_gt(box$volume, 2 * learner$volume)
})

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
  seconds <- ellipsoid(top_frac = 1)$train(make(1))
  for (factor in c(1000, 1 / 3600)) {
    other <- ellipsoid(top_frac = 1)$train(make(factor))
    expect_identical(other$outliers$.row, seconds$outliers$.row)
    expect_equal(other$volume, seconds$volume)
    expect_equal(other$bounds$lower, seconds$bounds$lower * factor)
    expect_equal(other$bounds$upper, seconds$bounds$upper * factor)
  }
})

test_that("minimising 1 - auc and the order of the input do not matter", {
  learner <- ellipsoid()$train(benchmark_task())
  data <- data.table::copy(benchmark_data)
  data$error <- 1 - data$auc
  data <- data[withr::with_seed(2, sample(nrow(data))), ]
  other <- ellipsoid()$train(as_task_subspace(data, target = "error", direction = "minimize",
    param_set = space()$subset(c("max_depth", "learning_rate")), task_col = "task",
    by = "optimizer"))
  expect_equal(other$volume, learner$volume, tolerance = 1e-4)
  expect_equal(other$bounds[c(2, 1, 4, 3, 6, 5), ], learner$bounds, tolerance = 1e-5)
})

test_that("every top configuration is inside or an outlier", {
  data <- data.table::copy(benchmark_data)
  data$id <- seq_len(nrow(data))
  task <- benchmark_task(data)
  volume <- NULL
  for (frac in c(0, 0.1, 0.5)) {
    learner <- ellipsoid(max_outlier_frac = frac)$train(task)
    top <- task$top(0.1)
    outliers <- learner$outliers
    expect_identical(outliers$id, top$id[!learner$predict(top)$inside])
    expect_true(all(tapply(outliers$.weight, outliers$optimizer, sum) <= frac + 1e-8))
    if (frac == 0) expect_identical(nrow(outliers), 0L)
    expect_true(is.null(volume) || all(learner$volume < volume))
    volume <- learner$volume
  }
})

test_that("each level gets its own region", {
  learner <- ellipsoid()$train(benchmark_task())
  expect_named(learner$volume, c("Adam", "RMSprop", "SGD"))
  part <- benchmark_data[benchmark_data$optimizer == "SGD", ]
  alone <- ellipsoid()$train(benchmark_task(part, by = NULL))
  expect_equal(region_of(alone), region_of(learner, "SGD"))
  expect_equal(alone$predict(part), learner$predict(part))
})

test_that("real tuning runs work from data to prediction", {
  task <- svm_task()
  learner <- ellipsoid(max_outlier_frac = 0.2)$train(task)
  prediction <- learner$predict(svm_runs)
  # the margin, computed by hand
  region <- region_of(learner)
  u <- (log2(as.matrix(svm_runs[, c("cost", "gamma")])) + 10) / 20
  offset <- sweep(u, 2, region$centre)
  expect_equal(prediction$margin, 1 - sqrt(rowSums((offset %*% crossprod(region$A)) * offset)))
  # the runs are spread evenly, so the share inside is about the volume
  expect_equal(mean(prediction$inside), learner$volume, tolerance = 0.05)
  expect_lt(learner$volume, 0.5 * ellipsoid(max_outlier_frac = 0)$train(task)$volume)
  # the bounds touch the ellipsoid, but their corner is outside
  corner <- as.list(learner$bounds$upper)
  names(corner) <- learner$bounds$parameter
  expect_false(learner$predict(as.data.frame(corner))$inside)
})

test_that("with one hyperparameter the result is the same interval as for a box", {
  data <- svm_runs[, c("task", "cost", "auc")]
  task <- as_task_subspace(data, target = "auc", direction = "maximize", task_col = "task",
    param_set = paradox::ps(cost = paradox::p_dbl(2^-10, 2^10, logscale = TRUE)))
  for (frac in c(0, 0.15)) {
    box <- LearnerSubspaceBox$new(max_outlier_frac = frac)$train(task)
    learner <- ellipsoid(max_outlier_frac = frac)$train(task)
    expect_equal(learner$bounds, box$bounds, tolerance = 1e-5)
    expect_equal(learner$volume, box$volume, tolerance = 1e-5)
    expect_identical(learner$outliers$.row, box$outliers$.row)
  }
})

test_that("a constant column gets the minimum width, also at a bound", {
  data <- data.frame(x = seq(0.2, 0.8, length.out = 20), constant = 0.5, edge = 0)
  learner <- ellipsoid(max_outlier_frac = 0, min_width = 0.1)
  learner$train(plain_task(data, unit_space(x = 1, constant = 2, edge = 3)))
  expect_equal(region_axes(region_of(learner))$length, c(0.3, 0.05, 0.05), tolerance = 1e-5)
  expect_equal(learner$bounds$lower, c(0.2, 0.45, 0), tolerance = 1e-5)
  expect_equal(learner$bounds$upper, c(0.8, 0.55, 0.05), tolerance = 1e-5)
  # half of it lies outside the search space
  expect_equal(learner$volume, 4 / 3 * pi * 0.3 * 0.05^2 / 2, tolerance = 0.01)
  expect_true(all(learner$predict(data)$inside))
  beyond <- learner$predict(data.frame(x = 0.5, constant = 0.5, edge = c(0.01, -0.01)))
  expect_identical(beyond$inside, c(TRUE, FALSE))
})

test_that("very few points work", {
  data <- data.frame(kind = c("one", "two", "two", rep("line", 3)),
    x = c(0.4, 0.2, 0.6, 0.1, 0.2, 0.3), y = c(0.4, 0.3, 0.6, 0.2, 0.4, 0.6), score = 1)
  task <- as_task_subspace(data, target = "score", direction = "maximize", by = "kind",
    param_set = unit_space(x = 1, y = 2))
  learner <- ellipsoid(max_outlier_frac = 0, min_width = 0.02)$train(task)
  axes <- lapply(c(line = "line", one = "one", two = "two"), function(level) {
    region_axes(region_of(learner, level))$length
  })
  expect_equal(axes, list(line = c(sqrt(0.2) / 2, 0.01), one = c(0.01, 0.01), two = c(0.25, 0.01)),
    tolerance = 1e-5)
  expect_true(all(learner$predict(data)$inside))
  expect_equal(learner$predict(data[1, ])$margin, 1, tolerance = 1e-4)
})

test_that("integers work, also when all parameters are integers", {
  space <- paradox::ps(a = paradox::p_int(1, 10), b = paradox::p_int(0, 1000, logscale = TRUE))
  data <- expand.grid(a = 4:6, b = c(0L, 3L, 20L))
  learner <- ellipsoid(max_outlier_frac = 0)$train(plain_task(data, space))
  expect_true(all(learner$predict(data)$inside))
  bounds <- learner$bounds
  expect_equal(bounds$lower %% 1, c(0, 0))
  expect_equal(bounds$upper %% 1, c(0, 0))
  expect_true(all(bounds$lower <= c(4, 0) & bounds$upper >= c(6, 20)))
  expect_false(learner$predict(data.frame(a = 1, b = 0))$inside)

  # outliers among repeated integers
  space <- paradox::ps(a = paradox::p_int(1, 10), b = paradox::p_int(1, 10))
  data <- data.frame(a = c(rep(4:6, 6), 10, 10), b = c(rep(2:4, each = 6), 9, 9))
  learner <- ellipsoid(top_frac = 1)$train(plain_task(data, space))
  expect_identical(learner$outliers$.row, 19:20)
})

test_that("the part of an ellipsoid outside the search space is not used", {
  # a circle around the corner points of the cube
  data <- data.frame(x = c(0, 0, 1, 1), y = c(0, 1, 0, 1))
  learner <- ellipsoid(max_outlier_frac = 0)$train(plain_task(data, unit_space(x = 1, y = 2)))
  expect_equal(region_axes(region_of(learner))$length, sqrt(c(0.5, 0.5)), tolerance = 1e-5)
  expect_equal(learner$volume, 1, tolerance = 1e-3)
  expect_equal(learner$bounds$upper, c(1, 1))
  out <- learner$predict(data.frame(x = c(1, 1.1), y = 0.5))
  expect_identical(out$inside, c(TRUE, FALSE))
})

test_that("many hyperparameters and few configurations work", {
  data <- withr::with_seed(8, as.data.frame(matrix(runif(8 * 6), 6)))
  task <- plain_task(data, do.call(unit_space, as.list(setNames(1:8, names(data)))))
  for (frac in c(0, 0.2)) {
    learner <- ellipsoid(max_outlier_frac = frac)$train(task)
    # six points span five directions, and the other three have the minimum width
    expect_equal(tail(region_axes(region_of(learner))$length, 3), rep(0.005, 3),
      tolerance = 1e-5)
    expect_identical(sum(!learner$predict(data)$inside), if (frac == 0) 0L else 1L)
  }
})

test_that("settings are validated and explained", {
  learner <- ellipsoid()
  expect_identical(learner$param_set$values,
    list(top_frac = 0.1, max_outlier_frac = 0.1, min_width = 0.01, density = "uniform",
      solver = "auto"))
  expect_error(ellipsoid(top_frac = 10), "`top_frac` must be .* between 1e-06 and 1")
  expect_error(ellipsoid(max_outlier_frac = 0.6), "`max_outlier_frac` .* between 0 and 0.5")
  expect_error(ellipsoid(min_width = 0), "`min_width` .* between 1e-04 and 1")
  expect_error(ellipsoid(lambda = 1), "unused argument")
  expect_error(learner$param_set$values$lambda <- 1, "lambda")
  expect_error(learner$bounds, "not trained")
  expect_error(learner$train(svm_runs), "must be a TaskSubspace")
})

test_that("print() says that the bounds are only the box around the ellipsoid", {
  task <- svm_task()
  learner <- ellipsoid(max_outlier_frac = 0)$train(task)
  expect_output(print(learner), "<LearnerSubspaceEllipsoid>.*not every combination.*gamma")
  box <- LearnerSubspaceBox$new(max_outlier_frac = 0)$train(task)
  expect_no_match(capture.output(print(box)), "not every combination")
})
