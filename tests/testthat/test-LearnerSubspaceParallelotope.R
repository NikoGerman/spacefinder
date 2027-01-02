parallelotope <- function(...) LearnerSubspaceParallelotope$new(...)

region_of <- function(learner, level = 1) learner_model(learner)$regions[[level]]

unit_space <- function(...) {
  do.call(paradox::ps, lapply(c(...), function(i) paradox::p_dbl(0, 1)))
}

test_that("a tilted rectangle is recovered through the learner", {
  corners <- expand.grid(x = c(-3, 3), y = c(-1, 1))
  turn <- 0.4
  data <- data.frame(
    a = corners$x * cos(turn) - corners$y * sin(turn),
    b = corners$x * sin(turn) + corners$y * cos(turn)
  )
  # both ranges are 10 wide, so 1 becomes 0.1
  space <- paradox::ps(a = paradox::p_dbl(-5, 5), b = paradox::p_dbl(-6, 4))
  learner <- parallelotope(max_outlier_frac = 0)$train(plain_task(data, space))
  expect_equal(learner$volume, 0.6 * 0.2, tolerance = 1e-4)
  extent <- 3 * cos(turn) + sin(turn)
  expect_equal(unlist(learner$bounds[1, 2:3]), c(lower = -extent, upper = extent),
    tolerance = 1e-4)
  # corners lie on the boundary, and the middle of the long sides too
  expect_equal(learner$predict(data)$margin, rep(0, 4), tolerance = 1e-4)
  side <- data.frame(a = -sin(turn), b = cos(turn))
  expect_equal(learner$predict(side)$margin, 0, tolerance = 1e-4)
})

test_that("the ridge of SGD is recovered when outliers are discarded", {
  sgd <- benchmark_task(benchmark_data[benchmark_data$optimizer == "SGD", ], by = NULL)
  # the truth is an ellipse at 45 degrees around (0.5, 0.5) with an area of 0.158
  learner <- parallelotope(max_outlier_frac = 0.05)$train(sgd)
  top <- sgd$top(0.1)
  expect_false(any(!top$good & learner$predict(top)$inside))
  expect_equal(unname(region_of(learner)$centre), c(0.5, 0.5), tolerance = 0.05)
  expect_gt(learner$volume, 0.13)
  expect_lt(learner$volume, 0.18)
  box <- LearnerSubspaceBox$new(max_outlier_frac = 0.05)$train(sgd)
  expect_gt(box$volume, 2 * learner$volume)
  # deep trees with a high learning rate or shallow ones with a low rate only
  corner <- data.frame(learning_rate = c(0.05, 0.05, 3e-4), max_depth = c(15, 5, 6))
  expect_identical(learner$predict(corner)$inside, c(TRUE, FALSE, TRUE))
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
  seconds <- parallelotope(top_frac = 1)$train(make(1))
  hours <- parallelotope(top_frac = 1)$train(make(1 / 3600))
  expect_identical(hours$outliers$.row, seconds$outliers$.row)
  expect_equal(hours$volume, seconds$volume, tolerance = 1e-5)
  expect_equal(hours$bounds$lower, seconds$bounds$lower / 3600, tolerance = 1e-5)
  expect_equal(hours$bounds$upper, seconds$bounds$upper / 3600, tolerance = 1e-5)
})

test_that("minimising 1 - auc and the order of the input do not matter", {
  data <- data.table::copy(benchmark_data[benchmark_data$optimizer == "SGD", ])
  learner <- parallelotope(top_frac = 0.03)$train(benchmark_task(data))
  data$error <- 1 - data$auc
  data <- data[withr::with_seed(2, sample(nrow(data))), ]
  other <- parallelotope(top_frac = 0.03)$train(as_task_subspace(data, target = "error",
    direction = "minimize", param_set = space()$subset(c("max_depth", "learning_rate")),
    task_col = "task", by = "optimizer"))
  expect_equal(other$volume, learner$volume, tolerance = 1e-3)
  expect_equal(other$bounds[2:1, ], learner$bounds, tolerance = 1e-4)
})

test_that("every top configuration is inside or an outlier, in each level", {
  data <- data.table::copy(benchmark_data[benchmark_data$optimizer != "Adam", ])
  data$id <- seq_len(nrow(data))
  task <- benchmark_task(data)
  volume <- NULL
  for (frac in c(0, 0.2)) {
    learner <- parallelotope(top_frac = 0.03, max_outlier_frac = frac)$train(task)
    top <- task$top(0.03)
    outliers <- learner$outliers
    expect_identical(outliers$id, top$id[!learner$predict(top)$inside])
    expect_true(all(tapply(outliers$.weight, outliers$optimizer, sum) <= frac + 1e-8))
    if (frac == 0) expect_identical(nrow(outliers), 0L)
    expect_named(learner$volume, c("RMSprop", "SGD"))
    expect_true(is.null(volume) || all(learner$volume < volume))
    volume <- learner$volume
  }
})

test_that("real tuning runs work from data to prediction", {
  task <- svm_task()
  learner <- parallelotope(max_outlier_frac = 0.2)$train(task)
  prediction <- learner$predict(svm_runs)
  # the margin, computed by hand
  region <- region_of(learner)
  u <- (log2(as.matrix(svm_runs[, c("cost", "gamma")])) + 10) / 20
  z <- sweep(u, 2, region$centre) %*% t(region$A)
  expect_equal(prediction$margin, 1 - pmax(abs(z[, 1]), abs(z[, 2])))
  # the runs are spread evenly, so the share inside is about the volume
  expect_equal(mean(prediction$inside), learner$volume, tolerance = 0.05)
  expect_lt(learner$volume, 0.5 * parallelotope(max_outlier_frac = 0)$train(task)$volume)
})

test_that("with one hyperparameter the result is the same interval as for a box", {
  data <- svm_runs[, c("task", "cost", "auc")]
  task <- as_task_subspace(data, target = "auc", direction = "maximize", task_col = "task",
    param_set = paradox::ps(cost = paradox::p_dbl(2^-10, 2^10, logscale = TRUE)))
  for (frac in c(0, 0.15)) {
    box <- LearnerSubspaceBox$new(max_outlier_frac = frac)$train(task)
    learner <- parallelotope(max_outlier_frac = frac)$train(task)
    expect_equal(learner$bounds, box$bounds, tolerance = 1e-5)
    expect_equal(learner$volume, box$volume, tolerance = 1e-5)
    expect_identical(learner$outliers$.row, box$outliers$.row)
  }
})

test_that("a constant column gets the minimum width, also at a bound", {
  data <- data.frame(x = seq(0.2, 0.8, length.out = 20), constant = 0.5, edge = 0)
  learner <- parallelotope(max_outlier_frac = 0, min_width = 0.1)
  learner$train(plain_task(data, unit_space(x = 1, constant = 2, edge = 3)))
  expect_equal(learner$bounds$lower, c(0.2, 0.45, 0), tolerance = 1e-5)
  expect_equal(learner$bounds$upper, c(0.8, 0.55, 0.05), tolerance = 1e-5)
  # half of it lies outside the search space
  expect_equal(learner$volume, 0.6 * 0.1 * 0.1 / 2, tolerance = 0.01)
  expect_true(all(learner$predict(data)$inside))
  beyond <- learner$predict(data.frame(x = 0.5, constant = 0.5, edge = c(0.01, -0.01)))
  expect_identical(beyond$inside, c(TRUE, FALSE))
})

test_that("very few points and many hyperparameters work", {
  skip_on_cran()
  one <- parallelotope(min_width = 0.02)
  one$train(plain_task(data.frame(x = 0.4, y = 0.7), unit_space(x = 1, y = 2)))
  expect_equal(one$volume, 0.02^2, tolerance = 1e-5)
  expect_equal(one$predict(data.frame(x = 0.4, y = 0.7))$margin, 1, tolerance = 1e-5)

  data <- withr::with_seed(8, as.data.frame(matrix(runif(6 * 5), 5)))
  task <- plain_task(data, do.call(unit_space, as.list(setNames(1:6, names(data)))))
  for (frac in c(0, 0.2)) {
    learner <- parallelotope(max_outlier_frac = frac, top_frac = 1)$train(task)
    expect_identical(sum(!learner$predict(data)$inside), if (frac == 0) 0L else 1L)
  }
})

test_that("integers work, also when all parameters are integers", {
  space <- paradox::ps(a = paradox::p_int(1, 10), b = paradox::p_int(0, 1000, logscale = TRUE))
  data <- expand.grid(a = 4:6, b = c(0L, 3L, 20L))
  learner <- parallelotope(max_outlier_frac = 0)$train(plain_task(data, space))
  expect_true(all(learner$predict(data)$inside))
  bounds <- learner$bounds
  expect_equal(c(bounds$lower, bounds$upper) %% 1, numeric(4))
  expect_true(all(bounds$lower <= c(4, 0) & bounds$upper >= c(6, 20)))
  expect_false(learner$predict(data.frame(a = 1, b = 0))$inside)

  # outliers among repeated integers
  space <- paradox::ps(a = paradox::p_int(1, 10), b = paradox::p_int(1, 10))
  data <- data.frame(a = c(rep(4:6, 6), 10, 10), b = c(rep(2:4, each = 6), 9, 9))
  learner <- parallelotope(top_frac = 1)$train(plain_task(data, space))
  expect_identical(learner$outliers$.row, 19:20)
})

test_that("settings are validated and the print output is complete", {
  learner <- parallelotope(max_outlier_frac = 0)
  expect_identical(learner$param_set$values,
    list(top_frac = 0.1, max_outlier_frac = 0, min_width = 0.01, density = "uniform",
      solver = "auto"))
  expect_error(parallelotope(max_outlier_frac = 0.6), "`max_outlier_frac` .* between 0 and 0.5")
  expect_error(parallelotope(lambda = 1), "unused argument")
  expect_error(learner$bounds, "not trained")
  learner$train(svm_task())
  expect_output(print(learner), "<LearnerSubspaceParallelotope>.*not every combination.*gamma")
})
