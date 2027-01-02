x_space <- function() paradox::ps(x = paradox::p_dbl(0, 1))

# one hyperparameter on a grid, the performance falls with the distance to the optimum
peaks <- function(optima, n = 41) {
  do.call(rbind, lapply(seq_along(optima), function(i) {
    x <- seq(0, 1, length.out = n)
    data.frame(task = sprintf("t%02d", i), x = x, y = 1 - abs(x - optima[i]))
  }))
}

peak_task <- function(optima, data = peaks(optima), direction = "maximize", ...) {
  as_task_subspace(data, target = "y", direction = direction, param_set = x_space(),
    task_col = "task", ...)
}

box <- function(...) LearnerSubspaceBox$new(...)

test_that("the expected best matches a hand calculation and a simulation", {
  # two draws from 1, 2: the best is 1 with probability 1/4
  expect_equal(expected_best(c(2, 1), 1:2), c(1.5, 1.75))
  y <- c(0.1, 0.5, 0.2, 0.9, 0.4)
  draws <- withr::with_seed(1, matrix(sample(y, 6e4, replace = TRUE), ncol = 3))
  expect_equal(expected_best(y, 3), mean(pmax(draws[, 1], draws[, 2], draws[, 3])),
    tolerance = 0.01)
  # max 0.9, median 0.4
  expect_equal(normalised_regret(y, y, 1), (0.9 - mean(y)) / 0.5)
  expect_identical(normalised_regret(0.9, y, 3), 0)
  expect_identical(normalised_regret(numeric(0), y, 1:2), c(NA_real_, NA_real_))
  expect_identical(normalised_regret(1, c(1, 1, 1), 1), NA_real_)
})

test_that("regret does not depend on units or direction", {
  data <- peaks(c(0.2, 0.3, 0.4))
  res <- resample_subspace(peak_task(data = data), box(), n_evals = c(3, 1, 3))
  expect_identical(res$results$n_evals, rep(c(1L, 3L), 3))
  scaled <- data
  scaled$y <- 1000 * data$y + 7
  flipped <- data
  flipped$y <- 1 - data$y
  for (other in list(
    resample_subspace(peak_task(data = scaled), box(), n_evals = c(1, 3)),
    resample_subspace(peak_task(data = flipped, direction = "minimize"), box(), n_evals = c(1, 3))
  )) {
    expect_equal(other$results, res$results)
  }
})

test_that("coverage and volume belong to a region learned without the held-out task", {
  data <- peaks(c(0.2, 0.3, 0.6))
  task <- peak_task(data = data)
  res <- resample_subspace(task, box())
  held <- data[data$task == "t03", ]
  learner <- box()$train(peak_task(data = data[data$task != "t03", ]))
  inside <- learner$predict(held)$inside
  top <- held$y >= sort(held$y, decreasing = TRUE)[5]
  row <- res$results[res$results$task == "t03", ]
  expect_equal(row$volume, unname(learner$volume))
  expect_equal(row$coverage, mean(inside[top]))
  expect_identical(row$n_inside, sum(inside))
  expect_identical(row$n_runs, 41L)
  expect_equal(row$regret, normalised_regret(held$y[inside], held$y, 5))
  expect_equal(row$gain, row$regret_full - row$regret)

  # other values for the held-out task leave its region unchanged
  changed <- data
  changed$y[changed$task == "t03"] <- changed$x[changed$task == "t03"]^2
  other <- resample_subspace(peak_task(data = changed), box())$results
  expect_identical(other$volume[3], row$volume)
  expect_identical(other$n_inside[3], row$n_inside)
})

test_that("no task of a held-out group is used for its region", {
  data <- peaks(c(0.1, 0.3, 0.5, 0.7, 0.9, 0.2))
  grouped <- function(data) {
    withr::with_seed(1, resample_subspace(peak_task(data = data), box(), folds = 2))
  }
  res <- grouped(data)
  for (group in 1:2) {
    held <- names(res$folds)[res$folds == group]
    changed <- data
    rows <- changed$task %in% held
    changed$y[rows] <- changed$x[rows]^2
    own <- res$results$task %in% held
    expect_identical(grouped(changed)$results$volume[own], res$results$volume[own])
    learner <- box()$train(peak_task(data = data[!rows, ]))
    expect_equal(res$results$volume[own], rep(unname(learner$volume), 3))
  }
})

test_that("known cases give no gain, a gain or a loss", {
  # every run counts as good, so the region is the whole search space
  full <- resample_subspace(peak_task(c(0.2, 0.5, 0.8)), box(top_frac = 1, max_outlier_frac = 0))
  expect_identical(full$results$gain, c(0, 0, 0))
  expect_identical(full$results$coverage, c(1, 1, 1))
  same <- resample_subspace(peak_task(rep(0.3, 3)), box())$results
  expect_true(all(same$gain > 0.2 & same$regret < 0.05))
  shifted <- resample_subspace(peak_task(c(0.2, 0.2, 0.2, 0.9)), box(max_outlier_frac = 0))
  expect_lt(shifted$results$gain[4], 0)
})

test_that("tasks without an estimate are handled as documented", {
  data <- peaks(c(0.2, 0.2, 0.2))
  # no run of the last task can be in the region
  data <- data[data$task != "t03" | data$x > 0.8, ]
  flat <- data.frame(task = "t04", x = c(0.1, 0.2), y = 1)
  res <- resample_subspace(peak_task(data = rbind(data, flat)), box(max_outlier_frac = 0.4))
  rows <- res$results
  expect_identical(rows$n_inside[3], 0L)
  expect_true(is.na(rows$regret[3]) && is.na(rows$gain[3]) && !is.na(rows$regret_full[3]))
  expect_true(all(is.na(unlist(rows[4, c("regret", "regret_full", "gain")]))))
  sum <- summary(res)
  expect_identical(sum$n_tasks, 4L)
  expect_identical(sum$n_compared, 3L)
  expect_identical(sum$n_no_estimate, 2L)
  expect_output(print(res), "without 1 on which tuning hardly matters")
  # task 3 counts with no gain, task 4 not at all
  regret <- c(rows$regret[1:2], rows$regret_full[3])
  expect_equal(sum$mean_regret, mean(regret))
  expect_equal(sum$median_regret, median(regret))
  expect_equal(sum$share_gain, mean(c(rows$gain[1:2], 0) > 0))
  expect_true(is.na(sum$gain_lower))
})

test_that("the interval for the median agrees with the sign test", {
  x <- withr::with_seed(2, rnorm(20))
  for (n in c(1, 5, 6, 9, 20)) {
    # largest rank r with P(Bin(n, 1/2) < r) <= 0.025
    r <- sum(pbinom(seq_len(n) - 1, n, 0.5) <= 0.025)
    expected <- if (r == 0) c(NA_real_, NA_real_) else sort(x[1:n])[c(r, n + 1 - r)]
    expect_identical(median_interval(x[1:n]), expected)
  }
  expect_identical(median_interval(1:6), c(1L, 6L))
})

test_that("folds are reproducible and every task is left out once", {
  task <- peak_task(c(0.1, 0.2, 0.3, 0.4, 0.5))
  a <- withr::with_seed(3, resample_subspace(task, box(), folds = 2))
  b <- withr::with_seed(3, resample_subspace(task, box(), folds = 2))
  expect_identical(a$results, b$results)
  expect_identical(names(a$folds), task$task_names)
  expect_identical(sort(unname(a$folds)), c(1L, 1L, 1L, 2L, 2L))
  expect_identical(a$results$task, task$task_names)
  # tasks of one group share the region
  expect_identical(lengths(lapply(split(a$results$volume, a$folds), unique), FALSE), c(1L, 1L))
  expect_output(print(a), "left out in 2 groups")
})

test_that("each value of `by` is evaluated, also one that training did not have", {
  data <- peaks(c(0.2, 0.3, 0.4))
  data$kind <- "a"
  extra <- data[data$task == "t01", ]
  extra$kind <- "b"
  task <- peak_task(data = rbind(data, extra), by = "kind")
  res <- resample_subspace(task, box())
  rows <- res$results
  expect_identical(rows$level, c("a", "b", "a", "a"))
  expect_true(all(is.na(unlist(rows[2, c("regret", "gain", "coverage", "volume", "n_inside")]))))
  expect_false(is.na(rows$regret_full[2]))
  sum <- summary(res)
  expect_identical(sum$level, c("a", "b"))
  expect_identical(sum$n_tasks, c(3L, 1L))
  expect_identical(sum$median_gain[2], 0)
  # each task counts once
  tuned <- tune_subspace(task, box())
  first <- mean(c(rows$regret[1], rows$regret_full[2]))
  expect_equal(tuned$results$mean_regret, mean(c(first, rows$regret[3:4])))
})

test_that("the learner is not changed", {
  task <- peak_task(c(0.2, 0.3, 0.4))
  learner <- box(top_frac = 0.2)$train(task)
  bounds <- learner$bounds
  res <- resample_subspace(task, learner)
  expect_identical(learner$bounds, bounds)
  expect_false(res$learner$is_trained)
  expect_identical(res$learner$param_set$values, learner$param_set$values)
  tuned <- tune_subspace(task, learner, top_frac = 0.5)
  expect_identical(learner$param_set$values$top_frac, 0.2)
  expect_identical(learner$bounds, bounds)
  expect_identical(tuned$best$top_frac, 0.5)
})

test_that("tune_subspace picks the best combination and trains it on all tasks", {
  task <- peak_task(c(0.2, 0.25, 0.3, 0.35, 0.4, 0.45, 0.7))
  tuned <- tune_subspace(task, list(box(), wide = box(min_width = 0.5)),
    top_frac = c(0.1, 0.3), max_outlier_frac = c(0, 0.2), n_evals = 3)
  results <- tuned$results
  expect_identical(nrow(results), 8L)
  expect_setequal(results$learner, c("Box", "wide"))
  expect_false(is.unsorted(results$mean_regret))
  expect_identical(tuned$best, results[1, ])
  expect_identical(summary(tuned), results)
  best <- tuned$learner
  expect_identical(best$param_set$values$top_frac, tuned$best$top_frac)
  expect_identical(best$param_set$values$min_width, if (tuned$best$learner == "wide") 0.5 else 0.01)
  manual <- summary(resample_subspace(task, best, n_evals = 3))
  expect_equal(tuned$best$mean_regret, manual$mean_regret)
  expect_equal(tuned$best$median_gain, manual$median_gain)
  expect_equal(tuned$best$gain_lower, manual$gain_lower)
  expect_equal(tuned$best$volume, manual$volume)
  all_tasks <- best$clone(deep = TRUE)$train(task)
  expect_identical(best$bounds, all_tasks$bounds)
  expect_output(print(tuned), "median configuration")
})

test_that("ties go to the larger volume, then to the first", {
  # with one run per task and value, `min_width` decides the volume only
  data <- data.frame(task = rep(c("a", "b", "c"), each = 3), x = c(0, 0.5, 1), y = c(0, 1, 0))
  task <- peak_task(data = data)
  learners <- list(first = box(), wide = box(min_width = 0.2), again = box(min_width = 0.2))
  tuned <- tune_subspace(task, learners)
  expect_identical(tuned$results$mean_regret, c(0, 0, 0))
  expect_identical(tuned$results$learner, c("wide", "again", "first"))
  expect_identical(names(name_learners(list(box(), box()))), c("Box", "Box 1"))
})

test_that("wrong input gives a clear error", {
  task <- peak_task(c(0.2, 0.3, 0.4))
  expect_error(resample_subspace(peaks(0.2), box()), "TaskSubspace")
  expect_error(resample_subspace(peak_task(0.2), box()), "at least 2 past tasks")
  expect_error(resample_subspace(plain_task(data.frame(x = 0.5), x_space()), box()), "task_col")
  expect_error(resample_subspace(task, "box"), "learner of this package")
  expect_error(resample_subspace(task, box(), folds = 4), "number of tasks \\(3\\)")
  expect_error(resample_subspace(task, box(), folds = 1), "folds")
  expect_error(resample_subspace(task, box(), n_evals = 0), "n_evals")
  expect_error(tune_subspace(task, list()), "non-empty list")
  expect_error(tune_subspace(task, box(), top_frac = 2), "top_frac")
  expect_error(tune_subspace(task, box(), max_outlier_frac = 0.9), "max_outlier_frac")
  expect_error(tune_subspace(task, box(), n_evals = c(1, 2)), "n_evals")
  flat <- data.frame(task = c("a", "b"), x = 0.5, y = 1)
  expect_error(tune_subspace(peak_task(data = flat), box()), "at least half of the runs")
})

test_that("all shapes can be compared", {
  skip_on_cran()
  data <- peaks(c(0.2, 0.3, 0.4), n = 21)
  data$z <- data$x
  task <- as_task_subspace(data, target = "y", direction = "maximize", task_col = "task",
    param_set = paradox::ps(x = paradox::p_dbl(0, 1), z = paradox::p_dbl(0, 1)))
  shapes <- list(box(), LearnerSubspaceEllipsoid$new(), LearnerSubspaceParallelotope$new())
  tuned <- tune_subspace(task, shapes)
  expect_setequal(tuned$results$learner, c("Box", "Ellipsoid", "Parallelotope"))
  expect_true(all(tuned$results$median_gain > 0))
})

test_that("the output says if the winner brings no clear benefit", {
  skip_on_cran()
  # the results have nothing to do with x
  data <- peaks(rep(0.5, 12), n = 21)
  data$y <- withr::with_seed(3, runif(nrow(data)))
  tuned <- tune_subspace(peak_task(data = data), box(), max_outlier_frac = c(0, 0.2, 0.4))
  expect_lte(tuned$best$gain_lower, 0)
  expect_output(print(tuned), "no clear benefit")
  good <- tune_subspace(peak_task(rep(0.3, 8)), box())
  expect_gt(good$best$gain_lower, 0)
  expect_false(any(grepl("no clear benefit", capture.output(print(good)))))
  few <- tune_subspace(peak_task(rep(0.3, 3)), box())
  expect_output(print(few), "Too few tasks")
})

test_that("the value of `by` is in the column `level`, which is absent without `by`", {
  data <- peaks(c(0.2, 0.3, 0.4))
  data$n_tasks <- rep(c("a", "b"), length.out = nrow(data))
  res <- resample_subspace(peak_task(data = data, by = "n_tasks"), box())
  expect_identical(names(res$results)[1:3], c("task", "level", "n_evals"))
  expect_identical(names(summary(res))[1:2], c("level", "n_evals"))
  expect_identical(anyDuplicated(names(summary(res))), 0L)
  expect_identical(summary(res)$level, c("a", "b"))
  none <- resample_subspace(peak_task(data = data), box())
  expect_false("level" %in% c(names(none$results), names(summary(none))))
  tuned <- tune_subspace(peak_task(data = data, by = "n_tasks"), box())
  expect_false("level" %in% names(tuned$results))
})

test_that("tune_subspace has labels, shapes and records how it was run", {
  task <- peak_task(c(0.2, 0.25, 0.3, 0.35))
  learners <- list(narrow = box(), LearnerSubspaceEllipsoid$new(),
    tilted = LearnerSubspaceParallelotope$new())
  tuned <- withr::with_seed(1, tune_subspace(task, learners, folds = 2, n_evals = 3))
  results <- tuned$results
  expect_identical(names(results)[1:2], c("learner", "shape"))
  expect_true("mean_regret_full" %in% names(results))
  expect_false("regret_full" %in% names(results))
  expect_identical(
    results$shape[match(c("narrow", "Ellipsoid", "tilted"), results$learner)],
    c("box", "ellipsoid", "parallelotope")
  )
  expect_identical(coef(tuned$learner)$shape[1], tuned$best$shape)
  expect_identical(tuned$n_evals, 3L)
  expect_identical(names(tuned$folds), task$task_names)
  expect_null(tuned$kinds)
  expect_output(print(tuned), "n_evals = 3")
})
