test_that("benchmark_data has the documented columns and classes", {
  expect_s3_class(benchmark_data, c("data.table", "data.frame"), exact = TRUE)
  expect_identical(dim(benchmark_data), c(7500L, 5L))
  expect_identical(
    vapply(benchmark_data, class, character(1)),
    c(
      task = "character", learning_rate = "numeric", max_depth = "numeric",
      optimizer = "character", auc = "numeric"
    )
  )
  expect_false(anyNA(benchmark_data))
})

test_that("benchmark_data is balanced over tasks and optimizers", {
  expect_setequal(benchmark_data$task, paste0("task", 1:5))
  expect_setequal(benchmark_data$optimizer, c("SGD", "Adam", "RMSprop"))
  counts <- table(benchmark_data$task, benchmark_data$optimizer)
  expect_identical(dim(counts), c(5L, 3L))
  expect_true(all(counts == 500L))
})

test_that("benchmark_data values are in range", {
  expect_true(all(benchmark_data$auc >= 0.5 & benchmark_data$auc <= 1))
  expect_true(all(is.finite(benchmark_data$learning_rate)))
  expect_true(all(benchmark_data$learning_rate > 0))
  expect_true(all(benchmark_data$max_depth %in% 3:15))
})

test_that("each task and optimizer samples 10 consecutive depths", {
  groups <- split(
    benchmark_data$max_depth,
    paste(benchmark_data$task, benchmark_data$optimizer)
  )
  for (depth in groups) {
    expect_identical(sort(unique(depth)), min(depth) + 0:9)
  }
})

test_that("good configurations lie where the documentation says", {
  top <- function(task, optimizer) {
    runs <- as.data.frame(benchmark_data)
    runs <- runs[runs$task == task & runs$optimizer == optimizer, ]
    runs[order(-runs$auc)[1:25], ]
  }
  for (task in paste0("task", 1:5)) {
    adam <- top(task, "Adam")
    expect_equal(mean(log10(adam$learning_rate)), -2.5, tolerance = 0.05)
    expect_equal(mean(adam$max_depth), 9, tolerance = 0.05)
    expect_lt(diff(range(adam$max_depth)), 3)

    sgd <- top(task, "SGD")
    expect_gt(cor(log10(sgd$learning_rate), sgd$max_depth), 0.9)

    rmsprop <- top(task, "RMSprop")
    expect_gt(diff(range(rmsprop$max_depth)), 6)
  }
})

test_that("svm_runs matches its documentation", {
  expect_s3_class(svm_runs, c("data.table", "data.frame"), exact = TRUE)
  expect_identical(dim(svm_runs), c(5228L, 5L))
  expect_identical(names(svm_runs), c("task", "cost", "gamma", "auc", "run_id"))
  expect_false(anyNA(svm_runs))
  expect_identical(anyDuplicated(svm_runs$run_id), 0L)
  runs <- table(svm_runs$task)
  expect_length(runs, 28)
  expect_identical(range(runs), c(153L, 200L))
  expect_true(all(svm_runs$auc >= 0 & svm_runs$auc <= 1))
  expect_equal(mean(svm_runs$auc < 0.5), 0.13, tolerance = 0.05)
  expect_lt(max(svm_runs$auc[svm_runs$task == "madelon"]), 0.7)

  space <- paradox::ps(
    cost = paradox::p_dbl(2^-10, 2^10, logscale = TRUE),
    gamma = paradox::p_dbl(2^-10, 2^10, logscale = TRUE)
  )
  task <- as_task_subspace(svm_runs, "auc", "maximize", space, task_col = "task")
  expect_length(task$task_names, 28)
})
