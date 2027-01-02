test_that("benchmark_data has the documented form", {
  expect_s3_class(benchmark_data, c("data.table", "data.frame"), exact = TRUE)
  expect_identical(dim(benchmark_data), c(4200L, 6L))
  expect_identical(
    vapply(benchmark_data, class, character(1)),
    c(
      task = "character", optimizer = "character", learning_rate = "numeric",
      max_depth = "integer", auc = "numeric", good = "logical"
    )
  )
  expect_false(anyNA(benchmark_data))
  expect_true(all(benchmark_data$learning_rate >= 1e-5 & benchmark_data$learning_rate <= 1))
  expect_setequal(benchmark_data$max_depth, 1:20)
  runs <- table(benchmark_data$task, benchmark_data$optimizer)
  expect_identical(dim(runs), c(10L, 3L))
  expect_identical(range(runs), c(80L, 200L))
})

test_that("good marks the documented areas of benchmark_data", {
  data <- as.data.frame(benchmark_data)
  u <- (log10(data$learning_rate) + 5) / 5
  v <- (data$max_depth - 0.5) / 20
  # learning_rate is rounded, so points next to the boundary are left out
  agrees <- function(rows, distance) {
    clear <- abs(distance - 1) > 1e-3
    expect_identical(data$good[rows][clear], (distance < 1)[clear])
  }
  adam <- data$optimizer == "Adam"
  agrees(adam, pmax(abs(u - 0.4), abs(v - 0.4))[adam] / 0.2)
  # along and across the diagonal
  sgd <- data$optimizer == "SGD"
  along <- (u + v - 1) / sqrt(2)
  across <- (v - u) / sqrt(2)
  agrees(sgd, sqrt((along / 0.42)^2 + (across / 0.12)^2)[sgd])
  rmsprop <- data$optimizer == "RMSprop"
  disc <- function(centre) sqrt((u - centre)^2 + (v - centre)^2) / 0.16
  agrees(rmsprop, pmin(disc(0.25), disc(0.75))[rmsprop])
})

test_that("auc of benchmark_data separates good configurations, with few outliers", {
  data <- as.data.frame(benchmark_data)
  for (group in split(data, list(data$task, data$optimizer))) {
    # the best 10 percent are mostly, but not always, in the good area
    best <- group[order(-group$auc)[seq_len(ceiling(0.1 * nrow(group)))], ]
    expect_gt(mean(best$good), 0.6)
    expect_gt(median(group$auc[group$good]), max(0.65, quantile(group$auc[!group$good], 0.9)))
  }
  adam <- data[data$optimizer == "Adam", ]
  threshold <- tapply(adam$auc, adam$task, quantile, 0.9)
  misleading <- adam$auc > threshold[adam$task] & !adam$good
  expect_gt(sum(misleading & (adam$max_depth < 4 | adam$max_depth > 14)), 0)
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
