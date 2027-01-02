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
