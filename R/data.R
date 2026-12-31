#' Synthetic hyperparameter benchmark data
#'
#' Simulated tuning results for two hyperparameters on five tasks and three
#' optimizers, with 500 configurations for each combination of task and
#' optimizer.
#'
#' @format A `data.table` (also a `data.frame`) with 7500 rows and 5 columns:
#' \describe{
#'   \item{task}{Character. Task identifier, `"task1"` to `"task5"`.}
#'   \item{learning_rate}{Numeric. Learning rate, between about 1.7e-05 and
#'     0.42 overall.}
#'   \item{max_depth}{Numeric with whole values from 3 to 15. Maximum tree
#'     depth.}
#'   \item{optimizer}{Character. `"SGD"`, `"Adam"` or `"RMSprop"`.}
#'   \item{auc}{Numeric. Area under the ROC curve, from 0.5 to 1. Higher is
#'     better.}
#' }
#'
#' @details
#' The data are synthetic. The column names mimic a real tuning problem, but the
#' values do not come from training any model.
#'
#' Each combination of task and optimizer has its own hyperparameter range:
#' `learning_rate` spans roughly three orders of magnitude and `max_depth` takes
#' 10 consecutive integers.
#'
#' The optimizers differ in where good values lie. These areas are the same for
#' all tasks (with `learning_rate` on the log scale); only the sampled range
#' differs:
#'
#' * `"SGD"`: a diagonal ridge, where high `learning_rate` goes with high
#'   `max_depth`.
#' * `"Adam"`: a single peak near `learning_rate` 0.003 and `max_depth` 9.
#' * `"RMSprop"`: two separate good areas, one where both values are low and one
#'   where both are high.
#'
#' @source Simulated for this package.
#'
#' @examples
#' head(benchmark_data)
#' aggregate(auc ~ optimizer, data = benchmark_data, FUN = mean)
#'
#' one_run <- benchmark_data[benchmark_data$task == "task1" &
#'   benchmark_data$optimizer == "SGD", ]
#' plot(one_run$learning_rate, one_run$max_depth,
#'   log = "x", col = grey(2 * (1 - one_run$auc)), pch = 16,
#'   xlab = "learning_rate", ylab = "max_depth")
"benchmark_data"
