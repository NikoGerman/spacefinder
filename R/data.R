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

#' Real tuning runs of a support vector machine on 28 data sets
#'
#' Randomly drawn configurations of a support vector machine with a radial
#' kernel, each evaluated on one of 28 binary classification data sets from
#' OpenML. These are real results, not simulated ones, so they show how much can
#' be learned from past tuning runs in practice.
#'
#' @format A `data.table` (also a `data.frame`) with 5228 rows and 5 columns:
#' \describe{
#'   \item{task}{Character. Name of the OpenML data set. Each has between 153
#'     and 200 rows.}
#'   \item{cost}{Numeric. Cost of constraint violation, drawn from
#'     \eqn{2^{-10}} to \eqn{2^{10}}, uniformly on the log scale.}
#'   \item{gamma}{Numeric. Kernel width, drawn like `cost`.}
#'   \item{auc}{Numeric. Area under the ROC curve. Higher is better.}
#'   \item{run_id}{Integer. Identifier of the run on OpenML.}
#' }
#'
#' @details
#' The runs come from the OpenML Random Bot (Kühn et al., 2018), which evaluated
#' random configurations of several algorithms. This is a random sample of at
#' most 200 runs for every data set with at least 150 runs in the snapshot used.
#'
#' About 13 percent of the values of `auc` are below 0.5, which is worse than
#' guessing. On a few data sets, such as `madelon`, no configuration does well.
#'
#' @source Results shared on OpenML by the authors of the bot and free to use
#'   under the CC BY licence (<https://www.openml.org/cite>). Extracted from
#'   <https://github.com/ja-thomas/OMLbots>, changed only by selecting rows and
#'   columns.
#'
#' @references
#' Kühn, D., Probst, P., Thomas, J. and Bischl, B. (2018). Automatic
#' exploration of machine learning experiments on OpenML.
#' \doi{10.48550/arXiv.1806.10961}
#'
#' @examples
#' task <- as_task_subspace(
#'   svm_runs,
#'   target = "auc",
#'   direction = "maximize",
#'   param_set = paradox::ps(
#'     cost = paradox::p_dbl(2^-10, 2^10, logscale = TRUE),
#'     gamma = paradox::p_dbl(2^-10, 2^10, logscale = TRUE)
#'   ),
#'   task_col = "task"
#' )
#' best <- task$top(0.05)
#' plot(gamma ~ cost, data = best, log = "xy", pch = 16, col = grey(0, 0.4))
"svm_runs"
