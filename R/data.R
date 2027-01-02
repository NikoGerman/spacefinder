#' Simulated tuning runs with known good areas
#'
#' Simulated results for two hyperparameters on ten tasks and three optimizers.
#' The good areas are known, so a learned region can be compared with the truth.
#' For real results see [svm_runs].
#'
#' @format A `data.table` (also a `data.frame`) with 4200 rows and 6 columns:
#' \describe{
#'   \item{task}{Character. `"task01"` to `"task10"`.}
#'   \item{optimizer}{Character. `"Adam"`, `"SGD"` or `"RMSprop"`.}
#'   \item{learning_rate}{Numeric. Between 1e-5 and 1, uniform on the log scale.}
#'   \item{max_depth}{Integer. Between 1 and 20, uniform.}
#'   \item{auc}{Numeric. Simulated area under the ROC curve. Higher is better.}
#'   \item{good}{Logical. Does the configuration lie in the good area of its
#'     optimizer? Not known in practice.}
#' }
#'
#' @details
#' Each optimizer has a good area that is the same for all tasks and covers
#' about 16 percent of the search space:
#'
#' * `"Adam"`: a box, `learning_rate` from 1e-4 to 1e-2 and `max_depth` from 5
#'   to 12.
#' * `"SGD"`: a narrow diagonal ellipse, where a high `learning_rate` goes with
#'   a high `max_depth`.
#' * `"RMSprop"`: two separate discs. No single region describes them well.
#'
#' `auc` is constant inside the good area and falls outside, plus noise. Three
#' things make the data more realistic: tasks differ in the best `auc` that can
#' be reached (0.72 to 0.95), they have between 80 and 200 runs per optimizer,
#' and a few runs far from the good area look as good as the best by chance.
#' These last ones are outliers that a region should not cover.
#'
#' @seealso [svm_runs] for real results.
#' @source Simulated for this package by `data-raw/benchmark_data.R` in the
#'   source repository.
#'
#' @examples
#' adam <- benchmark_data[benchmark_data$optimizer == "Adam", ]
#' plot(max_depth ~ learning_rate, data = adam, log = "x", pch = 16,
#'   col = ifelse(adam$good, "black", "grey80"))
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
#' @seealso [as_task_subspace()] to use these runs, [benchmark_data] for
#'   simulated ones.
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
