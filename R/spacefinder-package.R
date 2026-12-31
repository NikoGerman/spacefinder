#' @description
#' spacefinder learns regions of promising hyperparameter values from the
#' results of past tuning runs, to be searched by 'mlr3' tuners.
#'
#' The package is being rewritten. This development version can prepare past
#' tuning runs with [as_task_subspace()] and select their best configurations,
#' and contains the data sets [svm_runs] (real) and [benchmark_data]
#' (simulated); the learning functions
#' are not available yet.
#'
#' @references
#' Perrone, V., Shen, H., Seeger, M., Archambeau, C. and Jenatton, R. (2019).
#' Learning search spaces for Bayesian optimization: Another view of
#' hyperparameter transfer learning. \doi{10.48550/arXiv.1909.12552}
#'
#' @keywords internal
#' @importFrom data.table set
"_PACKAGE"
