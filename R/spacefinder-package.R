#' @description
#' spacefinder learns regions of promising hyperparameter values from the
#' results of past tuning runs, to be searched by 'mlr3' tuners.
#'
#' The package is being rewritten. This development version can prepare past
#' tuning runs with [as_task_subspace()] and learn a region from them, either a
#' range for each hyperparameter with [LearnerSubspaceBox] or an ellipsoid with
#' [LearnerSubspaceEllipsoid]. Handing the result to 'mlr3' tuners
#' is not possible yet. The data sets [svm_runs] (real) and [benchmark_data]
#' (simulated) are included for examples.
#'
#' @references
#' Perrone, V., Shen, H., Seeger, M., Archambeau, C. and Jenatton, R. (2019).
#' Learning search spaces for Bayesian optimization: Another view of
#' hyperparameter transfer learning. \doi{10.48550/arXiv.1909.12552}
#'
#' @keywords internal
#' @importFrom data.table set
"_PACKAGE"
