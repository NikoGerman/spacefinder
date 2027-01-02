#' @description
#' spacefinder learns regions of promising hyperparameter values from the
#' results of past tuning runs, to be searched by 'mlr3' tuners.
#'
#' Three steps lead from past tuning runs to a better search:
#'
#' 1. [as_task_subspace()] describes the past runs.
#' 2. [LearnerSubspaceBox], [LearnerSubspaceEllipsoid] or
#'    [LearnerSubspaceParallelotope] learns the region.
#' 3. `$as_search_space()` hands it to a tuner; see [LearnerSubspace] for this and
#'    other ways to use a region.
#'
#' [LearnerSubspaceDensity] keeps the whole search space instead and draws configurations
#' close to past top runs more often. [task_similarity()] finds the past tasks that are like
#' a new one, so that they count more in any learner.
#'
#' [resample_subspace()] checks a region on tasks it has not seen, and
#' [tune_subspace()] chooses the shape and the settings.
#'
#' `summary()` describes a learned region, `coef()` returns its numbers, and
#' `plot()` shows it, see [autoplot.LearnerSubspace] and
#' [autoplot.ResampleSubspace].
#'
#' To start, see `vignette("get-started", package = "spacefinder")` and
#' `vignette("choose-a-region", package = "spacefinder")`.
#'
#' The data sets [svm_runs] (real) and [benchmark_data] (simulated) are included
#' for examples.
#'
#' @references
#' Perrone, V., Shen, H., Seeger, M., Archambeau, C. and Jenatton, R. (2019).
#' Learning search spaces for Bayesian optimization: Another view of
#' hyperparameter transfer learning. \doi{10.48550/arXiv.1909.12552}
#'
#' @keywords internal
#' @importFrom data.table set
"_PACKAGE"
