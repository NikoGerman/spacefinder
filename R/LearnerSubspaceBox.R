#' Learn a range for each hyperparameter
#'
#' @description
#' Learns a box: one lower and one upper limit per hyperparameter. This is the
#' simplest region and the easiest to read. It cannot express that good values of
#' one hyperparameter depend on another. [LearnerSubspaceEllipsoid] and
#' [LearnerSubspaceParallelotope] can.
#'
#' @details
#' The box should be small and still cover the good configurations of the past
#' tasks. Up to `max_outlier_frac` of them may be left out, and the learner looks
#' for the ones whose removal makes the box smallest. With one hyperparameter it
#' always finds the smallest box. With more this would take too long, so it uses
#' a fast search that usually finds the smallest box or one that is slightly
#' larger. The result does not depend on chance or on the order of rows and
#' columns.
#'
#' A configuration that is left out but lies in the final box anyway does not
#' count as an outlier. Every past task counts equally, no matter how many runs it
#' has, so the share of rows left out can differ from `max_outlier_frac`.
#'
#' Limits of integer hyperparameters are whole numbers, and both belong to the
#' box.
#'
#' See [LearnerSubspace] for more on the settings, the results and how to copy a
#' learner.
#' @seealso [as_task_subspace()] to prepare the data.
#' @export
#' @examples
#' # 5228 real tuning runs of a support vector machine on 28 data sets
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
#' learner <- LearnerSubspaceBox$new(top_frac = 0.1, max_outlier_frac = 0.1)
#' learner$train(task)
#' learner
#'
#' # covering all good configurations takes almost the whole search space
#' strict <- LearnerSubspaceBox$new(max_outlier_frac = 0)
#' strict$train(task)
#' strict$volume
#'
#' # the good configurations outside the box
#' head(learner$outliers)
#'
#' # is a new configuration in the box?
#' learner$predict(data.frame(cost = c(10, 0.001), gamma = c(0.1, 100)))
#'
#' # a search space for any tuner, with the narrower limits
#' learner$as_search_space()
#'
#' # from tuning to learning to tuning again: a decision tree
#' if (requireNamespace("mlr3tuning", quietly = TRUE) && requireNamespace("rpart", quietly = TRUE)) {
#'   space <- paradox::ps(
#'     cp = paradox::p_dbl(1e-4, 0.1, logscale = TRUE),
#'     minsplit = paradox::p_int(2, 64, logscale = TRUE)
#'   )
#'   tune_tree <- function(name, search_space, n_evals) {
#'     instance <- mlr3tuning::ti(
#'       mlr3::tsk(name), mlr3::lrn("classif.rpart"), mlr3::rsmp("holdout"),
#'       measures = mlr3::msr("classif.acc"), search_space = search_space,
#'       terminator = mlr3tuning::trm("evals", n_evals = n_evals)
#'     )
#'     tuner <- mlr3tuning::tnr("random_search", batch_size = n_evals)
#'     # hides the log
#'     invisible(capture.output(tuner$optimize(instance)))
#'     archive <- data.table::as.data.table(instance$archive, unnest = "x_domain")
#'     data.frame(task = name, cp = archive$x_domain_cp,
#'       minsplit = archive$x_domain_minsplit, acc = archive$classif.acc)
#'   }
#'   past <- rbind(tune_tree("breast_cancer", space, 15), tune_tree("german_credit", space, 15))
#'   past_task <- as_task_subspace(past, target = "acc", direction = "maximize",
#'     param_set = space, task_col = "task")
#'   tree <- LearnerSubspaceBox$new(top_frac = 0.2)$train(past_task)
#'   tune_tree("sonar", tree$as_search_space(), 5)
#' }
LearnerSubspaceBox <- R6::R6Class("LearnerSubspaceBox",
  inherit = LearnerSubspace,
  public = list(
    #' @description
    #' Create a learner.
    #' @param top_frac (`numeric(1)`) Share of the best configurations of each
    #'   past task to learn from, between 1e-6 and 1.
    #' @param max_outlier_frac (`numeric(1)`) Largest share of these
    #'   configurations that the box may leave out, between 0 (none) and 0.5.
    #' @param min_width (`numeric(1)`) Smallest width of the box per
    #'   hyperparameter, as a share of its range, between 1e-4 and 1.
    #' @param density (`character(1)`) How `$as_sampler()` and `$as_design()` draw:
    #'   `"uniform"` (evenly) or `"top_runs"` (half of the configurations close to
    #'   past top runs). See the section "Density" of [LearnerSubspace].
    initialize = function(top_frac = 0.1, max_outlier_frac = 0.1, min_width = 0.01,
                          density = "uniform") {
      values <- list(
        top_frac = top_frac, max_outlier_frac = max_outlier_frac, min_width = min_width,
        density = density
      )
      super$initialize(common_settings(), check_common_settings(values))
    }
  ),
  private = list(
    .fit = function(u, weight, spec, settings) {
      cells <- integer_cells(u, spec)
      kept <- trim_box(
        cells$lower, cells$upper, weight, settings$max_outlier_frac, settings$min_width
      )
      lower <- apply(u[kept, , drop = FALSE], 2, min)
      upper <- apply(u[kept, , drop = FALSE], 2, max)
      narrow <- upper - lower < settings$min_width
      # centred on the points, but moved inside the bounds of the search space
      start <- (lower + upper)[narrow] / 2 - settings$min_width / 2
      start <- pmin(pmax(start, 0), 1 - settings$min_width)
      lower[narrow] <- start
      upper[narrow] <- start + settings$min_width
      bounds <- widen_to_cells(lower, upper, spec)
      region_box(bounds$lower, bounds$upper, spec$ids)
    }
  )
)

# Edges of each point in `u`: those of its cell for integers, the point itself
# otherwise
integer_cells <- function(u, spec) {
  lower <- upper <- u
  value <- unit_to_original(u, spec)
  for (id in spec$ids[spec$integer]) {
    edges <- cell_edges(value[[id]], id, spec)
    lower[, id] <- edges[1, ]
    upper[, id] <- edges[2, ]
  }
  list(lower = lower, upper = upper)
}
