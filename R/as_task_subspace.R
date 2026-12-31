#' Prepare past tuning results for learning
#'
#' @description
#' Combines a table of past tuning runs with its search space and checks that
#' they fit together. The result is the input for all learners in this package.
#'
#' The table needs one row per evaluated configuration and one column per
#' hyperparameter, named as in `param_set`. Values must be on the original scale
#' (a learning rate of 0.01, not its logarithm) and within the bounds of
#' `param_set`.
#'
#' @param x A `data.frame` or `data.table` of past tuning runs, or a
#'   [TaskSubspace], which is returned unchanged.
#' @param target (`character(1)`) Numeric column with the performance of each
#'   configuration. All values must be finite, so remove failed runs first.
#' @param direction (`character(1)`) `"maximize"` or `"minimize"`. There is no
#'   default.
#' @param param_set ([paradox::ParamSet]) Bounded `paradox::p_dbl()` and
#'   `paradox::p_int()` parameters, optionally with `logscale = TRUE`.
#' @param task_col (`character(1)` or `NULL`) Character, factor or
#'   integer column that identifies the past task of each row. With `NULL`, all
#'   rows belong to one task.
#' @param by (`character(1)` or `NULL`) Character, factor or logical
#'   column. One region is learned for each of its values.
#' @param ... Must be empty.
#' @return A [TaskSubspace].
#' @seealso [TaskSubspace] for the methods and fields of the result,
#'   [LearnerSubspaceBox] to learn a region from it.
#' @export
#' @examples
#' task <- as_task_subspace(
#'   benchmark_data,
#'   target = "auc",
#'   direction = "maximize",
#'   param_set = paradox::ps(
#'     learning_rate = paradox::p_dbl(1e-5, 1, logscale = TRUE),
#'     max_depth = paradox::p_int(1, 20)
#'   ),
#'   task_col = "task"
#' )
#' task
#'
#' # the best 10% of each task
#' head(task$top(0.1))
as_task_subspace <- function(x, ...) {
  UseMethod("as_task_subspace")
}

#' @rdname as_task_subspace
#' @export
as_task_subspace.data.frame <- function(x, target, direction, param_set, task_col = NULL,
                                        by = NULL, ...) {
  if (...length() > 0) {
    stop("Unused argument(s) in `as_task_subspace()`. Check the argument names.", call. = FALSE)
  }
  TaskSubspace$new(x, target, direction, param_set, task_col = task_col, by = by)
}

#' @rdname as_task_subspace
#' @export
as_task_subspace.TaskSubspace <- function(x, ...) {
  if (...length() > 0) {
    stop(
      "`x` is already a TaskSubspace and cannot be changed by further arguments. ",
      "Create a new one from the data instead.", call. = FALSE
    )
  }
  x
}
