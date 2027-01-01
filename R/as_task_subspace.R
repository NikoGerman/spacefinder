#' Prepare past tuning results for learning
#'
#' @description
#' Turns past tuning runs into the input for all learners in this package. The
#' runs can come from a table or directly from 'mlr3' tuning.
#'
#' A table needs one row per evaluated configuration and one column per
#' hyperparameter, named as in `param_set`. Values must be on the original scale
#' (a learning rate of 0.01, not its logarithm) and within the bounds of
#' `param_set`.
#'
#' @section From mlr3 tuning:
#' Instead of a table, `x` can be a tuning instance, its archive
#' (`instance$archive`), a trained `AutoTuner`, or a named list of these with one
#' element per past task. The names of the list become the task names. The
#' search space, the measure and its direction are read from the archive.
#'
#' * Only finished evaluations count. Those without a finite result are left out,
#'   with a message.
#' * The values are those that were evaluated, on the original scale.
#' * The search spaces of a list must be equal, otherwise give `param_set`.
#' * Runs inside a learned region, or in a search space with your own `trafo`,
#'   need `param_set`: the original search space.
#' * A hyperparameter that depends on another one, such as `gamma` of a radial
#'   kernel, cannot be learned. Give a `param_set` without it.
#' * A parameter with the tag `"budget"` (hyperband) is not learned, and only the
#'   evaluations with the highest budget of each archive are used. A message shows
#'   which budget this is.
#'
#' @param x A `data.frame` or `data.table` of past tuning runs; an archive, a
#'   tuning instance, an `AutoTuner` or a named list of these (see "From mlr3
#'   tuning"); or a [TaskSubspace], which is returned unchanged.
#' @param target (`character(1)`) Numeric column with the performance of each
#'   configuration. In a table all values must be finite, so remove failed runs
#'   first. For archives it can be left out if there is only one measure.
#' @param direction (`character(1)`) `"maximize"` or `"minimize"`. There is no
#'   default for a table. For archives leave it out.
#' @param param_set ([paradox::ParamSet]) Bounded `paradox::p_dbl()` and
#'   `paradox::p_int()` parameters, optionally with `logscale = TRUE`. For
#'   archives the default is their search space.
#' @param task_col (`character(1)` or `NULL`) Character, factor or
#'   integer column that identifies the past task of each row. With `NULL`, all
#'   rows belong to one task.
#' @param by (`character(1)` or `NULL`) Character, factor or logical
#'   column. One region is learned for each of its values. For archives it names
#'   a `paradox::p_fct()` or `paradox::p_lgl()` parameter of the search space.
#' @param ... Must be empty.
#' @return A [TaskSubspace].
#' @seealso [TaskSubspace] for the methods and fields of the result,
#'   [LearnerSubspaceBox] to learn a region from it.
#'   `vignette("get-started", package = "spacefinder")` shows the first steps.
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
#'
#' # directly from tuning runs
#' if (requireNamespace("bbotk", quietly = TRUE)) {
#'   space <- paradox::ps(x = paradox::p_dbl(-5, 5))
#'   run <- function(optimum) {
#'     objective <- bbotk::ObjectiveRFun$new(
#'       function(xs) list(y = (xs$x - optimum)^2), domain = space,
#'       codomain = paradox::ps(y = paradox::p_dbl(tags = "minimize"))
#'     )
#'     instance <- bbotk::oi(objective, terminator = bbotk::trm("evals", n_evals = 20))
#'     # hides the log
#'     invisible(capture.output(bbotk::opt("random_search")$optimize(instance)))
#'     instance
#'   }
#'   as_task_subspace(list(first = run(1), second = run(2)))
#' }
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
