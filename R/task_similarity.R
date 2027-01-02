#' Find past tasks that are like the new one
#'
#' @description
#' Compares a few first tries on a new data set with the past tasks. A past task that puts
#' the tries into the same order, from bad to good, probably behaves like the new one. The
#' result is a weight for each past task. Pass it to `$train()` of any learner, which then
#' follows the similar tasks more.
#'
#' @details
#' # How to use it
#'
#' 1. Train a learner on all past tasks, draw about 5 configurations with `$as_design()`
#'    and evaluate them on the new data set.
#' 2. Compute the weights, and train again:
#'    `learner$train(task, weights = task_similarity(task, tries))`.
#' 3. Draw the next configurations. Repeat 2 and 3 with all tries so far.
#'
#' # How the weights are computed
#'
#' * For each past task, the result of every first try is predicted from the runs of this
#'   task nearby: a weighted mean of their ranks. Ranks do not depend on the unit or the
#'   level of the results, which differ between data sets.
#' * `agreement` is the share of pairs of first tries that these predictions put in the
#'   right order. Ties of the predictions count half, and pairs with equal results are not
#'   used. So 1 means that the order is the same, 0.5 is no better than chance, and 0 means
#'   the opposite order.
#' * `weight` is `exp(n * (agreement - max(agreement)))` with the number `n` of first tries.
#'   The best task has the weight 1. With few tries the weights are similar, and with more
#'   of them, the similar tasks stand out.
#' * Tries with equal results say nothing about the order. So if only `k` of the pairs can be
#'   used, `n` is `(1 + sqrt(1 + 8 * k)) / 2`. This is the number of tries that have `k`
#'   pairs, and equals the number of your tries if all pairs can be used.
#'
#' The order of 2 or 3 tries says little, whatever the weights are. If fewer than 8 pairs
#' can be used, or if all of them contain the same try, a message says so. 5 tries have 10
#' pairs, or fewer if some results are equal.
#'
#' If the task has a `by` column, only tries with the same value of it are compared, with
#' the runs of the past task that have this value, too. If a past task has no such runs,
#' these pairs count as ties. If you tuned for one value only, for example with
#' `$as_search_space(level = "a")`, the tries have no such column. Then say with `level` which
#' value it was.
#'
#' The weights only say which past tasks are the most similar. If none of them is like the
#' new data set, one of them still has the weight 1. So look at `agreement`, too.
#'
#' @param task ([TaskSubspace]) Past tuning runs with a task column.
#' @param new_runs The first tries on the new data set, at least 2 with different results.
#'   One of
#'   * a `data.frame` with the hyperparameters on their original scale (not logged), the
#'     performance, and the `by` column if `task` has one. The names and the direction of the
#'     performance must be as in `task`. Other columns are ignored.
#'   * a tuning instance of 'mlr3', its archive or a trained `AutoTuner`. Here the
#'     measure may have another name and direction, because only the order of the tries
#'     counts. With several measures, the one named like the target of `task` is used.
#'     Failed evaluations are left out.
#' @param level (`character(1)`, `logical(1)` or `NULL`) The value of the `by` column that
#'   all tries belong to, if `new_runs` does not have this column. Otherwise leave it out.
#' @return A `data.table` with one row per past task and the columns `task`, `agreement`
#'   (from 0 to 1) and `weight` (the largest is 1).
#' @seealso The method `$train()` and the section "Weights for past tasks" of
#'   [LearnerSubspace], [LearnerSubspaceDensity].
#' @export
#' @examples
#' param_set <- paradox::ps(
#'   cost = paradox::p_dbl(2^-10, 2^10, logscale = TRUE),
#'   gamma = paradox::p_dbl(2^-10, 2^10, logscale = TRUE)
#' )
#' # one of the 28 data sets plays the new one
#' new <- svm_runs$task == svm_runs$task[1]
#' task <- as_task_subspace(svm_runs[!new, ], target = "auc", direction = "maximize",
#'   param_set = param_set, task_col = "task")
#' set.seed(1)
#' tries <- svm_runs[sample(which(new), 10), c("cost", "gamma", "auc")]
#'
#' similar <- task_similarity(task, tries)
#' head(similar[order(-similar$weight), ])
#'
#' # the draws now follow the similar tasks
#' learner <- LearnerSubspaceDensity$new()
#' learner$train(task, weights = similar)
#' learner
#' learner$as_design(5)
task_similarity <- function(task, new_runs, level = NULL) {
  if (!inherits(task, "TaskSubspace")) {
    stop(
      "`task` must be a TaskSubspace, not ", class(task)[1], ". ",
      "Create one with `as_task_subspace()`.", call. = FALSE
    )
  }
  if (is.null(task$task_col)) {
    stop(
      "`task` has no task column, so there are no past tasks to compare with. ",
      "Set `task_col` in `as_task_subspace()`.", call. = FALSE
    )
  }
  new <- import_new_runs(task, new_runs, level)
  n <- length(new$score)
  # only pairs with the same value of `by` and with different results
  pairs <- utils::combn(max(n, 2), 2)
  pairs <- pairs[, new$level[pairs[1, ]] == new$level[pairs[2, ]], drop = FALSE]
  size <- abs(new$score)
  order <- pair_order(new$score, pairs, 1e-12 * pmax(size[pairs[1, ]], size[pairs[2, ]]))
  used <- !is.na(order) & order != 0
  if (!any(used)) {
    stop(
      "`new_runs` needs at least 2 runs with different results",
      if (!is.null(task$by)) paste0(" and the same value of '", task$by, "'"),
      ", because their order is compared with the past tasks. Evaluate more configurations.",
      call. = FALSE
    )
  }
  # pairs that cannot be compared carry no information: the number of tries that would give
  # as many pairs, which is `n` if all can be used
  n_used <- (1 + sqrt(1 + 8 * sum(used))) / 2
  # with many equal results, all pairs can belong to the same try
  same_try <- max(tabulate(pairs[, used])) == sum(used)
  if (sum(used) < 8 || same_try) {
    message(
      "Too few first tries to tell well which past tasks are similar: ",
      if (sum(used) == 1) {
        "only 1 pair of them can be compared"
      } else if (sum(used) < 8) {
        paste("only", sum(used), "pairs of them can be compared")
      } else {
        "all pairs that can be compared contain the same try"
      }, ". Better use 5 or ",
      "more tries with different results",
      if (!is.null(task$by)) paste0(" for each value of '", task$by, "'"), "."
    )
  }
  pairs <- pairs[, used, drop = FALSE]
  order <- order[used]

  past <- scaled_runs(task)
  names <- task$task_names
  of_task <- group_codes(task$data, task$task_col)
  agreement <- vapply(seq_along(names), function(k) {
    predicted <- numeric(n)
    for (level in unique(new$level)) {
      rows <- which(of_task == k & past$level == level)
      at <- new$level == level
      # without runs of this level, all predictions are equal, which makes ties
      if (length(rows) > 0) {
        predicted[at] <- predict_rank(past$u[rows, , drop = FALSE], past$score[rows],
          new$u[at, , drop = FALSE])
      }
    }
    # equal predictions can differ in the last bits
    mean(order * pair_order(predicted, pairs, 1e-12)) / 2 + 0.5
  }, numeric(1))
  data.table::data.table(
    task = names, agreement = agreement, weight = exp(n_used * (agreement - max(agreement)))
  )
}

# The first tries as scaled_runs() returns them
import_new_runs <- function(task, new_runs, level) {
  param_set <- task$param_set
  if (is.data.frame(new_runs)) {
    by <- new_runs_by(task, task$by %in% names(new_runs), level)
    wanted <- c(param_set$ids(), task$target, by)
    absent <- setdiff(wanted, names(new_runs))
    if (length(absent) > 0) {
      stop(
        "Missing column(s) in `new_runs`: ", quote_names(absent), ". It needs the ",
        "hyperparameters and the performance with the names used in `task`.",
        call. = FALSE
      )
    }
    new_runs <- data.table::as.data.table(new_runs)[, wanted, with = FALSE]
    if (nrow(new_runs) == 0) {
      stop("`new_runs` needs at least 2 runs with different results, but has none.", call. = FALSE)
    }
    new <- TaskSubspace$new(new_runs, task$target, task$direction, param_set, by = by)
    return(with_level(scaled_runs(new), level))
  }
  if (!inherits(new_runs, c("Archive", "OptimInstance", "AutoTuner"))) {
    stop(
      "`new_runs` must be a data.frame, an archive, a tuning instance or an AutoTuner, not ",
      class(new_runs)[1], ".", call. = FALSE
    )
  }
  archive <- get_archive(new_runs, "`new_runs`")
  targets <- archive$codomain$target_ids
  if (length(targets) > 1 && !task$target %in% targets) {
    stop(
      "`new_runs` has several measures, ", quote_names(targets), ", but none is called '",
      task$target, "' like the target of `task`. Pass a data.frame with the tries instead.",
      call. = FALSE
    )
  }
  target <- if (length(targets) > 1) task$target else targets
  by <- new_runs_by(task, task$by %in% archive$search_space$ids(), level)
  with_level(scaled_runs(import_archives(list(archive), NULL, target, NULL, param_set, by)), level)
}

# The `by` column of the first tries, or NULL if `level` tells its value. `has_column`: do
# the tries have it? Empty if the task has none.
new_runs_by <- function(task, has_column, level) {
  by <- task$by
  if (is.null(by)) {
    if (!is.null(level)) {
      stop("`level` cannot be used, because `task` has no `by` column. Leave it out.", call. = FALSE)
    }
    return(NULL)
  }
  if (is.null(level)) {
    if (!has_column) {
      stop(
        "`new_runs` does not say which value of '", by, "' was used. Set `level` if it was the ",
        "same one for all tries: ", quote_names(task$levels), ". Otherwise add the column '", by,
        "'.", call. = FALSE
      )
    }
    return(by)
  }
  if (has_column) {
    stop(
      "`new_runs` already has the value of '", by, "' for each run. Leave `level` out.",
      call. = FALSE
    )
  }
  if (length(level) != 1 || !as.character(level) %in% task$levels) {
    stop(
      "`level` must be one value of '", by, "' that occurs in `task`: ", quote_names(task$levels),
      ".", call. = FALSE
    )
  }
  NULL
}

with_level <- function(runs, level) {
  if (!is.null(level)) runs$level[] <- as.character(level)
  runs
}

# Positions, results (higher is better) and the value of `by` ("" without) of all runs
scaled_runs <- function(task) {
  data <- task$data
  score <- as.double(data[[task$target]])
  list(
    u = to_unit(data, scaling_spec(task$param_set)),
    score = if (task$direction == "minimize") -score else score,
    level = if (is.null(task$by)) rep("", nrow(data)) else as.character(data[[task$by]])
  )
}

#' Predict the rank of configurations from the runs of a past task
#'
#' A mean of the ranks (from 0 to 1, high is good), weighted with a normal distribution
#' around each new configuration.
#'
#' @param u (`matrix`) The past runs.
#' @param score (`numeric()`) Their results, higher is better.
#' @param new (`matrix`) The new configurations.
#' @return One value per row of `new`.
#' @noRd
predict_rank <- function(u, score, new) {
  m <- nrow(u)
  width <- 0.3 * m^(-1 / (ncol(u) + 4))
  distance <- 0
  for (j in seq_len(ncol(u))) {
    distance <- distance + outer(new[, j], u[, j], "-")^2
  }
  # the small number gives the mean of all ranks far away from every run
  weight <- exp(-distance / (2 * width^2)) + 1e-12
  drop(weight %*% (tied_rank(score) / m)) / rowSums(weight)
}

# for each column of `pairs`: 1 if the first value is larger, -1 if the second is, 0 if equal
pair_order <- function(x, pairs, tolerance) {
  gap <- x[pairs[1, ]] - x[pairs[2, ]]
  sign(gap) * (abs(gap) > tolerance)
}

#' Check the weights of past tasks
#'
#' @param weights The argument of `$train()`.
#' @param task ([TaskSubspace])
#' @return One weight per past task, named and in the order of `task$task_names`. The
#'   largest is 1, and weights below 1e-6 are 0. `NULL` if all count the same.
#' @noRd
check_task_weights <- function(weights, task) {
  if (is.null(weights)) {
    return(NULL)
  }
  if (is.null(task$task_col)) {
    stop(
      "`weights` needs past tasks, but `task` has no task column. Set `task_col` in ",
      "`as_task_subspace()`, or leave `weights` out.", call. = FALSE
    )
  }
  if (is.data.frame(weights)) {
    absent <- setdiff(c("task", "weight"), names(weights))
    if (length(absent) > 0) {
      stop(
        "`weights` has no column ", quote_names(absent), ". It needs the columns 'task' and ",
        "'weight', as `task_similarity()` returns them.", call. = FALSE
      )
    }
    given <- as_names(weights[["task"]])
    value <- weights[["weight"]]
  } else {
    given <- names(weights)
    value <- weights
    if (!is.numeric(value) || is.null(given)) {
      stop(
        "`weights` must be the result of `task_similarity()` or a numeric vector named by ",
        "past task, such as `c(task_a = 1, task_b = 0.5)`.", call. = FALSE
      )
    }
  }
  if (!is.numeric(value)) {
    stop("The column 'weight' of `weights` must be numeric, not ", class(value)[1], ".",
      call. = FALSE)
  }
  names <- task$task_names
  reject <- function(tasks, ...) {
    if (length(tasks) > 0) {
      shown <- quote_names(utils::head(tasks, 5))
      stop(..., shown, if (length(tasks) > 5) paste(" and", length(tasks) - 5, "more"), ". ",
        "`weights` needs exactly one value for every past task of `task`.", call. = FALSE)
    }
  }
  reject(setdiff(given, names), "Unknown past task(s) in `weights`: ")
  reject(unique(given[duplicated(given)]), "Past task(s) with more than one weight: ")
  reject(setdiff(names, given), "No weight for past task(s): ")
  if (!all(is.finite(value)) || any(value < 0)) {
    stop("`weights` must not be missing, infinite or negative.", call. = FALSE)
  }
  if (all(value == 0)) {
    stop("At least one of the `weights` must be above 0.", call. = FALSE)
  }
  value <- as.double(value[match(names, given)])
  value <- value / max(value)
  if (all(value == 1)) {
    return(NULL)
  }
  value[value < 1e-6] <- 0
  stats::setNames(value, names)
}

# A line of the printed output, NULL without weights. `weights` is a table.
describe_weights <- function(weights) {
  if (is.null(weights)) {
    return(NULL)
  }
  w <- weights$weight
  paste0(
    "* Past tasks are weighted: ", length(w), " past tasks count like ",
    format(sum(w)^2 / sum(w^2), digits = 2), " with equal weight"
  )
}
