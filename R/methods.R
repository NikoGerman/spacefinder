#' The numbers behind a learned region
#'
#' @description
#' Returns the matrix `A` and the vector `b` that define each region, in the same
#' form for every shape.
#'
#' @details
#' The region is the set of all `u` with `max(abs(A u + b)) <= 1` (box and
#' parallelotope) or `sum((A u + b)^2) <= 1` (ellipsoid). The value `u` is the
#' position of each hyperparameter between its bounds, from 0 to 1, after taking
#' the log for parameters with `logscale = TRUE`.
#'
#' An integer `k` sits inside its own small cell of that range: at
#' `(k - lower + 0.5) / (upper - lower + 1)`, or on a log scale at the position of
#' `log(k + 0.5)` between `log(max(lower, 0.5))` and `log(upper + 1)`.
#'
#' `$predict()` allows a tiny tolerance at the boundary and never counts
#' configurations outside the bounds of the search space as inside.
#'
#' [LearnerSubspaceDensity] has no region. Its numbers are the top runs of the past tasks
#' and how often a configuration is drawn close to each of them. The result therefore
#' contains past data. The help page of this learner says how they are used.
#'
#' @param object A trained [LearnerSubspace].
#' @param ... Must be empty.
#' @seealso [summary.LearnerSubspace] for the same region in words.
#' @return A `data.table` with one row per part of a region. Today every level has
#'   one part; later versions may learn several. The columns are
#'   * `level`: value of the `by` column (only if the task has one),
#'   * `shape`: `"box"`, `"parallelotope"` or `"ellipsoid"`,
#'   * `A`: list column of matrices with rows `z1`, `z2`, ... and one column per
#'     hyperparameter,
#'   * `b`: list column of vectors named `z1`, `z2`, ...,
#'   * `centre`: list column with the centre of the region in `u`, named by
#'     hyperparameter.
#'
#'   For [LearnerSubspaceDensity], one row per top run, those with the largest weight
#'   first. The columns are `level`, `task` (the past task, only if the data have a task
#'   column), one per hyperparameter with the value on the original scale, and `weight`,
#'   which sums to 1 for each level. If a hyperparameter has one of these names, the other
#'   column gets a `_` at the end.
#' @export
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
#' learner <- LearnerSubspaceEllipsoid$new()$train(task)
#' region <- coef(learner)
#' region$A[[1]]
#'
#' # is cost = 1, gamma = 0.01 in the region? By hand:
#' u <- (log2(c(1, 0.01)) + 10) / 20
#' z <- region$A[[1]] %*% u + region$b[[1]]
#' sum(z^2) <= 1
#' # and with the learner
#' learner$predict(data.frame(cost = 1, gamma = 0.01))$inside
#'
#' # without region: the top runs and their weights
#' head(coef(LearnerSubspaceDensity$new()$train(task)))
coef.LearnerSubspace <- function(object, ...) {
  check_unused(...)
  model <- learner_model(object)
  ids <- model$spec$ids
  z <- paste0("z", seq_along(ids))
  regions <- unname(model$regions)
  out <- data.table::data.table(
    shape = vapply(regions, function(region) region$shape, character(1)),
    A = lapply(regions, function(region) {
      A <- region$A
      dimnames(A) <- list(z, ids)
      A
    }),
    b = lapply(regions, function(region) stats::setNames(region$b, z)),
    centre = lapply(regions, function(region) stats::setNames(region$centre, ids))
  )
  if (!is.null(model$by)) {
    out <- cbind(data.table::data.table(level = model$levels), out)
  }
  out
}

#' @rdname coef.LearnerSubspace
#' @export
coef.LearnerSubspaceDensity <- function(object, ...) {
  check_unused(...)
  model <- learner_model(object)
  runs <- data.table::copy(model$runs)
  ids <- model$spec$ids
  level <- runs$.level
  # add "_" where a hyperparameter has the name already
  free <- function(name) {
    while (name %in% ids) name <- paste0(name, "_")
    name
  }
  data.table::set(runs, j = ".level", value = NULL)
  if (!is.null(model$by)) {
    data.table::set(runs, j = free("level"), value = model$levels[level])
  }
  if (!is.null(runs[[".task"]])) {
    data.table::setnames(runs, ".task", free("task"))
  }
  data.table::setnames(runs, ".weight", free("weight"))
  first <- intersect(c(free("level"), free("task")), names(runs))
  data.table::setcolorder(runs, c(first, ids, free("weight")))
  runs[]
}

#' Summarise a learned region
#'
#' @description
#' Size of the region, how many top configurations it was learned from, its bounds
#' and which hyperparameters go together.
#'
#' @details
#' The correlation of two hyperparameters describes configurations spread evenly
#' over the region (the part beyond the bounds of the search space included), on
#' the scale from 0 to 1 that the region is learned on, so logged for parameters
#' with `logscale = TRUE`. A negative value means: if the first is higher, good
#' values of the second are lower. A box cannot express this, so it has no
#' correlations.
#'
#' For [LearnerSubspaceDensity], `bounds` is not a limit, because everything can be drawn. It
#' holds the range of each hyperparameter with the middle 80% of the draws that are close to
#' top runs: 10% of them lie below and 10% above it. The even draws (setting `explore`) come
#' on top and are not included.
#'
#' @param object A trained [LearnerSubspace].
#' @param x A result of `summary()`.
#' @seealso [autoplot.LearnerSubspace] to see the region, [coef.LearnerSubspace]
#'   for its numbers.
#' @param ... Must be empty for `summary()`; `print()` ignores it.
#' @return A `summary.LearnerSubspace` object, a list with
#'   * `learner`: the class of the learner,
#'   * `settings`: the settings used in training,
#'   * `size`: a `data.table` with one row per level and the columns `level`,
#'     `n_top`, `n_outliers`, `outlier_weight` and `volume`,
#'   * `bounds`: as the field `$bounds` of the learner,
#'   * `relations`: a `data.table` with the columns `level`, `parameter_1`,
#'     `parameter_2` and `correlation`, without rows for a box or a single
#'     hyperparameter.
#'   * `weights`: a `data.table` with the columns `task` and `weight`, only if the learner
#'     was trained with weights for past tasks.
#'
#'   For [LearnerSubspaceDensity] the list is the same, with these differences: `size` has a
#'   further column `n_tasks` (past tasks with top runs), nothing is left out and `volume` is
#'   1, `bounds` is the range described above, and `relations` has no rows.
#'
#'   The column `level` holds the value of the `by` column. It is absent in all
#'   tables if the task has none.
#' @export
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
#' learner <- LearnerSubspaceEllipsoid$new()$train(task)
#' summary(learner)
summary.LearnerSubspace <- function(object, ...) {
  check_unused(...)
  model <- learner_model(object)
  n <- length(model$regions)
  outliers <- model$outliers
  of_outlier <- if (is.null(model$by)) {
    rep(1L, nrow(outliers))
  } else {
    match(as.character(outliers[[model$by]]), model$levels)
  }
  size <- data.table::data.table(
    n_top = model$n_top_level,
    n_outliers = tabulate(of_outlier, n),
    outlier_weight = vapply(seq_len(n), function(i) sum(outliers$.weight[of_outlier == i]), numeric(1)),
    volume = unname(model$volume)
  )
  none <- data.table::data.table(
    parameter_1 = character(), parameter_2 = character(), correlation = numeric()
  )
  relations <- lapply(model$regions, region_relations)
  if (!is.null(model$by)) {
    size <- cbind(data.table::data.table(level = model$levels), size)
    none <- cbind(data.table::data.table(level = character()), none)
    relations <- Map(function(table, level) {
      if (!is.null(table)) cbind(data.table::data.table(level = level), table)
    }, relations, model$levels)
  }
  relations <- data.table::rbindlist(c(list(none), relations))
  out <- list(
    learner = class(object)[1], settings = model$settings, size = size,
    bounds = object$bounds, relations = relations
  )
  out$weights <- data.table::copy(model$weights)
  structure(out, class = "summary.LearnerSubspace")
}

#' @rdname summary.LearnerSubspace
#' @export
summary.LearnerSubspaceDensity <- function(object, ...) {
  out <- NextMethod()
  model <- learner_model(object)
  tasks <- vapply(seq_along(model$regions), function(i) {
    task <- model$runs$.task[model$runs$.level == i]
    if (is.null(task)) 1L else length(unique(task))
  }, integer(1))
  data.table::set(out$size, j = "n_tasks", value = tasks)
  first <- intersect(c("level", "n_top", "n_tasks"), names(out$size))
  data.table::setcolorder(out$size, first)
  out$bounds <- density_range(model)
  class(out) <- c("summary.LearnerSubspaceDensity", class(out))
  out
}

# Correlations of points spread evenly over a region: their covariance is
# proportional to B B' with B = A^-1, for ellipsoids and parallelotopes alike
region_relations <- function(region) {
  p <- length(region$ids)
  if (region$shape == "box" || p < 2) {
    return(NULL)
  }
  correlation <- stats::cov2cor(tcrossprod(region$inverse))
  pairs <- utils::combn(p, 2)
  data.table::data.table(
    parameter_1 = region$ids[pairs[1, ]],
    parameter_2 = region$ids[pairs[2, ]],
    correlation = unname(correlation[t(pairs)])
  )
}

#' @rdname summary.LearnerSubspace
#' @export
print.summary.LearnerSubspace <- function(x, ...) {
  size <- x$size
  by <- !is.null(size$level)
  cat(
    paste0("<summary of ", x$learner, ">"),
    paste("* Settings:",
      paste(names(x$settings), "=", vapply(x$settings, format, ""), collapse = ", ")),
    describe_weights(x$weights),
    "* Top configurations, and how many of them the region leaves out:",
    sep = "\n"
  )
  percent <- function(share) paste0(vapply(100 * share, format, "", digits = 2), "%")
  table <- data.table::data.table(
    n_top = size$n_top, n_outliers = size$n_outliers,
    outlier_weight = percent(size$outlier_weight), volume = percent(size$volume)
  )
  if (by) table <- cbind(data.table::data.table(level = size$level), table)
  print(table, row.names = FALSE, class = FALSE)
  cat("* Bounds:\n")
  bounds <- data.table::copy(x$bounds)
  for (side in c("lower", "upper")) {
    data.table::set(bounds, j = side, value = vapply(bounds[[side]], format, "", digits = 3))
  }
  print(bounds, row.names = FALSE, class = FALSE)
  relations <- x$relations
  if (nrow(relations) > 0) {
    cat("* Which hyperparameters go together (correlation from -1 to 1):\n")
    shown <- order(-abs(relations$correlation))
    shown <- shown[seq_len(min(10, length(shown)))]
    for (i in shown) {
      cat(
        "  ", if (by) paste0("[", relations$level[i], "] "),
        describe_relation(
          relations$parameter_1[i], relations$parameter_2[i], relations$correlation[i]
        ), "\n", sep = ""
      )
    }
    if (nrow(relations) > 10) {
      cat("  (the 10 strongest of ", nrow(relations), " pairs; all are in `$relations`)\n", sep = "")
    }
  }
  note_few_runs(x)
  large <- which(size$volume > 0.75)
  if (length(large) > 0) {
    cat(
      "Note: ", if (by) paste0("for ", toString(size$level[large]), ", "),
      if (by) "the" else "The",
      " region covers most of the search space, so it can save little. ",
      "Check it with `resample_subspace()`.\n", sep = ""
    )
  }
  invisible(x)
}

describe_relation <- function(first, second, r) {
  meaning <- if (abs(r) < 0.2) {
    "hardly related"
  } else {
    paste0(
      "if ", first, " is higher, good values of ", second,
      if (abs(r) < 0.5) " tend to be " else " are ",
      if (r > 0) "higher" else "lower"
    )
  }
  # no "-0.00"
  shown <- if (abs(r) < 0.005) "0.00" else sprintf("%.2f", r)
  paste0(first, " and ", second, ": ", shown, " (", meaning, ")")
}

#' @rdname summary.LearnerSubspace
#' @export
print.summary.LearnerSubspaceDensity <- function(x, ...) {
  size <- x$size
  cat(
    paste0("<summary of ", x$learner, ">"),
    describe_settings(x$settings),
    describe_weights(x$weights),
    "* Top runs, and the past tasks they come from:",
    sep = "\n"
  )
  shown <- intersect(c("level", "n_top", "n_tasks"), names(size))
  print(size[, shown, with = FALSE], row.names = FALSE, class = FALSE)
  print_draws(x$settings$explore, x$bounds)
  note_few_runs(x)
  invisible(x)
}

note_few_runs <- function(x) {
  size <- x$size
  by <- !is.null(size$level)
  # fewer than 5 top configurations per hyperparameter
  few <- which(size$n_top < 5 * length(unique(x$bounds$parameter)))
  for (i in few) {
    cat(
      "Note: ", if (by) paste0("[", size$level[i], "] "), "Only ", size$n_top[i],
      " top configuration", if (size$n_top[i] != 1) "s", ", so this is uncertain.\n", sep = ""
    )
  }
}

#' Check which configurations lie in a region
#'
#' The same as the method `$predict()` of [LearnerSubspace], for code that expects
#' `predict()`.
#'
#' @inheritParams coef.LearnerSubspace
#' @param newdata (`data.frame`, `data.table` or [TaskSubspace]) One row per
#'   configuration, on the original scale. See `$predict()` of [LearnerSubspace].
#' @return A `data.table` with the columns `inside` and `margin`, one row per row
#'   of `newdata`, and for [LearnerSubspaceDensity] also `density`. See `$predict()` of
#'   [LearnerSubspace].
#' @export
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
#' learner <- LearnerSubspaceBox$new()$train(task)
#' predict(learner, data.frame(cost = c(10, 0.001), gamma = c(0.1, 100)))
predict.LearnerSubspace <- function(object, newdata, ...) {
  check_unused(...)
  object$predict(newdata)
}
