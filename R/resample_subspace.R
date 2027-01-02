#' Check a learned region on tasks it has not seen
#'
#' @description
#' Does a region learned from past tasks help on a new one? To find out, each past
#' task is left out in turn: the region is learned from the other tasks and then
#' compared with what is known about the task that was left out. Only runs that
#' are already in the table are used, so nothing new is tuned.
#'
#' The main result is the **regret**: how far a few random configurations
#' typically stay behind the best known result of the task, where 0 means the
#' best known result and 1 the median configuration.
#'
#' @details
#' # How the regret is computed
#'
#' Think of trying `n_evals` runs of the held-out task, picked at random with
#' replacement, and keeping the best one. Its expected value is computed exactly,
#' so the result does not depend on chance. The regret is
#' `(max - expected best) / (max - median)`, where `max` and `median` are taken
#' over all runs of the held-out task. This does not depend on the unit of the
#' performance, and it is the same for minimising `1 - auc` as for maximising
#' `auc`. It can be larger than 1.
#'
#' `regret` picks only among the runs inside the region, `regret_full` among all
#' runs. Their difference is the `gain`: positive values mean that the region
#' helps.
#'
#' With the setting `density = "top_runs"`, the runs inside the region are not equally
#' likely. Half of the probability is spread evenly over them, the other half follows the
#' density that the learner draws from, see [LearnerSubspace]. Runs close to good
#' configurations of the other tasks are then picked more often. This takes longer with
#' very large tables (about 5 seconds for 40,000 runs and 20 tasks).
#'
#' For [LearnerSubspaceDensity] there is no region. All runs of the held-out task can be
#' picked: the share `explore` of the probability is spread evenly over them, and the rest
#' follows the density close to past top runs. `coverage` and `volume` are 1.
#'
#' This assumes that the past runs were spread over the search space more or less
#' at random, as with random search or a grid. Runs from Bayesian optimisation
#' crowd the good areas, which makes the full search space look better than it
#' is.
#'
#' # Missing values
#'
#' * No run of the held-out task is inside the region: `regret` and `gain` are
#'   `NA`, `regret_full` is not.
#' * The value of the `by` column did not occur in the other tasks: `regret`,
#'   `gain`, `coverage`, `volume` and `n_inside` are `NA`.
#' * At least half of the runs of the held-out task reach its best result, so the
#'   maximum equals the median: `regret`, `regret_full` and `gain` are `NA`,
#'   because tuning hardly matters there.
#'
#' In `summary()`, a task of the first two kinds counts as "no gain" (its regret
#' is set to `regret_full`), because it gives no evidence of a benefit. Tasks of
#' the third kind are left out of the regret and gain columns; `n_compared` is the
#' number of the remaining ones.
#'
#' Very small regions therefore look worse than they are: if few runs of a task are
#' inside, little is known about them.
#'
#' # Weights for past tasks
#'
#' Weights that the learner was trained with, for example from [task_similarity()], are not
#' used here: for every held-out task it is trained again, with equal weights for the other
#' tasks. The same holds for [tune_subspace()], also for the learner it returns.
#'
#' @param task ([TaskSubspace]) Past tuning runs with a task column and at least
#'   two past tasks.
#' @param learner ([LearnerSubspace]) Any learner of this package, for example
#'   [LearnerSubspaceBox]. It is copied and not changed.
#' @param folds (`integer(1)` or `NULL`) With `NULL`, one task is left out at a
#'   time. With a number between 2 and the number of tasks, the tasks are split
#'   at random into that many groups and one group is left out at a time. This is
#'   faster with many tasks. Use [set.seed()] to get the same groups again.
#' @param n_evals (`integer()`) Number of random configurations tried on the new
#'   task. Several values can be given.
#' @return A `ResampleSubspace` object, a list with
#'   * `results`, a `data.table` with one row per held-out task, value of the
#'     `by` column (if there is one) and `n_evals`. Columns: `task`, `level` (the
#'     value of the `by` column as text, only if there is one), `n_evals`,
#'     `regret`, `regret_full`, `gain`, `coverage` (share of the best
#'     configurations of the held-out task, as chosen by the learner's
#'     `top_frac`, that are inside the region), `volume` (size of the region as a
#'     share of the search space), `n_runs` and `n_inside` (runs of the held-out
#'     task, and those inside the region).
#'   * `folds`, the group in which each task was left out, named by task.
#'   * `learner`, an untrained copy of the learner.
#'
#'   `summary()` returns a `data.table` with one row per `n_evals` (and per
#'   `level`, if there is a `by` column): the number of tasks (`n_tasks`, and `n_compared` without those on which
#'   tuning hardly matters), median and mean of `regret` and `regret_full`,
#'   the median `gain` with a 95% interval (`gain_lower`, `gain_upper`; `NA`
#'   with fewer than 6 tasks), `share_gain` (share of tasks with a gain above 0),
#'   mean `coverage` and `volume`, and `n_no_estimate` (tasks without a regret
#'   or gain of their own).
#' @seealso [tune_subspace()] to choose between shapes and settings,
#'   [autoplot.ResampleSubspace] to plot the result.
#'   `vignette("choose-a-region", package = "spacefinder")` explains how to read it.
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
#' set.seed(1)
#' res <- resample_subspace(task, LearnerSubspaceBox$new(), folds = 4, n_evals = c(5, 20))
#' res
#' summary(res)
#' head(res$results)
resample_subspace <- function(task, learner, folds = NULL, n_evals = 5) {
  check_resample_task(task)
  check_learner(learner)
  checkmate::assert_integerish(n_evals, lower = 1, min.len = 1, any.missing = FALSE)
  n_evals <- sort(unique(as.integer(n_evals)))
  prep <- prepare_resample(task, folds)
  learner <- untrained_copy(learner)
  top_frac <- learner$param_set$values$top_frac
  models <- train_folds(prep, learner)
  results <- evaluate_models(prep, models, n_evals, top_rows(prep, top_frac))
  structure(
    list(results = results, folds = prep$folds, learner = learner),
    class = "ResampleSubspace"
  )
}

#' @rdname resample_subspace
#' @param object,x A result of `resample_subspace()`.
#' @param ... Must be empty for `summary()`; `print()` ignores it.
#' @export
summary.ResampleSubspace <- function(object, ...) {
  check_unused(...)
  results <- object$results
  keys <- c(intersect("level", names(results)), "n_evals")
  groups <- unique(results[, keys, with = FALSE])
  data.table::setorderv(groups, keys)
  rows <- lapply(seq_len(nrow(groups)), function(i) {
    keep <- rep(TRUE, nrow(results))
    for (key in keys) {
      keep <- keep & results[[key]] == groups[[key]][i]
    }
    summarise_tasks(results[keep, ])
  })
  cbind(groups, data.table::rbindlist(rows))
}

#' @rdname resample_subspace
#' @export
print.ResampleSubspace <- function(x, ...) {
  folds <- x$folds
  n_tasks <- length(folds)
  cat(
    "<ResampleSubspace>",
    paste("* Learner:", class(x$learner)[1]),
    if (max(folds) == n_tasks) {
      paste("*", n_tasks, "tasks, one left out at a time")
    } else {
      paste("*", n_tasks, "tasks, left out in", max(folds), "groups")
    },
    "* regret: 0 = best known result, 1 = median configuration",
    "* Median over held-out tasks:",
    sep = "\n"
  )
  table <- summary(x)
  ignored <- max(table$n_tasks - table$n_compared)
  if (ignored > 0) {
    cat("  (without ", ignored, " on which tuning hardly matters)\n", sep = "")
  }
  shown <- setdiff(names(table), setdiff(summary_columns,
    c("median_regret", "median_regret_full", "median_gain")))
  table <- table[, shown, with = FALSE]
  print(table, row.names = FALSE, class = FALSE, digits = 2)
  cat("Use `summary()` for intervals, coverage and volume.\n")
  invisible(x)
}

#' Choose the shape and settings of a region
#'
#' @description
#' Tries several learners and settings with [resample_subspace()] and keeps the
#' one with the smallest mean **regret**, that is, the one whose region lets a
#' few random configurations come closest to the best known result on tasks it
#' has not seen (0 = best known result, 1 = median configuration).
#'
#' @details
#' All combinations of the learners, `top_frac`, `max_outlier_frac` and `density` are
#' compared on the same groups of held-out tasks. Missing values are treated as
#' in `summary()` of [resample_subspace()]: a held-out task with no run inside the
#' region counts as "no gain", and tasks on which tuning hardly matters are left
#' out. If two combinations have the same mean regret, the one with the larger
#' mean volume wins, then the one that was tried first.
#'
#' With a `by` column, the values of a task are averaged first, so that every
#' task counts once.
#'
#' Read the result with care:
#'
#' * There is always a winner, even if no region helps. The gain of the winner is
#'   too optimistic, because it was chosen for being the best of several. The more
#'   combinations you try, the stronger this effect. If the interval of the gain
#'   contains 0, there is no clear benefit over the whole search space, and the
#'   printed output says so.
#' * Differences between settings are often smaller than their uncertainty. Look
#'   at the intervals of the gain.
#' * The calculation assumes that past runs were spread over the search space more
#'   or less at random. Runs from Bayesian optimisation crowd the good areas,
#'   which makes the full search space look better than it is.
#' * Very small regions look worse than they are, see [resample_subspace()].
#'
#' A learner without `max_outlier_frac` and `density`, that is, [LearnerSubspaceDensity], is
#' tried once per value of `top_frac`, whatever values are given for the other two.
#'
#' If a learner was trained with weights for past tasks, they are not used, see
#' [resample_subspace()]. The learner in the result can be trained again with weights.
#'
#' @seealso [resample_subspace()] for the check behind it,
#'   [autoplot.ResampleSubspace] to plot the result.
#' @inheritParams resample_subspace
#' @param learners A learner or a list of learners, for example to compare
#'   shapes. The names of the list appear in the column `learner`; without names,
#'   the class without "LearnerSubspace" is used.
#' @param top_frac,max_outlier_frac (`numeric()` or `NULL`) Values to try for
#'   each learner, see [LearnerSubspace]. With `NULL`, each learner keeps its own
#'   value. All other settings of a learner are kept.
#' @param density (`character()` or `NULL`) Likewise: `"uniform"`, `"top_runs"` or both.
#'   It changes only how configurations are drawn, not the region. Its regret therefore
#'   applies to `$as_sampler()` and `$as_design()`, not to `$as_search_space()`.
#' @param n_evals (`integer(1)`) Number of random configurations tried on the new
#'   task.
#' @return A `TuneSubspace` object, a list with
#'   * `results`, a `data.table` with one row per combination, best first:
#'     `learner` (the name from `learners`), `shape` (`"box"`, `"ellipsoid"` or
#'     `"parallelotope"`, as in [coef.LearnerSubspace], or `"density"`), `top_frac`,
#'     `max_outlier_frac`, `density` (both `NA` for [LearnerSubspaceDensity]), `explore`
#'     (`NA` for the other learners), `mean_regret`, `median_regret`,
#'     `mean_regret_full` (mean regret in the whole search space), `median_gain`
#'     with its 95% interval `gain_lower` and `gain_upper`, and mean `coverage`
#'     and `volume`.
#'   * `best`, its first row.
#'   * `learner`, the best learner, trained on **all** tasks and ready to use.
#'   * `n_evals`, as given.
#'   * `folds`, the group in which each task was left out, named by task.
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
#' set.seed(1)
#' tuned <- tune_subspace(task, LearnerSubspaceBox$new(),
#'   max_outlier_frac = c(0.1, 0.2), folds = 4)
#' tuned
#' tuned$learner$as_search_space()
#'
#' # is a region better than weighted draws from the whole search space?
#' tune_subspace(task, list(LearnerSubspaceBox$new(), LearnerSubspaceDensity$new()),
#'   folds = 4)
tune_subspace <- function(task, learners, top_frac = NULL, max_outlier_frac = NULL,
                          density = NULL, folds = NULL, n_evals = 5) {
  check_resample_task(task)
  learners <- name_learners(learners)
  checkmate::assert_numeric(top_frac, min.len = 1, any.missing = FALSE, null.ok = TRUE)
  checkmate::assert_numeric(max_outlier_frac, min.len = 1, any.missing = FALSE, null.ok = TRUE)
  checkmate::assert_character(density, min.len = 1, any.missing = FALSE, null.ok = TRUE)
  n_evals <- checkmate::assert_count(n_evals, positive = TRUE, coerce = TRUE)
  # also if no learner has these settings
  for (value in max_outlier_frac) {
    check_common_settings(list(max_outlier_frac = value), "max_outlier_frac")
  }
  for (value in density) {
    check_common_settings(list(density = value), character())
  }

  # all settings are checked before the first training
  candidates <- list()
  for (label in names(learners)) {
    own <- learners[[label]]$param_set$values
    ids <- learners[[label]]$param_set$ids()
    limits <- if (is.null(max_outlier_frac)) own$max_outlier_frac else unique(max_outlier_frac)
    densities <- if (is.null(density)) density_setting(own) else unique(density)
    # a learner without region has neither of these settings
    if (!"max_outlier_frac" %in% ids) limits <- NA_real_
    if ("explore" %in% ids) densities <- NA_character_
    # `density` varies fastest, see below
    grid <- expand.grid(
      density = densities,
      max_outlier_frac = limits,
      top_frac = if (is.null(top_frac)) own$top_frac else unique(top_frac),
      stringsAsFactors = FALSE
    )
    for (i in seq_len(nrow(grid))) {
      learner <- untrained_copy(learners[[label]])
      values <- learner$param_set$values
      values$top_frac <- grid$top_frac[i]
      if ("max_outlier_frac" %in% ids) values$max_outlier_frac <- grid$max_outlier_frac[i]
      if (!is.null(density) && !is.na(grid$density[i])) values$density <- grid$density[i]
      check_common_settings(values,
        intersect(c("top_frac", "max_outlier_frac", "min_width", "explore"), ids))
      learner$param_set$values <- values
      candidates <- c(candidates, list(list(
        label = label, learner = learner, density = grid$density[i],
        max_outlier_frac = grid$max_outlier_frac[i],
        # the first candidate with the same regions
        region = length(candidates) + 1 - (i - 1) %% length(densities)
      )))
    }
  }

  prep <- prepare_resample(task, folds)
  # the best configurations depend on `top_frac` only, so they are found once
  fracs <- vapply(candidates, function(x) x$learner$param_set$values$top_frac, numeric(1))
  tops <- lapply(unique(fracs), function(frac) top_rows(prep, frac))
  # the regions do not depend on the density, so they are learned once for all densities
  regions <- vapply(candidates, function(x) x$region, numeric(1))
  densities <- vapply(candidates, function(x) x$density, character(1))
  rows <- vector("list", length(candidates))
  for (i in seq_along(candidates)) {
    if (regions[i] == i) {
      same <- which(regions == i)
      # a model with the density also contains everything for even draws
      fullest <- same[which.max(densities[same] %in% "top_runs")]
      models <- train_folds(prep, candidates[[fullest]]$learner)
    }
    used <- if (densities[i] %in% "uniform") lapply(models, without_kernels) else models
    evaluated <- evaluate_models(prep, used, n_evals, tops[[match(fracs[i], unique(fracs))]])
    overall <- summarise_tasks(average_by_task(evaluated))
    rows[[i]] <- data.table::data.table(
      learner = candidates[[i]]$label,
      shape = if (is.null(models[[1]]$explore)) models[[1]]$regions[[1]]$shape else "density",
      top_frac = fracs[i],
      max_outlier_frac = candidates[[i]]$max_outlier_frac,
      density = densities[i],
      explore = if (is.null(models[[1]]$explore)) NA_real_ else models[[1]]$explore,
      overall[, c("mean_regret", "median_regret"), with = FALSE],
      mean_regret_full = overall$mean_regret_full,
      overall[, c("median_gain", "gain_lower", "gain_upper", "coverage", "volume"), with = FALSE]
    )
  }
  results <- data.table::rbindlist(rows)
  if (all(is.na(results$mean_regret))) {
    stop(
      "Nothing to choose from: in every task, at least half of the runs reach the best ",
      "result (the maximum equals the median). Check the target column.", call. = FALSE
    )
  }
  # order() is stable, so the first of two equal combinations stays first
  ranked <- order(results$mean_regret, -results$volume)
  results <- results[ranked, ]
  learner <- candidates[[ranked[1]]]$learner
  learner$train(task)
  structure(
    list(
      results = results, best = results[1L, ], learner = learner,
      n_evals = n_evals, folds = prep$folds
    ),
    class = "TuneSubspace"
  )
}

#' @rdname tune_subspace
#' @param object,x A result of `tune_subspace()`.
#' @param ... Must be empty for `summary()`; `print()` ignores it.
#' @export
summary.TuneSubspace <- function(object, ...) {
  check_unused(...)
  data.table::copy(object$results)
}

#' @rdname tune_subspace
#' @export
print.TuneSubspace <- function(x, ...) {
  # the density is shown only if it is not the default everywhere
  drawn <- any(x$results$density %in% "top_runs")
  # the shape is shown only if the labels do not already say it
  named <- any(tolower(x$results$learner) != x$results$shape)
  best <- c(
    top_frac = format(x$best$top_frac),
    # a learner without region has neither
    max_outlier_frac = if (!is.na(x$best$max_outlier_frac)) format(x$best$max_outlier_frac),
    density = if (drawn && !is.na(x$best$density)) paste0("\"", x$best$density, "\""),
    explore = if (!is.na(x$best$explore)) format(x$best$explore)
  )
  best <- paste(names(best), "=", best)
  last <- length(best)
  if (last > 1) best <- c(toString(best[-last]), best[last])
  cat(
    "<TuneSubspace>",
    "* regret: 0 = best known result, 1 = median configuration",
    paste0("* n_evals = ", x$n_evals, " (random configurations per held-out task)"),
    paste0(
      "* Best: ", x$best$learner, " with ", paste(best, collapse = " and "),
      " (mean regret ", format(x$best$mean_regret, digits = 2), ", whole search space ",
      format(x$best$mean_regret_full, digits = 2), ")"
    ),
    paste("*", describe_gain(x$best)),
    paste("*", nrow(x$results), "combination(s) tried, best first:"),
    sep = "\n"
  )
  shown <- c("learner", if (named) "shape", "top_frac", "max_outlier_frac",
    if (drawn) "density", if (!all(is.na(x$results$explore))) "explore", "mean_regret",
    if (!drawn) "median_regret", "volume")
  table <- x$results[seq_len(min(5, nrow(x$results))), shown, with = FALSE]
  print(table, row.names = FALSE, class = FALSE, digits = 2)
  cat("`$learner` is the best one, trained on all tasks.\n")
  invisible(x)
}

# the gain of the best combination in words; `best` is one row of the results
describe_gain <- function(best) {
  number <- function(x) format(round(x, 3), nsmall = 3)
  text <- paste("Median gain over the whole search space:", number(best$median_gain))
  if (is.na(best$gain_lower)) {
    return(paste0(text, ". Too few tasks to say how certain this is."))
  }
  paste0(
    text, " (95% interval ", number(best$gain_lower), " to ", number(best$gain_upper), ")",
    if (best$gain_lower <= 0) ". This is no clear benefit."
  )
}

summary_columns <- c(
  "n_tasks", "n_compared", "median_regret", "median_regret_full", "mean_regret",
  "mean_regret_full", "median_gain", "gain_lower", "gain_upper", "share_gain", "coverage",
  "volume", "n_no_estimate"
)

check_resample_task <- function(task) {
  if (!inherits(task, "TaskSubspace")) {
    stop(
      "`task` must be a TaskSubspace, not ", class(task)[1], ". ",
      "Create one with `as_task_subspace()`.", call. = FALSE
    )
  }
  if (is.null(task$task_col)) {
    stop(
      "`task` has no task column, so no task can be left out. ",
      "Set `task_col` in `as_task_subspace()`.", call. = FALSE
    )
  }
  if (length(task$task_names) < 2) {
    stop(
      "`task` has only one past task. Leaving one out needs at least 2 past tasks.",
      call. = FALSE
    )
  }
}

check_learner <- function(learner) {
  if (!inherits(learner, "LearnerSubspace")) {
    stop(
      "`learner` must be a learner of this package, such as `LearnerSubspaceBox$new()`, not ",
      class(learner)[1], ".", call. = FALSE
    )
  }
  check_version(learner$.__enclos_env__$private)
}

# a named list of learners with unique names
name_learners <- function(learners) {
  if (inherits(learners, "LearnerSubspace")) {
    learners <- list(learners)
  }
  if (!is.list(learners) || length(learners) == 0) {
    stop("`learners` must be a learner or a non-empty list of learners.", call. = FALSE)
  }
  lapply(learners, check_learner)
  names <- names(learners)
  if (is.null(names)) {
    names <- character(length(learners))
  }
  empty <- is.na(names) | names == ""
  names[empty] <- vapply(
    learners[empty], function(x) sub("^LearnerSubspace", "", class(x)[1]), character(1)
  )
  names(learners) <- make.unique(names, sep = " ")
  learners
}

untrained_copy <- function(learner) {
  copy <- learner$clone(deep = TRUE)
  private <- copy$.__enclos_env__$private
  private$.model <- NULL
  copy
}

# Everything that does not depend on the learner
prepare_resample <- function(task, folds) {
  data <- task$data
  names <- task$task_names
  n <- length(names)
  if (is.null(folds)) {
    fold <- seq_len(n)
  } else {
    if (!checkmate::test_int(folds, lower = 2, upper = n)) {
      stop(
        "`folds` must be `NULL` or a whole number from 2 to the number of tasks (", n, ").",
        call. = FALSE
      )
    }
    fold <- sample(rep_len(seq_len(folds), n))
  }
  names(fold) <- names

  score <- as.double(data[[task$target]])
  if (task$direction == "minimize") {
    score <- -score
  }
  task_code <- group_codes(data, task$task_col)
  level_code <- group_codes(data, task$by)
  # one group per held-out task and value of `by`
  groups <- split(seq_along(score), list(level_code, task_code), drop = TRUE, lex.order = FALSE)
  groups <- lapply(unname(groups), function(rows) {
    list(rows = rows, task = task_code[rows[1]], level = level_code[rows[1]])
  })

  param_set <- task$param_set
  training <- lapply(seq_len(max(fold)), function(k) {
    keep <- which(!task_code %in% which(fold == k))
    TaskSubspace$new(
      data[keep, ], task$target, task$direction, param_set, task$task_col, task$by
    )
  })
  list(
    data = data, target = task$target, direction = task$direction, task_col = task$task_col,
    by = task$by, levels = task$levels, names = names, folds = fold,
    u = to_unit(data, scaling_spec(param_set)), score = score, groups = groups,
    training = training
  )
}

# Are the rows among the best of their task (and value of `by`)? The groups do not
# depend on each other, so this is the same for a held-out task on its own.
top_rows <- function(prep, top_frac) {
  selected <- select_top(
    prep$data, prep$target, prep$direction, prep$task_col, prep$by, top_frac
  )
  top <- logical(nrow(prep$data))
  top[selected$rows] <- TRUE
  top
}

# One model per group of held-out tasks. `learner` stays untrained.
train_folds <- function(prep, learner) {
  lapply(prep$training, function(task) {
    learner$train(task)
    model <- learner_model(learner)
    private <- learner$.__enclos_env__$private
    private$.model <- NULL
    model
  })
}

without_kernels <- function(model) {
  model$kernels <- NULL
  model
}

evaluate_models <- function(prep, models, n_evals, top) {
  rows <- lapply(prep$groups, function(group) {
    model <- models[[prep$folds[[group$task]]]]
    level <- if (is.null(prep$by)) 1L else match(prep$levels[group$level], model$levels)
    y <- prep$score[group$rows]
    coverage <- volume <- NA_real_
    n_inside <- NA_integer_
    inside <- logical(length(y))
    weight <- NULL
    if (!is.na(level)) {
      region <- model$regions[[level]]
      u <- prep$u[group$rows, , drop = FALSE]
      inside <- search_margin(region, u)$inside
      if (!is.null(model$explore) && any(inside)) {
        weight <- mix_weight(
          close_density(model, level, u[inside, , drop = FALSE]), model$explore
        )
      } else if (!is.null(model$kernels) && any(inside)) {
        weight <- draw_weight(region, model$kernels[[level]], u[inside, , drop = FALSE])
      }
      coverage <- mean(inside[top[group$rows]])
      volume <- model$volume[[level]]
      n_inside <- sum(inside)
    }
    regret_full <- normalised_regret(y, y, n_evals)
    regret <- normalised_regret(y[inside], y, n_evals, weight)
    out <- data.table::data.table(
      task = prep$names[group$task], n_evals = n_evals,
      regret = regret, regret_full = regret_full, gain = regret_full - regret,
      coverage = coverage, volume = volume, n_runs = length(y), n_inside = n_inside
    )
    if (!is.null(prep$by)) {
      data.table::set(out, j = "level", value = prep$levels[group$level])
      data.table::setcolorder(out, c("task", "level"))
    }
    out
  })
  data.table::rbindlist(rows)
}

# Expected largest of `k` draws with replacement from `y`, one value per `k`. Without
# `weight`, all values are equally likely.
expected_best <- function(y, k, weight = NULL) {
  n <- length(y)
  if (is.null(weight)) {
    y <- sort(y)
    share <- 0:n / n
  } else {
    sorted <- order(y)
    y <- y[sorted]
    share <- cumsum(c(0, weight[sorted]))
    share <- share / share[n + 1]
  }
  vapply(k, function(k) sum(y * diff(share^k)), numeric(1))
}

# (max - expected best of the candidates) / (max - median), where max and median
# are those of all runs. NA without candidates or if max equals median.
normalised_regret <- function(candidates, all, k, weight = NULL) {
  best <- max(all)
  spread <- best - stats::median(all)
  # equal values can differ in the last bits
  if (length(candidates) == 0 || spread <= 1e-12 * max(abs(all))) {
    return(rep(NA_real_, length(k)))
  }
  # computed from the distances to the best, so that it is exactly 0 if all
  # candidates are the best
  -expected_best(candidates - best, k, weight) / spread
}

# A 95% interval for the median from order statistics (sign test), NA if there
# are too few values
median_interval <- function(x, level = 0.95) {
  n <- length(x)
  rank <- if (n > 0) stats::qbinom((1 - level) / 2, n, 0.5) else 0
  if (rank < 1) {
    return(c(NA_real_, NA_real_))
  }
  sort(x)[c(rank, n - rank + 1)]
}

# a task without an estimate, but with something to gain, counts as "no gain"
fill_no_gain <- function(results) {
  regret <- results$regret
  none <- is.na(regret)
  regret[none] <- results$regret_full[none]
  regret
}

# one row of `summary()` from one row per task
summarise_tasks <- function(results) {
  counted <- !is.na(results$regret_full)
  regret <- fill_no_gain(results)[counted]
  full <- results$regret_full[counted]
  gain <- full - regret
  mean_of <- function(x) {
    x <- x[!is.na(x)]
    if (length(x) > 0) mean(x) else NA_real_
  }
  median_of <- function(x) as.double(stats::median(x))
  interval <- median_interval(gain)
  data.table::data.table(
    n_tasks = nrow(results),
    n_compared = sum(counted),
    median_regret = median_of(regret),
    median_regret_full = median_of(full),
    mean_regret = mean_of(regret),
    mean_regret_full = mean_of(full),
    median_gain = median_of(gain),
    gain_lower = interval[1],
    gain_upper = interval[2],
    share_gain = mean_of(gain > 0),
    coverage = mean_of(results$coverage),
    volume = mean_of(results$volume),
    n_no_estimate = sum(is.na(results$gain))
  )
}

# one row per task: the mean over the values of `by`, after "no gain" is filled in
average_by_task <- function(results) {
  regret <- fill_no_gain(results)
  mean_of <- function(x) {
    x <- x[!is.na(x)]
    if (length(x) > 0) mean(x) else NA_real_
  }
  per_task <- function(x) {
    unname(vapply(split(x, results$task), mean_of, numeric(1)))
  }
  regret <- per_task(regret)
  full <- per_task(results$regret_full)
  data.table::data.table(
    regret = regret, regret_full = full, gain = full - regret,
    coverage = per_task(results$coverage), volume = per_task(results$volume)
  )
}
