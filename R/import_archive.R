# Building a TaskSubspace from 'bbotk' archives, without depending on 'bbotk':
# the methods only use fields of the objects.

#' @rdname as_task_subspace
#' @export
as_task_subspace.Archive <- function(x, target = NULL, direction = NULL, param_set = NULL,
                                     by = NULL, ...) {
  check_unused(...)
  import_archives(list(x), NULL, target, direction, param_set, by)
}

#' @rdname as_task_subspace
#' @export
as_task_subspace.OptimInstance <- function(x, target = NULL, direction = NULL, param_set = NULL,
                                           by = NULL, ...) {
  check_unused(...)
  import_archives(list(get_archive(x, "`x`")), NULL, target, direction, param_set, by)
}

#' @rdname as_task_subspace
#' @export
as_task_subspace.AutoTuner <- as_task_subspace.OptimInstance

#' @rdname as_task_subspace
#' @export
as_task_subspace.list <- function(x, target = NULL, direction = NULL, param_set = NULL,
                                  by = NULL, ...) {
  check_unused(...)
  names <- names(x)
  if (length(x) == 0) {
    stop("`x` is an empty list. Supply one archive per past task.", call. = FALSE)
  }
  if (is.null(names) || anyNA(names) || any(names == "") || anyDuplicated(names)) {
    stop(
      "Every element of the list needs its own name, which becomes the task name: ",
      "use `list(first = ..., second = ...)`.", call. = FALSE
    )
  }
  archives <- Map(get_archive, x, paste0("Element '", names, "'"))
  import_archives(archives, names, target, direction, param_set, by)
}

# For methods whose `...` must be empty. The arguments are not evaluated.
check_unused <- function(...) {
  if (...length() == 0) {
    return(invisible())
  }
  names <- names(substitute(list(...)))[-1]
  names <- names[nzchar(names)]
  if (length(names) == 0) {
    stop("Unused argument without a name. Check the arguments.", call. = FALSE)
  }
  stop(
    if (length(names) == 1) "Unused argument: " else "Unused arguments: ",
    paste0("`", names, "`", collapse = ", "), ".", call. = FALSE
  )
}

# the archive of an archive, a tuning instance or a trained AutoTuner
get_archive <- function(x, what) {
  if (inherits(x, "Archive")) {
    return(x)
  }
  if (!inherits(x, c("OptimInstance", "AutoTuner"))) {
    stop(
      what, " must be an archive, a tuning instance or an AutoTuner, not ", class(x)[1], ".",
      call. = FALSE
    )
  }
  archive <- x$archive
  if (!inherits(archive, "Archive")) {
    stop(
      what, " has no archive. Train the AutoTuner first and keep ",
      "`store_tuning_instance = TRUE`. After `resample()` or `benchmark()`, ",
      "this also needs `store_models = TRUE` there.", call. = FALSE
    )
  }
  archive
}

# `archives`: list of archives; `tasks`: their task names, or NULL for a single one
import_archives <- function(archives, tasks, target, direction, param_set, by) {
  checkmate::assert_string(target, null.ok = TRUE)
  checkmate::assert_string(by, null.ok = TRUE)
  checkmate::assert_choice(direction, c("maximize", "minimize"), null.ok = TRUE)
  if (!is.null(param_set)) {
    paradox::assert_param_set(param_set)
  }
  where <- if (is.null(tasks)) "the archive" else paste0("the archive '", tasks, "'")

  goals <- Map(archive_goal, archives, where, MoreArgs = list(target = target, direction = direction))
  goal <- goals[[1]]
  if (!all(vapply(goals, identical, logical(1), goal))) {
    stop(
      "The archives do not have the same target and direction: ",
      toString(unique(vapply(goals, function(g) paste0(g$target, " (", g$direction, ")"), ""))),
      ". Only results of the same measure can be combined.", call. = FALSE
    )
  }

  spaces <- lapply(archives, function(archive) archive$search_space)
  budgets <- lapply(spaces, budget_ids)
  if (!is.null(by)) {
    Map(check_by, spaces, where, MoreArgs = list(by = by))
  }
  param_set <- if (is.null(param_set)) {
    common_space(spaces, budgets, by)
  } else {
    drop_params(param_set, c(budget_ids(param_set), unlist(budgets), by))
  }
  ids <- param_set$ids()
  if (!is.null(tasks) && "task" %in% c(ids, goal$target, by)) {
    stop(
      "With a list of archives, the name 'task' is needed for the past tasks, but a ",
      "hyperparameter or measure is called so, too. Rename it in the search space.", call. = FALSE
    )
  }

  evals <- Map(archive_evals, archives, spaces, budgets, where,
    MoreArgs = list(ids = ids, target = goal$target, by = by))
  total <- sum(vapply(evals, function(e) e$total, numeric(1)))
  at_budget <- sum(vapply(evals, function(e) e$at_budget, numeric(1)))
  failed <- sum(vapply(evals, function(e) e$failed, numeric(1)))
  data <- data.table::rbindlist(lapply(evals, function(e) e$data), use.names = TRUE)
  if (!is.null(tasks)) {
    rows <- vapply(evals, function(e) nrow(e$data), integer(1))
    data.table::set(data, j = "task", value = rep(tasks, rows))
  }
  if (at_budget < total) {
    message(
      "Using ", at_budget, " of ", total, " evaluations, those with the highest budget (",
      paste0(if (!is.null(tasks)) paste0(tasks, ": "),
        vapply(evals, function(e) e$budget, ""), collapse = ", "),
      "). Lower budgets are not comparable."
    )
  }
  if (failed > 0) {
    message("Left out ", failed, " evaluation(s) with a missing or infinite target (failed runs).")
  }

  TaskSubspace$new(data, goal$target, goal$direction, param_set,
    task_col = if (!is.null(tasks)) "task", by = by)
}

# target and direction of one archive
archive_goal <- function(archive, where, target, direction) {
  codomain <- archive$codomain
  targets <- codomain$target_ids
  if (is.null(target)) {
    if (length(targets) > 1) {
      stop(
        "There are several measures in ", where, ": ", quote_names(targets), ". ",
        "Choose one with `target`.", call. = FALSE
      )
    }
    target <- targets
  } else if (!target %in% targets) {
    stop(
      "`target` '", target, "' is not a measure of ", where, ". It has ", quote_names(targets), ".",
      call. = FALSE
    )
  }
  # bbotk: 1 minimizes, -1 maximizes, 0 does neither
  if (!codomain$direction[[target]] %in% c(-1, 1)) {
    stop("'", target, "' is neither minimized nor maximized in ", where, ".", call. = FALSE)
  }
  found <- if (codomain$direction[[target]] == 1) "minimize" else "maximize"
  if (!is.null(direction) && direction != found) {
    stop(
      "`direction` is \"", direction, "\", but ", where, " says that '", target, "' is to be ",
      found, "d. Leave `direction` out.", call. = FALSE
    )
  }
  list(target = target, direction = found)
}

budget_ids <- function(space) {
  ids <- space$ids()
  ids[vapply(ids, function(id) "budget" %in% space$tags[[id]], logical(1))]
}

# `param_set` without the parameters `drop`
drop_params <- function(param_set, drop) {
  keep <- setdiff(param_set$ids(), drop)
  if (length(keep) == length(param_set$ids())) param_set else param_set$subset(keep)
}

check_by <- function(space, where, by) {
  if (!by %in% space$ids() || !space$class[[by]] %in% c("ParamFct", "ParamLgl")) {
    stop(
      "`by` must name a `p_fct()` or `p_lgl()` parameter of the search space, ",
      "but '", by, "' is not one in ", where, ".", call. = FALSE
    )
  }
}

# the hyperparameters to learn, if the user gave no `param_set`
common_space <- function(spaces, budgets, by) {
  spaces <- Map(function(space, budget) {
    if (learned_tag %in% unlist(space$tags)) {
      stop(
        "These runs were searched inside a learned region. Pass `param_set`: the original ",
        "search space. Otherwise the next region could never be wider than this one.",
        call. = FALSE
      )
    }
    custom <- space$has_extra_trafo || any(space$has_trafo_param & !space$is_logscale)
    if (custom) {
      stop(
        "The search space of the archive has its own transformation (`trafo` or `.extra_trafo`), ",
        "as learned search spaces do. Pass `param_set`: the original search space, ",
        "with the values that the learner receives.", call. = FALSE
      )
    }
    if (space$has_constraint || any(space$ids() %in% space$deps$id)) {
      stop(
        "The search space of the archive has a constraint or dependencies. Pass `param_set` ",
        "with the parameters to learn.", call. = FALSE
      )
    }
    drop_params(space, c(budget, by))
  }, spaces, budgets)

  other <- !spaces[[1]]$class %in% c("ParamDbl", "ParamInt")
  if (any(other)) {
    stop(
      "The search space has non-numeric parameter(s) ", quote_names(spaces[[1]]$ids()[other]), ". ",
      "Name one of them in `by`, or pass `param_set` with the numeric parameters only.",
      call. = FALSE
    )
  }
  describe <- function(space) {
    if (!all(space$class %in% c("ParamDbl", "ParamInt"))) {
      return(NULL)
    }
    spec <- scaling_spec(space)
    order <- order(spec$ids, method = "radix")
    lapply(spec, function(x) unname(x[order]))
  }
  first <- describe(spaces[[1]])
  if (!all(vapply(spaces, function(s) identical(describe(s), first), logical(1)))) {
    stop(
      "The archives have different search spaces (names, types, bounds or log scale). ",
      "Pass `param_set` with the search space to learn in.", call. = FALSE
    )
  }
  spaces[[1]]
}

# The usable evaluations of one archive as a table of original values, and counts
archive_evals <- function(archive, space, budget, where, ids, target, by) {
  # asynchronous archives also list queued, running and failed points
  data <- if (inherits(archive, "ArchiveAsync")) archive$finished_data else archive$data
  total <- nrow(data)
  if (total == 0) {
    stop("There are no finished evaluations in ", where, ". Tune first.", call. = FALSE)
  }

  # `x_domain` holds what was evaluated; recompute it if it was not stored
  x <- data[["x_domain"]]
  if (is.null(x)) {
    columns <- data.table::copy(data)[, space$ids(), with = FALSE]
    x <- paradox::Design$new(space, columns, remove_dupl = FALSE)$transpose()
  }

  keep <- rep(TRUE, total)
  highest <- character()
  for (id in budget) {
    value <- vapply(seq_len(total), function(i) {
      as.double(if (is.null(x[[i]][[id]])) data[[id]][i] else x[[i]][[id]])
    }, double(1))
    keep <- keep & value == max(value)
    highest <- c(highest, paste(id, "=", format(max(value))))
  }
  y <- data[[target]]
  ok <- keep & is.finite(y)
  if (!any(ok)) {
    stop(
      "All evaluations", if (length(budget) > 0) " with the highest budget", " in ", where,
      " have a missing or infinite target, so there is nothing to learn from. ",
      "If this is one of several archives, leave it out.", call. = FALSE
    )
  }
  x <- x[ok]

  columns <- lapply(ids, function(id) {
    values <- lapply(x, function(config) config[[id]])
    unset <- vapply(values, function(value) is.null(value) || identical(is.na(value), TRUE),
      logical(1))
    if (any(unset) && !all(unset)) {
      stop(
        "'", id, "' is not set in ", sum(unset), " of ", length(unset), " configurations of ",
        where, ", probably because it depends on another parameter. Leave it out of `param_set`.",
        call. = FALSE
      )
    }
    if (any(unset) || !all(lengths(values) == 1 & vapply(values, is.atomic, logical(1)))) {
      stop(
        "Parameter '", id, "' of `param_set` is not a single value in every evaluated ",
        "configuration (`x_domain`) of ", where, ". Use the names of the values that the ",
        "learner receives.", call. = FALSE
      )
    }
    unlist(values, use.names = FALSE)
  })
  names(columns) <- ids
  columns[[target]] <- y[ok]
  if (!is.null(by)) {
    columns[[by]] <- as.vector(data[[by]][ok])
  }

  list(
    data = data.table::as.data.table(columns), total = total, at_budget = sum(keep),
    failed = sum(keep) - sum(ok), budget = toString(highest)
  )
}
