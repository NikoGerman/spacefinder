#' Past tuning results to learn a search region from
#'
#' @description
#' A `TaskSubspace` holds the results of past tuning runs together with what is
#' needed to learn from them: the performance column and its direction, the
#' search space, and optionally a column that identifies the task of each run
#' and a categorical column that splits the data into separate regions.
#'
#' The data are copied at construction and every input is checked there. The
#' object cannot be changed afterwards.
#'
#' @return A `TaskSubspace` object.
#' @seealso [as_task_subspace()], which creates it, also from 'mlr3' tuning.
#'   [LearnerSubspace] learns a region from it.
#' @importFrom R6 R6Class
#' @export
#' @examples
#' task <- TaskSubspace$new(
#'   benchmark_data,
#'   target = "auc",
#'   direction = "maximize",
#'   param_set = paradox::ps(
#'     learning_rate = paradox::p_dbl(1e-5, 1, logscale = TRUE),
#'     max_depth = paradox::p_int(1, 20)
#'   ),
#'   task_col = "task",
#'   by = "optimizer"
#' )
#' task
#' head(task$top(0.1))
TaskSubspace <- R6::R6Class("TaskSubspace",
  public = list(
    #' @description
    #' Create a task from a table of past tuning runs.
    #' @param data (`data.frame` or `data.table`) One row per evaluated
    #'   configuration and one column per hyperparameter in `param_set`, on the
    #'   original scale (not logged). Further columns are kept. It must have at
    #'   least one row and no column named `.weight`, `.row`, `.task` or `.level`.
    #' @param target (`character(1)`) Numeric column with the performance of each
    #'   configuration. All values must be finite, so remove failed runs first.
    #' @param direction (`character(1)`) `"maximize"` or `"minimize"`. There is
    #'   no default.
    #' @param param_set (`ParamSet`) Bounded `paradox::p_dbl()` and
    #'   `paradox::p_int()` parameters, optionally with `logscale = TRUE`. All
    #'   values in `data` must lie within the bounds.
    #' @param task_col (`character(1)` or `NULL`) Character, factor or integer
    #'   column that identifies the past task of each row. With `NULL`, all rows
    #'   belong to one task.
    #' @param by (`character(1)` or `NULL`) Character, factor or logical column.
    #'   One region is learned for each of its values.
    initialize = function(data, target, direction, param_set, task_col = NULL, by = NULL) {
      if (missing(direction)) {
        stop_direction()
      }
      checkmate::assert_data_frame(data)
      # converted first, because this splits matrix columns into several columns
      data <- data.table::copy(data.table::as.data.table(data))
      if (nrow(data) == 0) {
        stop("`data` has no rows. Supply at least one evaluated configuration.", call. = FALSE)
      }
      if (anyDuplicated(names(data))) {
        stop("`data` has duplicated column names. Rename them.", call. = FALSE)
      }
      reserved <- intersect(c(".weight", ".row", ".task", ".level"), names(data))
      if (length(reserved) > 0) {
        stop(
          "`data` has column(s) ", quote_names(reserved), ". ",
          "These names are used for results of this package. Rename the column(s).", call. = FALSE
        )
      }
      checkmate::assert_string(target)
      if (!checkmate::test_choice(direction, c("maximize", "minimize"))) {
        stop_direction()
      }
      spec <- scaling_spec(param_set)
      checkmate::assert_string(task_col, null.ok = TRUE)
      checkmate::assert_string(by, null.ok = TRUE)

      roles <- c(target, task_col, by, spec$ids)
      if (anyDuplicated(roles)) {
        stop(
          "Column(s) with more than one role: ", quote_names(unique(roles[duplicated(roles)])),
          ". `target`, `task_col`, `by` and the parameters in `param_set` must all differ.",
          call. = FALSE
        )
      }
      absent <- setdiff(c(target, task_col, by), names(data))
      if (length(absent) > 0) {
        stop(
          "Missing column(s) in the data: ", quote_names(absent), ". ",
          "Check `target`, `task_col` and `by`.", call. = FALSE
        )
      }
      check_target(data[[target]], target)
      if (!is.null(task_col)) {
        x <- data[[task_col]]
        check_group(x, task_col, is.integer(x), "integer")
      }
      if (!is.null(by)) {
        x <- data[[by]]
        check_group(x, by, is.logical(x), "logical")
      }
      # fails early on unusable hyperparameter values
      to_unit(data, spec)

      private$.data <- data
      private$.target <- target
      private$.direction <- direction
      private$.param_set <- param_set$clone(deep = TRUE)
      private$.task_col <- task_col
      private$.by <- by
    },

    #' @description
    #' The best configurations of each task, and of each value of `by`.
    #'
    #' From a group of `n` rows, the best `max(1, ceiling(top_frac * n))` are
    #' kept. Rows with equal results at this cut-off are either all kept or all
    #' left out, whichever comes closer to this number, so the result does not
    #' depend on the row order. The rows with the best result always stay. If
    #' many rows share it, the result is larger than `top_frac` suggests.
    #' @param top_frac (`numeric(1)`) Share of each group to keep, in (0, 1].
    #' @return A `data.table` with the selected rows in their original order, all
    #'   columns of the data and a column `.weight`. Within each value of `by`
    #'   (or overall without `by`), the weights sum to 1 and every task that has
    #'   rows there has the same total weight.
    top = function(top_frac = 0.1) {
      selected <- select_top(
        private$.data, private$.target, private$.direction,
        private$.task_col, private$.by, top_frac
      )
      # a bare symbol: data.table would look up `selected$rows` among the columns
      rows <- selected$rows
      out <- data.table::copy(private$.data[rows, ])
      data.table::set(out, j = ".weight", value = selected$weight)
      out
    },

    #' @description
    #' Print a short summary.
    #' @param ... Ignored.
    #' @return The task, invisibly.
    print = function(...) {
      tasks <- if (is.null(private$.task_col)) {
        "1 (no `task_col`)"
      } else {
        paste0(length(self$task_names), " (column '", private$.task_col, "')")
      }
      cat(
        "<TaskSubspace>",
        paste("* Configurations:", self$n_configs),
        paste("* Tasks:", tasks),
        paste("* Hyperparameters:", toString(self$param_names)),
        paste0("* Target: ", private$.target, " (", private$.direction, ")"),
        sep = "\n"
      )
      if (!is.null(private$.by)) {
        cat("* By: ", private$.by, " (", toString(self$levels), ")\n", sep = "")
      }
      invisible(self)
    }
  ),

  active = list(
    #' @field data (`data.table`) A copy of the data, so that changing it by
    #'   reference leaves the task unchanged. Read-only.
    data = function(value) {
      if (!missing(value)) stop_read_only("data")
      data.table::copy(private$.data)
    },
    #' @field param_set (`ParamSet`) A clone of the search space. Read-only.
    param_set = function(value) {
      if (!missing(value)) stop_read_only("param_set")
      private$.param_set$clone(deep = TRUE)
    },
    #' @field target (`character(1)`) Name of the performance column. Read-only.
    target = function(value) {
      if (!missing(value)) stop_read_only("target")
      private$.target
    },
    #' @field direction (`character(1)`) `"maximize"` or `"minimize"`.
    #'   Read-only.
    direction = function(value) {
      if (!missing(value)) stop_read_only("direction")
      private$.direction
    },
    #' @field task_col (`character(1)` or `NULL`) Name of the task column.
    #'   Read-only.
    task_col = function(value) {
      if (!missing(value)) stop_read_only("task_col")
      private$.task_col
    },
    #' @field by (`character(1)` or `NULL`) Name of the categorical column.
    #'   Read-only.
    by = function(value) {
      if (!missing(value)) stop_read_only("by")
      private$.by
    },
    #' @field param_names (`character()`) Names of the hyperparameters.
    #'   Read-only.
    param_names = function(value) {
      if (!missing(value)) stop_read_only("param_names")
      private$.param_set$ids()
    },
    #' @field task_names (`character()` or `NULL`) The tasks in the data, `NULL`
    #'   without `task_col`. Factors keep the order of their levels, other
    #'   columns are sorted. Read-only.
    task_names = function(value) {
      if (!missing(value)) stop_read_only("task_names")
      if (!is.null(private$.task_col)) group_names(private$.data[[private$.task_col]])
    },
    #' @field levels (`character()` or `NULL`) The values of `by` in the data,
    #'   ordered like `task_names`, or `NULL` without `by`. Read-only.
    levels = function(value) {
      if (!missing(value)) stop_read_only("levels")
      if (!is.null(private$.by)) group_names(private$.data[[private$.by]])
    },
    #' @field n_configs (`integer(1)`) Number of rows in the data. Read-only.
    n_configs = function(value) {
      if (!missing(value)) stop_read_only("n_configs")
      nrow(private$.data)
    }
  ),

  private = list(
    .data = NULL,
    .target = NULL,
    .direction = NULL,
    .param_set = NULL,
    .task_col = NULL,
    .by = NULL
  )
)

stop_direction <- function() {
  stop(
    "`direction` must be \"maximize\" (higher `target` is better, e.g. accuracy) ",
    "or \"minimize\" (lower is better, e.g. an error). There is no default.",
    call. = FALSE
  )
}

stop_read_only <- function(field, hint = "Create a new TaskSubspace to change it.") {
  stop("`", field, "` is read-only. ", hint, call. = FALSE)
}

check_target <- function(value, column) {
  fail <- function(...) stop("Target column '", column, "' ", ..., call. = FALSE)
  if (anyNA(value)) {
    fail(
      "is missing in ", sum(is.na(value)), " of ", length(value), " rows. ",
      "Remove these rows, which are usually failed runs."
    )
  }
  if (inherits(value, "integer64")) {
    fail("is an integer64 column. Convert it with `as.numeric()`.")
  }
  if (!is.numeric(value)) {
    fail("must be numeric, not ", class(value)[1], ".")
  }
  if (!all(is.finite(value))) {
    fail("has ", sum(!is.finite(value)), " infinite value(s). Remove these rows.")
  }
}

# `task_col` and `by`: character, factor or one further type
check_group <- function(value, column, has_type, type) {
  fail <- function(...) stop("Column '", column, "' ", ..., call. = FALSE)
  if (!is.character(value) && !is.factor(value) && !has_type) {
    fail("must be character, factor or ", type, ", not ", class(value)[1], ". Convert it first.")
  }
  # as.character() also finds an NA that is a factor level; read.csv() turns
  # missing text into ""
  text <- as.character(value)
  missing_values <- sum(is.na(text) | text == "", na.rm = TRUE)
  if (missing_values > 0) {
    fail("has ", missing_values, " missing or empty value(s). Remove these rows or fill them in.")
  }
}

# values present in `x`, independent of row order and locale
group_names <- function(x) {
  if (is.factor(x)) {
    levels(droplevels(x))
  } else {
    as_names(sort(unique(x), method = "radix"))
  }
}

# as.character() would turn the number 100000 into "1e+05"
as_names <- function(x) {
  if (!is.numeric(x)) {
    return(as.character(x))
  }
  format(x, scientific = FALSE, trim = TRUE, digits = 15, drop0trailing = TRUE)
}

# position of each row's group in group_names(), or all 1 without a column
group_codes <- function(data, column) {
  if (is.null(column)) {
    rep(1L, nrow(data))
  } else {
    match(as_names(data[[column]]), group_names(data[[column]]))
  }
}

#' Select the best rows of each task and level, and weight them
#'
#' @inheritParams as_task_subspace
#' @param top_frac Share of each group to keep, in (0, 1].
#' @return A list with `rows`, the selected row numbers in increasing order, and
#'   `weight`, their weights, which sum to 1 within each level.
#' @noRd
select_top <- function(data, target, direction, task_col, by, top_frac) {
  if (!checkmate::test_number(top_frac, finite = TRUE) || top_frac <= 0 || top_frac > 1) {
    stop("`top_frac` must be a single number in (0, 1], e.g. 0.1 for the best 10%.", call. = FALSE)
  }
  score <- data[[target]]
  if (direction == "minimize") {
    score <- -score
  }
  level <- group_codes(data, by)
  task <- group_codes(data, task_col)
  groups <- split(seq_along(score), (level - 1) * max(task) + task)

  top <- lapply(groups, function(rows) {
    # without the factor, 0.07 * 100 would round up to 8
    k <- max(1, ceiling(top_frac * length(rows) * (1 - 1e-12)))
    threshold <- sort(score[rows], decreasing = TRUE)[k]
    # equal scores can differ in the last bits, e.g. after averaging over folds
    tolerance <- 1e-12 * abs(threshold)
    with_ties <- rows[score[rows] >= threshold - tolerance]
    better <- rows[score[rows] > threshold + tolerance]
    # Ties at the cut-off are kept or left out together, so that the order of the rows
    # does not matter. What comes closer to k wins; the best scores always stay.
    if (length(better) > 0 && k - length(better) < length(with_ties) - k) better else with_ties
  })

  group_level <- vapply(groups, function(rows) level[rows[1]], integer(1))
  tasks_in_level <- tabulate(group_level)[group_level]
  weight <- rep(1 / (tasks_in_level * lengths(top)), lengths(top))

  rows <- unlist(top, use.names = FALSE)
  in_order <- order(rows)
  list(rows = rows[in_order], weight = unname(weight)[in_order])
}

#' The top configurations of a task in the unit cube, for the learners
#'
#' @param task (`TaskSubspace`)
#' @inheritParams select_top
#' @param weights Result of `check_task_weights()`. Tasks with weight 0 are left out.
#' @return A list with one element per level of `by`, named by the levels, or a
#'   single unnamed element without `by`. Each element holds `u`, a matrix with
#'   one row per selected configuration, their `weight` (sums to 1) and `rows`,
#'   their row numbers in the data.
#' @noRd
top_unit <- function(task, top_frac = 0.1, weights = NULL) {
  checkmate::assert_class(task, "TaskSubspace")
  data <- task$data
  selected <- select_top(data, task$target, task$direction, task$task_col, task$by, top_frac)
  if (!is.null(weights)) {
    selected <- weight_tasks(
      selected$rows, group_codes(data, task$task_col), group_codes(data, task$by), weights
    )
  }
  u <- to_unit(data, scaling_spec(task$param_set))
  level <- group_codes(data, task$by)[selected$rows]
  out <- lapply(split(seq_along(level), level), function(i) {
    list(
      u = u[selected$rows[i], , drop = FALSE],
      weight = selected$weight[i],
      rows = selected$rows[i]
    )
  })
  # a level can be missing if all its tasks have the weight 0
  names(out) <- task$levels[as.integer(names(out))]
  out
}

# Like the result of select_top(), but the total weight of each task is proportional to
# `weights` instead of equal
weight_tasks <- function(rows, task, level, weights) {
  rows <- rows[weights[task[rows]] > 0]
  task <- task[rows]
  level <- level[rows]
  group <- (level - 1) * length(weights) + task
  first <- !duplicated(group)
  # sorted, so that the order of the rows does not matter
  total <- vapply(split(weights[task[first]], level[first]), function(x) sum(sort(x)), numeric(1))
  size <- tabulate(group)[group]
  list(rows = rows, weight = unname(weights[task] / (total[as.character(level)] * size)))
}
