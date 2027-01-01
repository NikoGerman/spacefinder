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
#' @param object A trained [LearnerSubspace].
#' @param ... Ignored.
#' @seealso [summary.LearnerSubspace] for the same region in words.
#' @return A `data.table` with one row per region and the columns
#'   * `level`: value of the `by` column (only if the task has one),
#'   * `shape`: `"box"`, `"parallelotope"` or `"ellipsoid"`,
#'   * `A`: list column of matrices with rows `z1`, `z2`, ... and one column per
#'     hyperparameter,
#'   * `b`: list column of vectors named `z1`, `z2`, ...,
#'   * `centre`: list column with the centre of the region in `u`, named by
#'     hyperparameter.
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
coef.LearnerSubspace <- function(object, ...) {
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
#' @param object A trained [LearnerSubspace].
#' @param x A result of `summary()`.
#' @seealso [autoplot.LearnerSubspace] to see the region, [coef.LearnerSubspace]
#'   for its numbers.
#' @param ... Ignored.
#' @return A `summary.LearnerSubspace` object, a list with
#'   * `learner`: the class of the learner,
#'   * `settings`: the settings used in training,
#'   * `regions`: a `data.table` with the columns `level` (`NA` without `by`
#'     column), `n_top`, `n_outliers`, `outlier_weight` and `volume`. For a learner
#'     trained with an older version, `n_top` is `NA` if there are several levels,
#'   * `bounds`: as the field `$bounds` of the learner,
#'   * `relations`: a `data.table` with the columns `level`, `parameter_1`,
#'     `parameter_2` and `correlation`, without rows for a box or a single
#'     hyperparameter.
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
  model <- learner_model(object)
  n <- length(model$regions)
  levels <- if (is.null(model$by)) NA_character_ else model$levels
  outliers <- model$outliers
  of_outlier <- if (is.null(model$by)) {
    rep(1L, nrow(outliers))
  } else {
    match(as.character(outliers[[model$by]]), model$levels)
  }
  # learners from older versions only know the total
  n_top <- if (!is.null(model$n_top_level)) {
    model$n_top_level
  } else if (n == 1) {
    model$n_top
  } else {
    rep(NA_integer_, n)
  }
  regions <- data.table::data.table(
    level = levels,
    n_top = as.integer(n_top),
    n_outliers = tabulate(of_outlier, n),
    outlier_weight = vapply(seq_len(n), function(i) sum(outliers$.weight[of_outlier == i]), numeric(1)),
    volume = unname(model$volume)
  )
  relations <- data.table::rbindlist(c(
    list(data.table::data.table(
      level = character(), parameter_1 = character(), parameter_2 = character(),
      correlation = numeric()
    )),
    Map(region_relations, model$regions, levels)
  ))
  structure(
    list(
      learner = class(object)[1], settings = model$settings, regions = regions,
      bounds = object$bounds, relations = relations
    ),
    class = "summary.LearnerSubspace"
  )
}

# Correlations of points spread evenly over a region: their covariance is
# proportional to B B' with B = A^-1, for ellipsoids and parallelotopes alike
region_relations <- function(region, level) {
  p <- length(region$ids)
  if (region$shape == "box" || p < 2) {
    return(NULL)
  }
  correlation <- stats::cov2cor(tcrossprod(region$inverse))
  pairs <- utils::combn(p, 2)
  data.table::data.table(
    level = level,
    parameter_1 = region$ids[pairs[1, ]],
    parameter_2 = region$ids[pairs[2, ]],
    correlation = unname(correlation[t(pairs)])
  )
}

#' @rdname summary.LearnerSubspace
#' @export
print.summary.LearnerSubspace <- function(x, ...) {
  regions <- x$regions
  by <- !anyNA(regions$level)
  cat(
    paste0("<summary of ", x$learner, ">"),
    paste("* Settings:",
      paste(names(x$settings), "=", vapply(x$settings, format, ""), collapse = ", ")),
    "* Top configurations, and how many of them the region leaves out:",
    sep = "\n"
  )
  percent <- function(share) paste0(vapply(100 * share, format, "", digits = 2), "%")
  table <- data.table::data.table(
    level = regions$level, n_top = regions$n_top, n_outliers = regions$n_outliers,
    outlier_weight = percent(regions$outlier_weight), volume = percent(regions$volume)
  )
  if (!by) table <- table[, -1]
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
  # fewer than 5 top configurations per hyperparameter
  few <- which(regions$n_top < 5 * length(unique(x$bounds$parameter)))
  for (i in few) {
    cat(
      "Note: ", if (by) paste0("[", regions$level[i], "] "), "Only ", regions$n_top[i],
      " top configuration", if (regions$n_top[i] != 1) "s", ", so this is uncertain.\n", sep = ""
    )
  }
  large <- which(regions$volume > 0.75)
  if (length(large) > 0) {
    cat(
      "Note: ", if (by) paste0("for ", toString(regions$level[large]), ", "),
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
