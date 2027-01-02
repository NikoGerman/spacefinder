#' Draw more often where past runs were good
#'
#' @description
#' Learns no region. The whole search space stays possible, but most configurations are
#' drawn close to the best runs of past tasks. So nothing is ruled out, even if the new
#' task differs from the past ones.
#'
#' The other learners, such as [LearnerSubspaceBox], give a region that every tuner can
#' search. This one only changes how configurations are **drawn**, so it works with
#' `$as_design()` and `$as_sampler()`, that is, for random search, hyperband and the first
#' configurations of Bayesian optimisation.
#'
#' @details
#' # How configurations are drawn
#'
#' Each configuration is drawn in one of two ways:
#'
#' * With the probability `explore`, evenly from the whole search space.
#' * Otherwise close to one of the top runs of the past tasks. The best runs of each task
#'   are chosen most often, and all tasks count the same, unless you give weights, see
#'   `$train()`. How close depends on how far the top runs are spread and on how many there
#'   are. If they lie in two places far apart, the values between are drawn more often than
#'   other poor places.
#'
#' This is the same as `density = "top_runs"` of the other learners, but with the whole
#' search space instead of a region, and without leaving out any top run.
#'
#' The even part is a safeguard, in case the new task differs from all past ones. With
#' `explore = 0` every configuration can still be drawn, but those far away from all top
#' runs so rarely that they hardly ever are. This is not advised. With `explore = 1` the
#' past runs have no effect.
#'
#' # What the methods return
#'
#' The learner has the same methods as the others. Since there is no region, some results
#' are always the same:
#'
#' * `$as_search_space()` and `$as_param_set()` return the **original search space**, with
#'   a message. In a search space the tuner decides where to search, so the weights have no
#'   effect there. `$as_param_set()` needs no `level`, because the limits are the same for
#'   all values of a `by` column.
#' * `$volume` is 1, `$bounds` has the limits of the search space and `$outliers` no rows.
#' * `$predict()` has a third column `density`: how likely a configuration is, compared with
#'   even draws. 1 means as likely, 5 five times as likely. It is never below `explore` in
#'   the search space, and 0 outside. Here `inside` tells whether the configuration lies
#'   within the limits of the search space, and `margin` how far from them.
#'
#' `summary()` shows where the draws concentrate, `plot()` draws the density, and `coef()`
#' lists the top runs with their weights.
#'
#' See [LearnerSubspace] for what all learners have in common.
#' @seealso [task_similarity()] to give past tasks that are like the new one more weight,
#'   [as_task_subspace()] to prepare the data, [tune_subspace()] to compare this learner
#'   with regions, [autoplot.LearnerSubspace], [summary.LearnerSubspaceDensity] and
#'   [coef.LearnerSubspaceDensity] to look at the result.
#' @export
#' @examples
#' # 5228 real tuning runs of a support vector machine on 28 data sets
#' space <- paradox::ps(
#'   cost = paradox::p_dbl(2^-10, 2^10, logscale = TRUE),
#'   gamma = paradox::p_dbl(2^-10, 2^10, logscale = TRUE)
#' )
#' task <- as_task_subspace(
#'   svm_runs,
#'   target = "auc",
#'   direction = "maximize",
#'   param_set = space,
#'   task_col = "task"
#' )
#' learner <- LearnerSubspaceDensity$new()
#' learner$train(task)
#' learner
#'
#' # ten configurations to try on a new data set, on the original scale
#' design <- learner$as_design(10)
#' data.table::rbindlist(design$transpose())
#'
#' # how likely are these, compared with even draws?
#' learner$predict(data.frame(cost = c(10, 0.001), gamma = c(0.1, 100)))
#'
#' # random search with a tuner: pass the configurations (`instance` is a tuning
#' # instance with `search_space = space`)
#' # tuner <- mlr3tuning::tnr("design_points", design = learner$as_design(20)$data)
#' # tuner$optimize(instance)
LearnerSubspaceDensity <- R6::R6Class("LearnerSubspaceDensity",
  inherit = LearnerSubspace,
  public = list(
    #' @description
    #' Create a learner.
    #' @param top_frac (`numeric(1)`) Share of the best configurations of each
    #'   past task to learn from, between 1e-6 and 1.
    #' @param explore (`numeric(1)`) Share of the configurations that are drawn evenly from
    #'   the whole search space, between 0 and 1. The others lie close to top runs.
    initialize = function(top_frac = 0.1, explore = 0.25) {
      values <- list(top_frac = top_frac, explore = explore)
      super$initialize(density_learner_settings(), check_common_settings(values, names(values)))
    },

    #' @description
    #' Print the settings and, after training, where the draws concentrate.
    #' @param ... Ignored.
    #' @return The learner, invisibly.
    print = function(...) {
      model <- private$.model
      if (is.null(model)) {
        return(super$print())
      }
      values <- private$.param_set$values
      cat(
        paste0("<", class(self)[1], ">"),
        describe_settings(values),
        if (!identical(model$settings, values)) {
          "* The settings have changed since training. Train again to apply them."
        },
        paste0("* Trained on: ", model$n_top, " top runs", describe_tasks(model$runs$.task)),
        describe_weights(model$weights),
        sep = "\n"
      )
      print_draws(model$explore, density_range(model))
      invisible(self)
    }
  ),
  private = list(
    # the whole search space
    .fit = function(u, weight, spec, settings) {
      p <- length(spec$ids)
      region_box(rep(0, p), rep(1, p), spec$ids)
    },

    .uses_kernels = function(settings) TRUE,

    .complete = function(model, task, tops) {
      model$explore <- model$settings$explore
      data <- task$data
      weights <- kernel_weights(task, tops)
      model$runs <- data.table::rbindlist(lapply(seq_along(tops), function(i) {
        rows <- tops[[i]]$rows
        runs <- data[rows, model$spec$ids, with = FALSE]
        # the heaviest first, and then in an order that does not depend on the rows
        keys <- lapply(model$spec$ids, function(id) runs[[id]])
        if (!is.null(task$task_col)) {
          data.table::set(runs, j = ".task", value = as_names(data[[task$task_col]])[rows])
          keys <- c(list(runs$.task), keys)
        }
        weight <- weights[[i]] / sum(weights[[i]])
        data.table::set(runs, j = ".weight", value = weight)
        in_order <- do.call(order, c(list(-signif(weight, 12)), keys, method = "radix"))
        runs[in_order, ]
      }), idcol = ".level")
      model
    }
  )
)

density_learner_settings <- function() {
  paradox::ps(
    top_frac = paradox::p_dbl(1e-6, 1, tags = "required"),
    explore = paradox::p_dbl(0, 1, tags = "required")
  )
}

# The table `$draws` of summary(): the middle 80% of the draws close to top runs. NULL if
# there are no such draws.
density_range <- function(model) {
  if (model$explore == 1) {
    return(NULL)
  }
  tables <- lapply(model$kernels, function(kernel) {
    u <- kernel_range(kernel)
    limits <- vapply(unit_to_original(u, model$spec), as.double, numeric(2))
    data.table::data.table(parameter = model$spec$ids, lower = limits[1, ], upper = limits[2, ])
  })
  data.table::rbindlist(tables, idcol = if (!is.null(model$by)) "level")
}

# ---- parts of the printed output ----

describe_settings <- function(values) {
  paste("* Settings:", paste(names(values), "=", vapply(values, format, ""), collapse = ", "))
}

describe_tasks <- function(task) {
  n <- length(unique(task))
  if (n > 0) paste0(" of ", n, if (n == 1) " past task" else " past tasks")
}

# `range` is the result of `density_range()`
print_draws <- function(explore, range) {
  if (is.null(range)) {
    cat("* Draws: all even over the whole search space, so the past runs have no effect\n")
    return(invisible())
  }
  cat(
    "* Draws: ", format(100 * explore, digits = 3), "% even over the whole search space, ",
    format(100 * (1 - explore), digits = 3), "% close to top runs\n",
    "* Middle 80% of the draws close to top runs:\n", sep = ""
  )
  range <- data.table::copy(range)
  for (side in c("lower", "upper")) {
    data.table::set(range, j = side, value = vapply(range[[side]], format, "", digits = 3))
  }
  print(range, row.names = FALSE, class = FALSE)
}
