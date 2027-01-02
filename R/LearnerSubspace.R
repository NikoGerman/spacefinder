#' Common interface of all learners
#'
#' @description
#' A learner takes the best configurations of past tuning runs and describes where
#' they lie. Three learners find a region: a part of the search space that is worth
#' searching on a new task. [LearnerSubspaceDensity] finds weights instead and keeps the
#' whole search space.
#'
#' This class defines what all learners have in common. It cannot be used
#' directly. Use one of the learners:
#'
#' * [LearnerSubspaceBox] learns one range per hyperparameter.
#' * [LearnerSubspaceEllipsoid] learns an ellipsoid, in which good values of one
#'   hyperparameter can depend on another.
#' * [LearnerSubspaceParallelotope] learns a tilted box, which can express the same.
#' * [LearnerSubspaceDensity] learns no region. It draws configurations from the whole
#'   search space, but most of them close to past top runs.
#'
#' @details
#' # Settings
#'
#' * `top_frac`: how many configurations count as good. With 0.1, the best 10%
#'   of every past task are used to find the region, and the rest is ignored. The
#'   default is 0.1. If many configurations of a task share the best result, all of
#'   them are used.
#' * `max_outlier_frac`: how many of these good configurations the region may
#'   leave out. Good results sometimes turn up in odd places, by luck or because
#'   one task is unusual, and a region that must cover all of them becomes much
#'   too large. With 0.1, up to 10% may be left out if that makes the region
#'   smaller. With 0, all of them are covered. The largest possible value is 0.5.
#'   The default of 0.1 comes from real tuning runs on 85 data sets. There, more
#'   outliers helped a little on most data sets, but cut off the best
#'   configurations of a few unusual ones. They are worth a try if you can only
#'   evaluate about five configurations. Use [tune_subspace()] to choose a value
#'   for your own data.
#' * `min_width`: smallest width of the region in each direction, as a share of
#'   the range of a hyperparameter. It keeps the region from collapsing if all
#'   good configurations share one value. The default is 0.01, the smallest
#'   possible value 0.0001.
#' * `density`: how `$as_sampler()` and `$as_design()` draw configurations from the
#'   region. With `"uniform"` (the default), they are spread evenly. With
#'   `"top_runs"`, half of them lie close to past top runs. See the section
#'   "Density".
#' * `explore`: only for [LearnerSubspaceDensity], which has no other setting than this one
#'   and `top_frac`. It is the share of configurations that are drawn evenly from the whole
#'   search space.
#'
#' Every past task has the same influence, no matter how many runs it has, unless you give
#' weights (see "Weights for past tasks"). The
#' outlier limit applies to these weights, so with 0.1 and 20 tasks up to two
#' whole tasks can be left out.
#'
#' # Weights for past tasks
#'
#' Some past tasks may be more like the new one than others. `$train(task, weights)` makes
#' them count more. The weights can come from a few first tries on the new data set, see
#' [task_similarity()], or from your own knowledge, for example
#' `c(task_a = 1, task_b = 0.5, task_c = 0)`. Every past task needs exactly one.
#'
#' * They replace the equal weights everywhere: in the outlier limit, in the region and in
#'   the density. So a region can leave out the top runs of tasks with little weight, and
#'   follows the others. Only the ratios matter, not the unit.
#' * Tasks with the weight 0, or less than a millionth of the largest one, are not used at
#'   all.
#' * `print()` and `summary()` then say how many equally weighted tasks they correspond to:
#'   `sum(w)^2 / sum(w^2)` for the weights `w`. If this number is close to 1, the learner
#'   relies on a single past task, which is risky if the weights come from few tries.
#' * [resample_subspace()] and [tune_subspace()] do not use them.
#'
#' # Result tables
#'
#' `$bounds`, `$outliers`, `coef()` and `summary()` return tables. With a `by`
#' column, the column `level` holds its value; without one there is no such column
#' (`$outliers` keeps the columns of your data). Later versions can add columns to
#' these tables, so select columns by name, not by position.
#'
#' # Scales
#'
#' Hyperparameters are compared on the scale of the search space: ranges are
#' relative to the bounds, and parameters with `logscale = TRUE` are logged. The
#' result therefore does not depend on units.
#'
#' # When does a region help?
#'
#' If good configurations lie in a similar place on most tasks, and if you can only try
#' a few configurations on the new one. In tests on real data, regions helped clearly for
#' support vector machines, XGBoost, the elastic net and decision trees. For random
#' forests and nearest neighbours they were on average worse than the whole search
#' space, because the best settings differ between data sets. A learned region that
#' covers most of the search space (`$volume` above about 0.75) is a warning sign. Check
#' your own past tasks with [resample_subspace()].
#'
#' These tests used random search. Bayesian optimisation finds good areas by itself, so
#' a region helps it less, and mostly at the start. See "Tuning inside the region".
#'
#' If the task has a `by` column, a separate region is learned for each of its
#' values, and the outlier limit applies to each region.
#'
#' # Tuning inside the region
#'
#' | Method | Use it for |
#' |---|---|
#' | `$as_search_space()` | any tuner, as its `search_space` |
#' | `$as_sampler()` | hyperband, as its `sampler` |
#' | `$as_design(n)$data` | trying a few configurations first, with the tuner `design_points` |
#' | `$as_param_set()` | plain limits, for a report or another tool |
#'
#' **Names in the archive.** For a box, `$as_search_space()` has the original
#' hyperparameters with narrower limits. Other shapes cannot be written as limits.
#' Their search space has the parameters `z1`, `z2` and so on, all from -1 to 1,
#' which are translated into hyperparameters before each evaluation. A `z` value
#' does not belong to a single hyperparameter. A tuning archive shows the `z`
#' values and keeps the real ones in its column `x_domain`:
#' `as.data.table(instance$archive, unnest = "x_domain")` lists them as
#' `x_domain_cost` and so on, and `instance$result_x_domain` gives those of the
#' best result.
#'
#' **With a `by` column**, `$as_search_space()` contains this column as a
#' parameter and always uses `z` values, also for a box, because the limits
#' depend on the value. With `level`, the column is left out, so set its value in
#' the model yourself.
#'
#' **Even spread.** Random `z` values are spread evenly over a box. For an
#' ellipsoid they are denser in some directions. Where a region reaches beyond
#' the limits of the search space, `$as_search_space()` moves values to the
#' nearest part inside, so configurations on a limit are more frequent.
#' `$as_sampler()` and `$as_design()` draw evenly, unless `density = "top_runs"`.
#'
#' **Integers** are rounded at the very end. For a tilted region, `$predict()` can
#' then call a configuration outside. This is frequent if an integer has only a
#' few values, and in grid search, where most points lie on the boundary. Such
#' configurations are next to the region and fine to use.
#'
#' **Hyperband.** Leave the budget parameter out of the search space of the past
#' runs. Then either tune over your own search space with the budget and pass
#' `$as_sampler()`, or add the budget to the learned space with
#' `c(learner$as_search_space(), paradox::ps(epochs = paradox::p_int(1, 16, tags =
#' "budget")))`.
#'
#' **Pipelines.** Hyperparameters of a pipeline have a prefix, for example
#' `classif.svm.cost`. Name the columns of the past runs and the parameters of
#' their search space like this before training. Adding the prefix afterwards with
#' `paradox::ps_union()` works only for a box without `by` column: for `z` values,
#' paradox 1.0.1 adds the prefix twice.
#'
#' **Designs.** `$as_design(n)` returns a [paradox::Design], like
#' `$as_sampler()$sample(n)`. Its table `$data` holds the scale that paradox uses
#' internally, so logarithms for parameters with `logscale = TRUE`. This is what
#' the tuner `design_points` and `instance$eval_batch()` expect.
#' `$transpose()` returns the configurations on their original scale, for example
#' for `$predict()`: `data.table::rbindlist(design$transpose())`.
#'
#' **First configurations for a learned space.** A design contains
#' hyperparameters, so it fits `$as_search_space()` only for a box without `by`
#' column. For the other cases, use
#' `paradox::generate_design_random(space, n)$data`.
#'
#' # Density
#'
#' This section is about the learners with a region. [LearnerSubspaceDensity] has its own
#' description.
#'
#' With `density = "top_runs"`, each configuration is drawn in one of two ways, each
#' with probability one half:
#'
#' * evenly from the region, as with `"uniform"`, or
#' * close to one of the top runs of the past tasks that lie in the region. The best
#'   runs of each task are chosen most often, and all tasks count the same, apart from
#'   their top runs outside the region. How close depends on how far the top runs are
#'   spread and on how many there are.
#'
#' The even half is a safeguard: if the new task differs from the past ones, the rest of
#' the region is still searched. The region itself is the same for both values. Train
#' again after changing the setting.
#'
#' **Does it help?** It was measured on real tuning runs, on 162 pairs of an algorithm
#' and a data set, each time without using the data set for learning.
#'
#' With 5 random configurations, `"top_runs"` was better than `"uniform"` on 80 to 83% of
#' them, with 20 on 77 to 81%, depending on the shape. For a box, the elastic net
#' (glmnet) was the only one of the seven algorithms without a gain, and lost hardly
#' anything.
#'
#' Use [tune_subspace()] with `density = c("uniform", "top_runs")` to compare both on your
#' own past tasks.
#'
#' **How to use it.** Only `$as_sampler()` and `$as_design()` use the density. With
#' `$as_search_space()` and `$as_param_set()` the tuner decides itself where to search,
#' and a message says so. In the following code, `space` is your original search space
#' and `instance` a tuning instance with `search_space = space`.
#'
#' Random search: draw all configurations at once and evaluate them.
#'
#' ```r
#' library(mlr3tuning)
#' tuner <- tnr("design_points", design = learner$as_design(20)$data)
#' tuner$optimize(instance)
#' ```
#'
#' Hyperband: pass the sampler. Here the search space also contains the budget.
#'
#' ```r
#' library(mlr3hyperband)
#' tuner <- tnr("hyperband", sampler = learner$as_sampler())
#' tuner$optimize(instance)
#' ```
#'
#' Bayesian optimisation (needs the package mlr3mbo and, with its default settings,
#' mlr3learners, DiceKriging, rgenoud and ranger): evaluate some configurations
#' first. The tuner then starts from their results instead of its own first
#' configurations. They count towards the limit of the terminator. Afterwards it
#' searches all of `space`, not only the region. In tests on 78 pairs of an algorithm
#' and a data set, with the start drawn with `density = "top_runs"`, this was safer than
#' searching only the region, which missed the best area of a few data sets.
#'
#' ```r
#' library(mlr3mbo)
#' tuner <- tnr("mbo")
#' instance$eval_batch(learner$as_design(10)$data)
#' tuner$optimize(instance)
#' ```
#'
#' # Copies and saving
#'
#' `other <- learner` gives the same learner a second name, so training one also
#' changes the other. Use `learner$clone(deep = TRUE)` for an independent copy.
#'
#' Saving a learner with `saveRDS()` is meant for use with the same version of
#' spacefinder, because the file also contains the code of the learner. With
#' another version, a saved learner warns once. Then create a new one, e.g. with
#' `LearnerSubspaceBox$new()`, and train it. Training the saved one again would
#' still run its old code. So keep the data or the task. A search space from
#' `$as_search_space()` can be stored and used without spacefinder.
#'
#' A saved learner also contains past data: the rows of `$outliers` with all
#' columns, and the positions of all top runs. A learner of any kind that was trained with
#' `weights` holds the names of all past tasks, and a [LearnerSubspaceDensity] always holds
#' those of the tasks it uses. A sampler with the
#' density `"top_runs"` contains the positions of the top runs in the region, and the
#' results of [resample_subspace()] and [tune_subspace()] the names of all tasks.
#' Share the search space instead if the data are confidential.
#' @seealso [as_task_subspace()] to prepare the data, [task_similarity()] to compare past
#'   tasks with a new one, [resample_subspace()] and [tune_subspace()] to check and choose, [summary.LearnerSubspace],
#'   [coef.LearnerSubspace] and [autoplot.LearnerSubspace] to look at a region.
#'   `vignette("get-started", package = "spacefinder")` shows the first steps.
#' @examples
#' # the common interface, shown with a box
#' learner <- LearnerSubspaceBox$new(top_frac = 0.05)
#' learner$param_set$values$max_outlier_frac <- 0.2
#' learner
#'
#' # draw half of the configurations close to past top runs
#' learner$param_set$values$density <- "top_runs"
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
#' learner$train(task)
#' design <- learner$as_design(500)
#' values <- data.table::rbindlist(design$transpose())
#' plot(values, log = "xy", pch = 16, cex = 0.5)
LearnerSubspace <- R6::R6Class("LearnerSubspace",
  public = list(
    #' @description
    #' Called by the learners when they are created.
    #' @param param_set (`ParamSet`) The settings of the learner.
    #' @param values (`list()`) Their initial values.
    initialize = function(param_set, values = list()) {
      if (class(self)[1] == "LearnerSubspace") {
        stop(
          "`LearnerSubspace` only defines what all learners have in common. ",
          "Use a specific learner, e.g. `LearnerSubspaceBox$new()`.", call. = FALSE
        )
      }
      private$.version <- package_version_loaded()
      private$.param_set <- param_set
      private$.param_set$values <- values
      private$.settings()
    },

    #' @description
    #' Learn the region from past tuning runs. Training again replaces the
    #' previous result. If it fails, the previous result is kept.
    #' @param task ([TaskSubspace]) The past tuning runs, from
    #'   [as_task_subspace()].
    #' @param weights (`data.frame`, `numeric()` or `NULL`) How much each past task
    #'   counts: the result of [task_similarity()], another table with the columns `task`
    #'   and `weight`, or a numeric vector named by task, with exactly one value for every
    #'   past task. With `NULL`, all count the same. See the section "Weights for past
    #'   tasks".
    #' @return The learner, invisibly.
    train = function(task, weights = NULL) {
      if (!inherits(task, "TaskSubspace")) {
        stop(
          "`task` must be a TaskSubspace, not ", class(task)[1], ". ",
          "Create one with `as_task_subspace()`.", call. = FALSE
        )
      }
      settings <- private$.settings()
      weights <- check_task_weights(weights, task)
      param_set <- task$param_set
      spec <- scaling_spec(param_set)
      tops <- top_unit(task, settings$top_frac, weights)
      unused <- setdiff(task$levels, names(tops))
      if (length(unused) > 0) {
        message(
          "Nothing is learned for the value(s) ", quote_names(unused), " of '", task$by,
          "', because they occur only in past tasks with (almost) no weight."
        )
      }
      regions <- lapply(tops, function(top) private$.fit(top$u, top$weight, spec, settings))

      outside <- Map(function(top, region) !region_contains(region, top$u), tops, regions)
      left_out <- mapply(function(top, out) sum(top$weight[out]), tops, outside)
      limit <- settings$max_outlier_frac
      if (any(left_out > (if (is.null(limit)) 0 else limit) + 1e-6)) {
        stop(
          "The region leaves out more configurations than `max_outlier_frac` allows. ",
          "Please report this as a bug.", call. = FALSE
        )
      }
      rows <- unlist(Map(function(top, out) top$rows[out], tops, outside), use.names = FALSE)
      weight <- unlist(Map(function(top, out) top$weight[out], tops, outside), use.names = FALSE)
      in_order <- order(rows)
      rows <- rows[in_order]
      outliers <- task$data[rows, ]
      # otherwise a saved learner keeps all names, such as those of tasks
      for (column in names(outliers)[vapply(outliers, is.factor, logical(1))]) {
        data.table::set(outliers, j = column, value = droplevels(outliers[[column]]))
      }
      data.table::set(outliers, j = ".row", value = rows)
      data.table::set(outliers, j = ".weight", value = weight[in_order])

      kernels <- if (private$.uses_kernels(settings)) fit_kernels(task, tops, regions, outside)

      model <- list(
        param_set = param_set, spec = spec, by = task$by,
        levels = if (!is.null(task$by)) names(tops),
        settings = settings, regions = regions, outliers = outliers,
        volume = vapply(regions, region_volume, numeric(1)),
        n_top = sum(lengths(outside)),
        # for `summary()` and the plots
        n_top_level = lengths(outside, use.names = FALSE),
        top = Map(function(top, out) list(u = top$u, out = unname(out)), tops, outside)
      )
      # only there if they are used
      model$kernels <- kernels
      if (!is.null(weights)) {
        model$weights <- data.table::data.table(task = names(weights), weight = unname(weights))
      }
      private$.model <- private$.complete(model, task, tops)
      invisible(self)
    },

    #' @description
    #' Check which configurations lie in the region.
    #' @param newdata (`data.frame`, `data.table` or [TaskSubspace]) One row per
    #'   configuration and one column per hyperparameter, on the original scale
    #'   (not logged). A [paradox::Design] is not accepted; use
    #'   `data.table::rbindlist(design$transpose())`. If the learner was trained with
    #'   a `by` column, it is needed
    #'   too, and its values must have occurred in training.
    #' @return A `data.table` with one row per row of `newdata`, in the same
    #'   order, and two columns:
    #'
    #'   * `inside` (`logical`): is the configuration in the region? Never `TRUE`
    #'     outside the bounds of the search space.
    #'   * `margin` (`numeric`): how deep inside it lies. 1 is the centre of the
    #'     region, 0 its boundary, and negative values are outside. For
    #'     example, 0.2 means that the configuration has covered 80% of the way
    #'     from the centre to the boundary.
    #'
    #'   [LearnerSubspaceDensity] has no region. There, both columns refer to the whole
    #'   search space, and a third one, `density`, tells how likely a configuration is.
    predict = function(newdata) {
      model <- private$.trained()
      if (inherits(newdata, "TaskSubspace")) {
        newdata <- newdata$data
      }
      if (inherits(newdata, "Design")) {
        stop(
          "`newdata` is a Design, whose `$data` holds logarithms for log scales. Use ",
          "`data.table::rbindlist(design$transpose())` to get the values.", call. = FALSE
        )
      }
      if (!is.data.frame(newdata)) {
        stop(
          "`newdata` must be a data.frame, a data.table or a TaskSubspace, not ",
          class(newdata)[1], ".", call. = FALSE
        )
      }
      u <- to_unit(newdata, model$spec, extend = TRUE)
      level <- match_levels(newdata, model$by, model$levels)
      out <- data.table::data.table(inside = logical(nrow(u)), margin = numeric(nrow(u)))
      for (i in seq_along(model$regions)) {
        rows <- which(level == i)
        data.table::set(out, rows, names(out),
          search_margin(model$regions[[i]], u[rows, , drop = FALSE]))
      }
      if (!is.null(model$explore)) {
        density <- numeric(nrow(u))
        for (i in seq_along(model$regions)) {
          rows <- which(level == i & out$inside)
          density[rows] <- model_density(model, i, u[rows, , drop = FALSE])
        }
        data.table::set(out, j = "density", value = density)
      }
      out
    },

    #' @description
    #' The region as a search space for tuners, for example random search, grid
    #' search or Bayesian optimisation. See the section "Tuning inside the
    #' region".
    #' @param level (`character(1)`, `logical(1)` or `NULL`) A value of the `by` column, to get
    #'   the space for this value only, without the column itself. With `NULL`,
    #'   the space covers all values and contains the column as a parameter. Leave
    #'   it out if there is no `by` column.
    #' @return A new `ParamSet`.
    as_search_space = function(level = NULL) {
      region_search_space(private$.trained(), level)
    },

    #' @description
    #' The smallest and largest value of each hyperparameter as a plain
    #' `ParamSet` with the original names, types and log scales. For a tilted
    #' shape, such as an ellipsoid, this loses the shape: the bounds also
    #' contain combinations that do not belong to the region, and are a little too
    #' wide if the region reaches beyond the limits of the search space. Use
    #' `$as_search_space()` to keep it.
    #' @param level (`character(1)` or `logical(1)`) A value of the `by` column. Required if there
    #'   is one, because each value has its own bounds.
    #' @return A new `ParamSet`.
    as_param_set = function(level = NULL) {
      region_param_set(private$.trained(), level)
    },

    #' @description
    #' A sampler that draws configurations from the region, for hyperband and other
    #' functions that accept a [paradox::Sampler]. They are spread evenly or, with
    #' `density = "top_runs"`, half of them lie close to past top runs. Its values are on
    #' the scale that paradox uses internally, that is, logged for parameters with
    #' `logscale = TRUE`. `$sample(n)$transpose()` returns them on the original
    #' scale. Use it only with a search space that has the same log scales, not
    #' with one that has its own `trafo`.
    #' @param level (`character(1)`, `logical(1)` or `NULL`) A value of the `by` column. With
    #'   `NULL`, the values are drawn equally often and included as a column.
    #' @return A [paradox::Sampler]. Its parameters have the names and bounds of
    #'   the original search space.
    as_sampler = function(level = NULL) {
      model <- private$.trained()
      tell_density_changed(model, private$.param_set$values)
      region_sampler(model, level)
    },

    #' @description
    #' Random configurations from the region, to try first on a new task. They are
    #' drawn as by `$as_sampler()`.
    #' @param n (`integer(1)`) Number of configurations.
    #' @param level (`character(1)`, `logical(1)` or `NULL`) As for `$as_sampler()`.
    #' @return A [paradox::Design] with `n` configurations, as
    #'   `$as_sampler(level)$sample(n)` returns it. Its parameters are those of the
    #'   original search space, plus the `by` column if there is one and `level` is
    #'   `NULL`. `$data` holds the configurations with **logarithms for parameters
    #'   with `logscale = TRUE`**, which is what the tuner `design_points` and
    #'   `instance$eval_batch()` expect. Your search space must therefore use the
    #'   same names and log scales as the one the learner was trained with. A space
    #'   with its own transformation, such as `trafo = function(x) 2^x`, does not
    #'   fit and gives wrong values without an error. `$transpose()` returns the
    #'   configurations on the original scale.
    as_design = function(n, level = NULL) {
      model <- private$.trained()
      tell_density_changed(model, private$.param_set$values)
      region_design(model, n, level)
    },

    #' @description
    #' Print the settings and, after training, the region.
    #' @param ... Ignored.
    #' @return The learner, invisibly.
    print = function(...) {
      values <- private$.param_set$values
      cat(
        paste0("<", class(self)[1], ">"),
        paste("* Settings:", paste(names(values), "=", vapply(values, format, ""), collapse = ", ")),
        sep = "\n"
      )
      if (!self$is_trained) {
        cat("* Not trained yet. Use `$train(task)`.\n")
        return(invisible(self))
      }
      model <- private$.model
      if (!identical(model$settings, values)) {
        cat("* The settings have changed since training. Train again to apply them.\n")
      }
      share <- paste0(vapply(100 * model$volume, format, "", digits = 2), "%")
      bounds <- self$bounds
      for (side in c("lower", "upper")) {
        data.table::set(bounds, j = side, value = vapply(bounds[[side]], format, "", digits = 3))
      }
      n_out <- nrow(model$outliers)
      # weights sum to 1 in each region
      weight_out <- sum(model$outliers$.weight) / length(model$regions)
      cat(
        paste0(
          "* Trained on: ", model$n_top, " top configurations (", n_out,
          if (n_out == 1) " outlier, " else " outliers, ",
          format(100 * weight_out, digits = 2), "% of the weight)"
        ),
        describe_weights(model$weights),
        paste("* Share of the search space:", toString(trimws(paste(model$levels, share)))),
        if (model$regions[[1]]$shape == "box") {
          "* Bounds:"
        } else {
          "* Bounds (not every combination of values within them is in the region):"
        },
        sep = "\n"
      )
      print(bounds, row.names = FALSE, class = FALSE)
      invisible(self)
    }
  ),

  active = list(
    #' @field param_set (`ParamSet`) The settings. Change one with, for example,
    #'   `learner$param_set$values$top_frac <- 0.05`, then train again.
    param_set = function(value) {
      # `learner$param_set$values$x <- 1` ends by assigning the same object
      if (!missing(value) && !identical(value, private$.param_set)) {
        stop_read_only("param_set", "Change settings with `$param_set$values$<name> <- <value>`.")
      }
      private$.param_set
    },
    #' @field is_trained (`logical(1)`) Has the learner been trained? Read-only.
    is_trained = function(value) {
      if (!missing(value)) stop_read_only("is_trained", "Use `$train(task)`.")
      !is.null(private$.model)
    },
    #' @field bounds (`data.table`) The smallest and largest value of each
    #'   hyperparameter in the region, on the original scale, per level. One row
    #'   per level and hyperparameter. Columns:
    #'   `level` (the values of the `by` column as text, only if the task has
    #'   one), `parameter`, `lower` and `upper`. Both limits belong to the region,
    #'   also for integers. Only for a box do all combinations of values
    #'   within the bounds belong to the region. Read-only.
    bounds = function(value) {
      if (!missing(value)) stop_read_only("bounds", "Use `$train(task)`.")
      model <- private$.trained()
      ids <- model$spec$ids
      tables <- lapply(model$regions, function(region) {
        u <- do.call(rbind, region_bounds(region, clip = TRUE))
        limits <- vapply(unit_to_original(u, model$spec), as.double, numeric(2))
        data.table::data.table(parameter = ids, lower = limits[1, ], upper = limits[2, ])
      })
      data.table::rbindlist(tables, idcol = if (!is.null(model$by)) "level")
    },
    #' @field volume (`numeric()`) Size of the region as a share of the search
    #'   space, between 0 and 1, per level: with a `by` column one named value for
    #'   each of its values.
    #'   Read-only.
    volume = function(value) {
      if (!missing(value)) stop_read_only("volume", "Use `$train(task)`.")
      private$.trained()$volume
    },
    #' @field outliers (`data.table`) The good configurations that the region
    #'   leaves out: all columns of the data, their row number `.row` in the
    #'   data and their `.weight`. The weights of all top runs sum to 1 for each level.
    #'   Without `weights` in `$train()` they are those of the method `$top()` of
    #'   [TaskSubspace], in which every past task counts the same; with them, each task
    #'   counts with its weight. No rows if there are none. Read-only.
    outliers = function(value) {
      if (!missing(value)) stop_read_only("outliers", "Use `$train(task)`.")
      data.table::copy(private$.trained()$outliers)
    }
  ),

  private = list(
    .param_set = NULL,
    # NULL before training, see `$train()` for the elements
    .model = NULL,
    # the version that created the learner, and so the version of its methods
    .version = NULL,
    # the session in which the warning about another version was given
    .warned_in = NULL,

    # Each learner implements this. `u` and `weight` are the top configurations of
    # one level, see `top_unit()`; the result is a region.
    .fit = function(u, weight, spec, settings) {
      stop("This learner does not implement `.fit()`.", call. = FALSE)
    },

    # Is part of the draws close to past top runs?
    .uses_kernels = function(settings) density_setting(settings) == "top_runs",

    # For learners whose model has further elements. `tops` is the result of `top_unit()`.
    .complete = function(model, task, tops) model,

    # The settings, checked again because paradox allows removing values
    .settings = function() {
      check_version(private)
      values <- private$.param_set$values
      absent <- setdiff(private$.param_set$ids(tags = "required"), names(values))
      if (length(absent) > 0) {
        stop(
          "Missing setting(s): ", quote_names(absent), ". ",
          "Set them with `$param_set$values$<name> <- <value>`.", call. = FALSE
        )
      }
      private$.param_set$assert(values, .var.name = "settings")
      values
    },

    .trained = function() {
      if (is.null(private$.model)) {
        stop("The learner is not trained yet. Call `$train(task)` first.", call. = FALSE)
      }
      # a function of the package, so that a saved learner runs the installed one
      check_version(private)
      private$.model
    }
  )
)

package_version_loaded <- function() unname(getNamespaceVersion("spacefinder"))

# A learner read from a file holds a copy of this environment, which is not
# identical to it, so it warns again in each new session
session <- new.env(parent = emptyenv())

# Warns once if the learner comes from another version. Its methods do, too, even after
# training it again, so only a new learner helps.
check_version <- function(private) {
  created <- private$.version
  installed <- package_version_loaded()
  if (!identical(created, installed) && !identical(private$.warned_in, session)) {
    private$.warned_in <- session
    warning(
      "This learner was created with spacefinder ", created, ", but ", installed,
      " is installed. Create a new learner, e.g. `LearnerSubspaceBox$new()`, and ",
      "train it.", call. = FALSE
    )
  }
}

# Settings that every learner has. Add further ones with `c()`.
common_settings <- function() {
  required <- function(lower, upper) paradox::p_dbl(lower, upper, tags = "required")
  paradox::ps(
    top_frac = required(1e-6, 1),
    max_outlier_frac = required(0, 0.5),
    min_width = required(1e-4, 1),
    # not required, so that learners without it draw evenly
    density = paradox::p_fct(c("uniform", "top_runs"))
  )
}

# For learners that use `enclose_points()`
solver_setting <- function() {
  paradox::ps(solver = paradox::p_fct(c("auto", "C", "R"), tags = "required"))
}

check_solver <- function(solver) {
  if (!checkmate::test_choice(solver, c("auto", "C", "R"))) {
    stop("`solver` must be \"auto\", \"C\" or \"R\".", call. = FALSE)
  }
  solver
}

# Like the check by paradox, but the message says what a setting means
check_common_settings <- function(values,
                                  ids = c("top_frac", "max_outlier_frac", "min_width")) {
  meaning <- c(
    top_frac = "the share of the best configurations of each past task to learn from",
    max_outlier_frac = "the share of these configurations that the region may leave out",
    min_width = "the smallest width of the region, as a share of the range of a hyperparameter",
    explore = "the share of configurations that are drawn evenly from the whole search space"
  )
  space <- c(common_settings(), density_learner_settings()$subset("explore"))
  for (id in ids) {
    if (!isTRUE(space$check(values[id]))) {
      stop(
        "`", id, "` must be a single number between ", format(space$lower[[id]]), " and ",
        format(space$upper[[id]]), ". It is ", meaning[[id]], ".", call. = FALSE
      )
    }
  }
  if ("density" %in% names(values) &&
    !checkmate::test_choice(values$density, c("uniform", "top_runs"))) {
    stop(
      "`density` must be \"uniform\" (draw evenly from the region) or \"top_runs\" (draw half of ",
      "the configurations close to past top runs).", call. = FALSE
    )
  }
  invisible(values)
}

# The fitted model of a learner, for functions of this package
learner_model <- function(learner) {
  learner$.__enclos_env__$private$.trained()
}

# number of the region that each row of `data` belongs to
match_levels <- function(data, by, levels) {
  if (is.null(by)) {
    return(rep(1L, nrow(data)))
  }
  if (!by %in% names(data)) {
    stop(
      "Missing column '", by, "' in `newdata`. The learner has one region for each of its values.",
      call. = FALSE
    )
  }
  value <- as.character(data[[by]])
  code <- match(value, levels)
  if (anyNA(code)) {
    stop(
      "Column '", by, "' in `newdata` has value(s) without a region: ",
      quote_names(unique(value[is.na(code)])), ". The learner knows ", quote_names(levels), ".",
      call. = FALSE
    )
  }
  code
}

#' Position of configurations relative to the part of a region in the unit cube
#'
#' @param region A region.
#' @param u Result of `to_unit(extend = TRUE)`.
#' @return A list with `inside` and `margin`, one value per row. `inside` is
#'   `TRUE` exactly where `margin >= 0`.
#' @noRd
search_margin <- function(region, u) {
  # not finite, or large enough to overflow
  far <- rowSums(abs(u) > 1e100) > 0
  near <- u[!far, , drop = FALSE]
  inside <- logical(nrow(u))
  margin <- rep(-Inf, nrow(u))
  inside[!far] <- region_contains(region, near)
  margin[!far] <- region_margin(region, near)
  # a region may reach outside the cube, but such points are never inside. Their
  # margin is at most that of the cube.
  beyond <- row_max(pmax(-u, u - 1))
  outside <- beyond > 0
  inside[outside] <- FALSE
  margin[outside] <- pmin(margin[outside], -2 * beyond[outside])
  # region_contains() has a small tolerance
  margin[inside] <- pmax(margin[inside], 0)
  list(inside = inside, margin = margin)
}
