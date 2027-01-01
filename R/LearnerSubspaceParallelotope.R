#' Learn a tilted box of good configurations
#'
#' @description
#' Learns a parallelotope: a box that may be tilted and sheared. With two
#' hyperparameters it is a parallelogram, with three a slanted brick, and the same
#' idea for more. Like an ellipsoid, it can express that good values of one
#' hyperparameter depend on another, for example that a high learning rate needs a
#' deeper tree. Like a box, it has flat sides and corners.
#'
#' @details
#' # Which shape?
#'
#' * [LearnerSubspaceBox]: limits that are easy to read, report or type into
#'   another tool. It cannot express that hyperparameters depend on each other.
#' * [LearnerSubspaceEllipsoid]: for dependent hyperparameters. It has no corners,
#'   where several values are extreme at once.
#' * `LearnerSubspaceParallelotope`: also for dependent hyperparameters. Prefer it
#'   for search tools that work on a cube, such as grid search. Stretching,
#'   tilting and shearing turn a cube into this shape, and points that are evenly
#'   spread in the cube stay evenly spread. A cube can only be turned into an
#'   ellipsoid by squeezing its corners, which crowds some points together. Even
#'   spacing holds only for the part inside the search space.
#'
#' Do not expect too much from the shape. On real tuning runs with two
#' hyperparameters, all three were about equally good. With five (one algorithm), ellipsoids were
#' slightly ahead of boxes and parallelotopes. Leaving out unusual configurations
#' mattered more.
#'
#' # How it works
#'
#' The parallelotope should be small and still contain the good configurations of
#' the past tasks. For given configurations, the learner starts from up to three
#' sets of perpendicular axes: the hyperparameters themselves, the main directions
#' in which the configurations spread, and the axes of the smallest ellipsoid
#' around them. For each it computes the smallest shape that can be reached by
#' stretching and shearing. Then it turns the axes of the smallest one step by step
#' as long as this helps. The result is never larger than the smallest box around
#' the same configurations, but an even smaller parallelotope may exist.
#'
#' Up to `max_outlier_frac` of the configurations may be left out, and the learner
#' looks for the ones whose removal makes the parallelotope smallest. Trying all
#' choices would take too long, so a fast search is used. It usually finds the
#' best choice or one that is slightly larger. The result does not depend on
#' chance or on the order of rows and columns.
#'
#' With one hyperparameter the parallelotope is an interval, as for a box.
#'
#' # Reading the result
#'
#' * `$bounds` is the smallest box around the parallelotope. Not every
#'   combination of values within these bounds is good. Use `$predict()` to check
#'   a combination.
#' * `$volume` is the size of the parallelotope itself, not of that box.
#' * A parallelotope can reach beyond the limits of the search space. Those parts
#'   are never used: `$predict()` calls them outside, and `$bounds` and `$volume`
#'   do not count them. The search compares whole parallelotopes.
#' * `min_width` applies in every direction, also diagonally. If all good
#'   configurations lie on a limit of the search space, about half of this width
#'   is outside and not used. A box is moved inside instead.
#' * Integer hyperparameters are treated like continuous ones when the
#'   parallelotope is fitted. `$bounds` gives whole numbers for them.
#' * A configuration that is left out but lies in the final parallelotope anyway
#'   does not count as an outlier.
#'
#' # Solver
#'
#' The calculation behind this learner exists twice in the package: in C, and in R
#' for computers on which the C code cannot be compiled. R is usually 3 to 13 times slower.
#' Nothing needs to be done: if compiling fails during the installation, a message
#' says so and the package uses R. The setting `solver` can change this:
#'
#' * `"auto"` (default): C if it is installed, otherwise R.
#' * `"C"`: C, or an error if it is not installed.
#' * `"R"`: always R.
#'
#' Both solve the same problem equally well. If configurations may be left out, they
#' sometimes choose different ones, so the regions can differ a little.
#'
#' See [LearnerSubspace] for more on the settings, the results and how to copy and
#' save a learner. In spacefinder 0.2 a similar shape was called "Polygon".
#' @seealso [LearnerSubspaceBox] and [LearnerSubspaceEllipsoid] for the other
#'   shapes, [as_task_subspace()] to prepare the data, [resample_subspace()] to
#'   check the region. `vignette("choose-a-region", package = "spacefinder")`
#'   compares the shapes.
#' @export
#' @examples
#' # simulated tuning runs in which a high learning rate needs a deeper tree
#' task <- as_task_subspace(
#'   benchmark_data[benchmark_data$optimizer == "SGD", ],
#'   target = "auc",
#'   direction = "maximize",
#'   param_set = paradox::ps(
#'     learning_rate = paradox::p_dbl(1e-5, 1, logscale = TRUE),
#'     max_depth = paradox::p_int(1, 20)
#'   ),
#'   task_col = "task"
#' )
#' learner <- LearnerSubspaceParallelotope$new(max_outlier_frac = 0.05)
#' learner$train(task)
#' learner
#'
#' # all values are within the bounds, but a high learning rate with a shallow
#' # tree does not belong to the region
#' learner$predict(data.frame(learning_rate = c(0.05, 0.05), max_depth = c(15, 5)))
#'
#' # show the shape: colour a grid of configurations
#' grid <- expand.grid(learning_rate = 10^seq(-5, 0, 0.1), max_depth = 1:20)
#' inside <- learner$predict(grid)$inside
#' plot(max_depth ~ learning_rate, data = grid, log = "x", pch = 16,
#'   col = ifelse(inside, "black", "grey85"))
LearnerSubspaceParallelotope <- R6::R6Class("LearnerSubspaceParallelotope",
  inherit = LearnerSubspace,
  public = list(
    #' @description
    #' Create a learner.
    #' @param top_frac (`numeric(1)`) Share of the best configurations of each
    #'   past task to learn from, between 1e-6 and 1.
    #' @param max_outlier_frac (`numeric(1)`) Largest share of these
    #'   configurations that the parallelotope may leave out, between 0 (none) and
    #'   0.5.
    #' @param min_width (`numeric(1)`) Smallest width of the parallelotope in every
    #'   direction, as a share of the range of a hyperparameter, between 1e-4 and 1.
    #' @param density (`character(1)`) How `$as_sampler()` and `$as_design()` draw:
    #'   `"uniform"` (evenly) or `"top_runs"` (half of the configurations close to
    #'   past top runs). See the section "Density" of [LearnerSubspace].
    #' @param solver (`character(1)`) `"auto"`, `"C"` or `"R"`, see the section
    #'   "Solver".
    initialize = function(top_frac = 0.1, max_outlier_frac = 0.1, min_width = 0.01,
                          density = "uniform", solver = "auto") {
      values <- list(
        top_frac = top_frac, max_outlier_frac = max_outlier_frac, min_width = min_width,
        density = density
      )
      check_common_settings(values)
      super$initialize(
        c(common_settings(), solver_setting()), c(values, list(solver = check_solver(solver)))
      )
    }
  ),
  private = list(
    .fit = function(u, weight, spec, settings) {
      fit <- with_solver(settings$solver, {
        kept <- trim_parallelotope(u, weight, settings$max_outlier_frac, settings$min_width)
        enclose_in_frames(u[kept, , drop = FALSE], settings$min_width)
      })
      new_region("parallelotope", fit$A, fit$b, spec$ids)
    }
  )
)
