#' Learn an ellipsoid of good configurations
#'
#' @description
#' Learns an ellipsoid: with two hyperparameters an ellipse, with three the shape
#' of an egg or a rugby ball, and the same idea for more. It can be tilted, so it
#' can express that good values of one hyperparameter depend on another, for
#' example that a high learning rate needs a deeper tree.
#'
#' @details
#' # Ellipsoid or box?
#'
#' Prefer [LearnerSubspaceBox] if you want limits that are easy to read, report or
#' type into another tool. Prefer the ellipsoid if good values of several
#' hyperparameters depend on each other. It then leaves out the corners of the
#' box, where one value is high and the other low.
#'
#' Do not expect too much from the shape. On real tuning runs with two
#' hyperparameters, boxes were about as good as ellipsoids. With five, ellipsoids
#' were slightly ahead. Leaving out unusual configurations mattered more.
#'
#' # How it works
#'
#' The ellipsoid should be small and still contain the good configurations of the
#' past tasks. Up to `max_outlier_frac` of them may be left out, and the learner
#' looks for the ones whose removal makes the ellipsoid smallest. For a given
#' choice, the smallest ellipsoid is found exactly. Trying all choices would take
#' too long, so a fast search is used. It usually finds the smallest ellipsoid or
#' one that is slightly larger. With only a few configurations and a high
#' `max_outlier_frac` it can, rarely, miss the smallest one by a lot. The result does not
#' depend on chance or on the order of rows and columns.
#'
#' With one hyperparameter the ellipsoid is an interval, as for a box.
#'
#' # Reading the result
#'
#' * `$bounds` is the smallest box around the ellipsoid. Its corners do not belong
#'   to the ellipsoid, so not every combination of values within these bounds is
#'   good. Use `$predict()` to check a combination.
#' * `$volume` is the size of the ellipsoid itself, not of that box.
#' * An ellipsoid can reach beyond the limits of the search space. Those parts are
#'   never used: `$predict()` calls them outside, and `$bounds` and `$volume` do
#'   not count them. The search compares whole ellipsoids.
#' * `min_width` applies in every direction, also diagonally. If all good
#'   configurations lie on a limit of the search space, about half of this width
#'   is outside and not used. A box is moved inside instead.
#' * Integer hyperparameters are treated like continuous ones when the ellipsoid
#'   is fitted. `$bounds` gives whole numbers for them.
#' * A configuration that is left out but lies in the final ellipsoid anyway does
#'   not count as an outlier.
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
#' save a learner.
#' @references
#' Perrone, V., Shen, H., Seeger, M., Archambeau, C. and Jenatton, R. (2019).
#' Learning search spaces for Bayesian optimization: Another view of
#' hyperparameter transfer learning. \doi{10.48550/arXiv.1909.12552}
#' @seealso [LearnerSubspaceBox] for the simpler shape,
#'   [LearnerSubspaceParallelotope] for a tilted box, [as_task_subspace()] to
#'   prepare the data, [resample_subspace()] to check the region.
#'   `vignette("choose-a-region", package = "spacefinder")` compares the shapes.
#' @export
#' @examples
#' # 5228 real tuning runs of a support vector machine on 28 data sets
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
#' learner <- LearnerSubspaceEllipsoid$new(top_frac = 0.1, max_outlier_frac = 0.2)
#' learner$train(task)
#' learner
#'
#' # all values are within the bounds, but the second combination is in a corner
#' # that does not belong to the ellipsoid
#' learner$predict(data.frame(cost = c(500, 500), gamma = c(0.01, 5)))
#'
#' # show the ellipse: colour a grid of configurations
#' grid <- expand.grid(cost = 2^seq(-10, 10, 0.5), gamma = 2^seq(-10, 10, 0.5))
#' inside <- learner$predict(grid)$inside
#' plot(gamma ~ cost, data = grid, log = "xy", pch = 16,
#'   col = ifelse(inside, "black", "grey85"))
LearnerSubspaceEllipsoid <- R6::R6Class("LearnerSubspaceEllipsoid",
  inherit = LearnerSubspace,
  public = list(
    #' @description
    #' Create a learner.
    #' @param top_frac (`numeric(1)`) Share of the best configurations of each
    #'   past task to learn from, between 1e-6 and 1.
    #' @param max_outlier_frac (`numeric(1)`) Largest share of these
    #'   configurations that the ellipsoid may leave out, between 0 (none) and 0.5.
    #' @param min_width (`numeric(1)`) Smallest width of the ellipsoid in every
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
        kept <- trim_ellipsoid(u, weight, settings$max_outlier_frac, settings$min_width)
        enclose_points(u[kept, , drop = FALSE], settings$min_width)
      })
      new_region("ellipsoid", fit$A, fit$b, spec$ids)
    }
  )
)
