# spacefinder 0.2.2.9000

Start of a rewrite towards 1.0.0.

## Breaking changes

* The previous implementation (learners, task class, methods, plots and
  vignettes) has been removed. It remains available at the tag `v0.2.2-legacy`.
  The new API replaces them.
* R 4.2.0 or later is now required.

## Documentation

* Two vignettes, "Get started" and "Choose a region", ten website articles (a
  complete example, own past runs, tuners, weighted draws and similar tasks, one region per
  level, sharing a region, common questions, when a region helps, how it works, moving from
  0.2.2), and a grouped reference index on the website.

## Changes to the results

* `top_frac`: many equal results at the cut-off no longer all count as top runs. They are
  kept or left out together, whichever comes closer to `top_frac`.

## Weighted draws and similar past tasks

* `LearnerSubspaceDensity` keeps the whole search space, but draws most configurations close
  to past top runs. The setting `explore` is the share of even draws.
* `task_similarity()` compares a few first tries on a new data set with the past tasks and
  gives each of them a weight. With `level`, the tries can come from a search for one value
  of the `by` column.
* `$train()` of all learners takes `weights` for the past tasks, from `task_similarity()` or
  from your own knowledge.

* `summary()` of a `LearnerSubspaceDensity` shows in the table `draws` where the draws
  concentrate. `tune_subspace()` has a column `explore` for it.
* Column names `.task` and `.level` are reserved, like `.weight` and `.row`.

## New features

* Plots with `plot()` or `ggplot2::autoplot()` (package ggplot2, suggested): a
  learned region with its top configurations, the results of `resample_subspace()`,
  and the gain or the coverage and volume of the combinations of `tune_subspace()`.
* `coef()` returns `A`, `b` and the centre of each region, in the same form for all
  shapes. `summary()` of a learner shows its size, the configurations left out, the
  bounds and which hyperparameters go together.
* The new setting `density` of all learners chooses how `$as_sampler()` and
  `$as_design()` draw configurations: evenly from the region (`"uniform"`, the default)
  or half of them close to past top runs (`"top_runs"`). It replaces the former
  `augment()` methods. `resample_subspace()` takes it into account, and
  `tune_subspace()` can compare both values.
* `resample_subspace()` checks a region on past tasks that were left out when it
  was learned: regret, coverage and volume, with intervals. `tune_subspace()`
  uses it to choose the shape and the settings.
* `as_task_subspace()` accepts 'mlr3' and 'bbotk' tuning instances, their
  archives, trained `AutoTuner`s and named lists of these, so past runs no longer
  need to be put into a table by hand.
* Learned regions can be handed to 'mlr3' tuners. `$as_search_space()` returns a
  search space for any tuner and keeps the shape of the region,
  `$as_sampler()` returns a sampler for hyperband, `$as_design()` returns a
  `paradox::Design` of configurations to try first, and `$as_param_set()` returns
  plain limits. All of them support a `by` column. `predict()` and `$predict()` tell
  whether a configuration is in the region.
* In all result tables, the value of the `by` column is in the column `level`.
  Arguments that a `plot()`, `summary()` or `coef()` method does not use are an error.
* A learner saved with `saveRDS()` is meant for use with the same version, and warns
  once if another version is installed.
* `LearnerSubspaceParallelotope` learns a box that may be tilted and sheared. It
  replaces `LearnerSubspacePolygon`, whose result depended on how the data lie
  relative to the axes. It has the same settings and results as the other
  learners and needs no external solver.
* `LearnerSubspaceEllipsoid` learns an ellipsoid, in which good values of one
  hyperparameter can depend on another. It has the same settings and results as
  `LearnerSubspaceBox`, works if a hyperparameter is constant, and needs no
  external solver. `$bounds` gives the smallest box around the ellipsoid.
* `LearnerSubspaceBox` learns a range for each hyperparameter from the best past
  configurations. It leaves out unusual ones, up to the share
  `max_outlier_frac`, if this makes the ranges smaller. The result does not
  depend on units. `$predict()` tells whether a configuration is inside, and
  `$bounds`, `$volume` and `$outliers` describe the result. The help page
  `LearnerSubspace` explains what all learners have in common.
* `TaskSubspace` and `as_task_subspace()` hold past tuning runs with their
  search space and an explicit `direction`, so minimised measures work.
  Tasks (`task_col`) and a categorical column (`by`) are optional.
* `$top()` returns the best configurations of each task, with
  weights that give every task the same total within each value of `by`.
* `benchmark_data` is new: simulated runs on ten tasks with known good areas and
  a few misleading runs. The column `good` holds the truth.
* New data set `svm_runs`: 5228 real tuning runs of a support vector machine on
  28 data sets from OpenML.

## Internal changes

* Learning an ellipsoid or a parallelotope is 3 to 15 times as fast as in the first
  version, mainly because the solver is now written in C. This adds no dependency.
* If the C code cannot be compiled, the package installs anyway, says so and uses the
  same solver written in R. The new setting `solver` of both learners chooses
  between `"auto"`, `"C"` and `"R"`.
* Added `R CMD check` on GitHub Actions, including a weekly scheduled run.

# spacefinder 0.2.2

## Bug Fixes

* Fixed issues in `coef()` method for Box Learner when only one hyperparameter is present
* Fixed issue in `coef()` method for Box Learner with setting `vectorize = TRUE` and degenerate case, where min=max.
* Fixed faulty normalization of weights within `augment()`.
* Altered synthetic dataset `benchmark_data`.

# spacefinder 0.2.1

## Internal changes

* Refactored to use `generics::augment()` instead of custom generic
* `augment()` methods now properly dispatch through generics package

# spacefinder 0.2.0

## Major Changes

* Comprehensive roxygen2 documentation for all exported functions and classes
* Added four vignettes: getting-started, learner-comparison, density-estimation, categorical-hyperparameters
* Added `benchmark_data` dataset for examples and vignettes
* Standardized transformation convention: `y = Ax + b` maps from fitted subspace to unit hypercube

## New Features

* `augment()` methods for Box and Polygon learners to fit Beta densities
* `coef.LearnerSubspaceBox(vectorize = TRUE)` now returns transformation matrices A, b

## Breaking Changes

* `LearnerSubspaceElips` is now called `LearnerSubspaceEllipsoid`
* `LearnerSubspaceBoxGeneral` is now called `LearnerSubspacePolygon`

## Bug Fixes

* Fixed data.table NSE issues in `coef()` methods
* Fixed formula parsing in TaskSubspace initialization
* Corrected transformation in `augment.LearnerSubspacePolygon()` 
* Fixed roxygen2 cross-reference warnings

## Documentation

* Complete documentation for all R6 classes (LearnerSubspace, TaskSubspace, and subclasses)
* Documented all S3 methods (coef, augment, autoplot, summary)
* Added mathematical notation and detailed algorithm descriptions
* Cross-referenced related functions throughout

# spacefinder 0.1.0

* Initial release
* Implemented LearnerSubspaceBox, LearnerSubspaceElips, LearnerSubspaceOrientedBox
* Added methods: coef(), summary(), autoplot(), outliers()

## Features
* `coef()` methods for all three learner types
* `autoplot()` methods for all three learner types
* `summary()` method for comprehensive learner overview
* `outliers()` function to extract outlier configurations
* `as_task_subspace()` convenience function

