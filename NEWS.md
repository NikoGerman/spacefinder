# spacefinder 0.9.0

Release candidate for 1.0.0, written from scratch. **Code for 0.2.2 does not run with
it**; the website article "Move from 0.2.2" has a table of old and new names. Names and
arguments should now stay as they are. If something bothers you, tell us before 1.0.0:
<https://github.com/NikoGerman/spacefinder/issues>.

## Learn from past runs

* `as_task_subspace()` takes a table of past tuning runs, or 'mlr3' tuning instances,
  archives and `AutoTuner`s. You state the search space and the `direction`, so measures
  that are minimised work, and units no longer matter.
* Three shapes: `LearnerSubspaceBox` (a range per hyperparameter),
  `LearnerSubspaceEllipsoid` and `LearnerSubspaceParallelotope` (a tilted box; it replaces
  `LearnerSubspacePolygon`). All have the same settings. `top_frac` says how many runs
  count as good, `max_outlier_frac` how many of these may be left out.
* `LearnerSubspaceDensity` sets no limits. It draws three quarters of the configurations
  close to good past runs and the rest from the whole search space.
* `task_similarity()` compares your first tries with past tasks. With
  `$train(task, weights = )`, similar tasks then count more, for every learner.
* A categorical column (`by`), such as an optimizer or a kernel, gets its own region or
  weights per value.

## Use a region

* `$as_search_space()` returns a search space for any 'mlr3' tuner and keeps the shape.
  `$as_sampler()` is for hyperband, `$as_design()` gives configurations to try first, and
  `$as_param_set()` plain limits.
* `predict()` tells whether a configuration is in the region, and for
  `LearnerSubspaceDensity` how often it is drawn.
* With `density = "top_runs"`, half of the drawn configurations lie close to past top runs.
  This replaces `augment()`.

## Check a region

* `resample_subspace()` tests a region on past tasks that were left out when it was
  learned. `tune_subspace()` uses this to choose the shape and the settings.
* `summary()`, `coef()` and `plot()` work the same way for all shapes.

## Data and documentation

* `svm_runs` holds 5228 real tuning runs on 28 data sets. `benchmark_data` is new:
  simulated runs with a known good area.
* Two vignettes and ten website articles.

## Installation

* CVXR and the other solver packages are no longer needed. The solver is part of the
  package, in C and, if that cannot be compiled, in R.
* R 4.2.0 or later is required.
* The old version remains available under the tag `v0.2.2-legacy`.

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

