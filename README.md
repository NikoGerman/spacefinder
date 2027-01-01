
<!-- README.md is generated from README.Rmd. Please edit that file -->

# spacefinder

<!-- badges: start -->

[![R-CMD-check](https://github.com/NikoGerman/spacefinder/actions/workflows/R-CMD-check.yaml/badge.svg)](https://github.com/NikoGerman/spacefinder/actions/workflows/R-CMD-check.yaml)
<!-- badges: end -->

spacefinder learns regions of promising hyperparameter values from the
results of past tuning runs, and hands them to ‘mlr3’ tuners as search
spaces. The approach follows [Perrone et
al. (2019)](https://doi.org/10.48550/arXiv.1909.12552).

## Quick start

`svm_runs` holds real tuning runs of a support vector machine on 28 data
sets. Describe them, and learn where good configurations lie:

``` r
library(spacefinder)
library(paradox)

task <- as_task_subspace(
  svm_runs,
  target = "auc",
  direction = "maximize",
  param_set = ps(
    cost = p_dbl(2^-10, 2^10, logscale = TRUE),
    gamma = p_dbl(2^-10, 2^10, logscale = TRUE)
  ),
  task_col = "task"
)
learner <- LearnerSubspaceEllipsoid$new(top_frac = 0.1, max_outlier_frac = 0.2)
learner$train(task)
learner
#> <LearnerSubspaceEllipsoid>
#> * Settings: top_frac = 0.1, max_outlier_frac = 0.2, min_width = 0.01
#> * Trained on: 676 top configurations (153 outliers, 20% of the weight)
#> * Share of the search space: 36%
#> * Bounds (not every combination of values within them is in the region):
#>  parameter    lower upper
#>       cost    0.123  1024
#>      gamma 0.000977   6.6
```

Then tune on a new task inside this region. Any tuner works:

``` r
library(mlr3learners)
library(mlr3tuning)

instance <- ti(
  task = tsk("sonar"),
  learner = lrn("classif.svm", type = "C-classification", kernel = "radial"),
  resampling = rsmp("cv", folds = 3),
  measures = msr("classif.ce"),
  search_space = learner$as_search_space(),
  terminator = trm("evals", n_evals = 20)
)
tnr("random_search")$optimize(instance)
instance$result_x_domain
```

This part needs the packages mlr3tuning, mlr3learners and e1071.
`LearnerSubspaceBox` learns a simple range for each hyperparameter instead, and
`LearnerSubspaceParallelotope` a tilted box. For hyperband, first configurations and more, see the help page
`?LearnerSubspace`.

## Status

The package is being rewritten towards version 1.0.0, so details may
still change. See [NEWS.md](NEWS.md) for changes.

## Old version

The previous implementation remains available from the tag
`v0.2.2-legacy`:

``` r
# install.packages("pak")
pak::pak("NikoGerman/spacefinder@v0.2.2-legacy")
```

**Warning:** the old version does not work properly with the rewritten
CVXR (1.8 and later; tested with 1.9.3). Most of its functions fail
there, so it needs an older CVXR.

## License

Apache License (\>= 2)
