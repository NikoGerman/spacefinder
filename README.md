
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

To see the region, with the past runs it was learned from (needs ggplot2):

``` r
plot(learner)
```

![The learned region for cost and gamma: the top runs inside it are blue, those
left out orange.](man/figures/README-region.png)

`summary(learner)` describes the region in words, and `coef(learner)` returns the
numbers behind it.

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

## When does it help?

A region helps if good configurations lie in a similar place on most tasks, and if you
can only try a few configurations. In tests on real data with five random
configurations, a learned box beat the whole search space on 92 to 100% of the data
sets for support vector machines with a radial kernel, XGBoost, the elastic net and
decision trees. For random forests it was usually worse, because their best settings
differ between data sets. `resample_subspace()` tells you which case yours is.

## From mlr3 archives

If you tune with 'mlr3', there is no table to build. Tune some past tasks, import
the results, learn a region and search only there on a new task:

```r
library(spacefinder)
library(mlr3tuning)
space <- paradox::ps(cp = paradox::p_dbl(1e-4, 0.1, logscale = TRUE),
  minsplit = paradox::p_int(2, 64, logscale = TRUE))
tune_tree <- function(data, search_space, n) {
  tune(tnr("random_search"), tsk(data), lrn("classif.rpart"), rsmp("cv", folds = 3),
    msr("classif.ce"), term_evals = n, search_space = search_space)
}
past <- list(cancer = tune_tree("breast_cancer", space, 30),
  credit = tune_tree("german_credit", space, 30))
learner <- LearnerSubspaceBox$new(top_frac = 0.2)$train(as_task_subspace(past))
tune_tree("sonar", learner$as_search_space(), 10)
```

A tuning instance, its archive and a trained `AutoTuner` all work. To learn from
later rounds inside a learned region as well, also give the original search space:
`as_task_subspace(..., param_set = space)`.

## Status

The package is being rewritten towards version 1.0.0, so details may
still change. See [NEWS.md](NEWS.md) for changes.

## Installation

The new version is not on CRAN yet. Install it from GitHub:

``` r
install.packages(c("checkmate", "data.table", "paradox", "R6"))
install.packages(
  "https://github.com/NikoGerman/spacefinder/archive/refs/heads/rewrite.tar.gz",
  repos = NULL, type = "source"
)
```

Part of the package is written in C. If it cannot be compiled, a message says so and
the package uses a slower version in R instead. This needs no action on a Mac or on
Linux. It works with `install.packages()` as above, but not with remotes, pak or
devtools, which stop if there is no compiler.

On Windows without [Rtools](https://cran.r-project.org/bin/windows/Rtools/), or if R
stops with "make: not found", add this to the second call:
`INSTALL_opts = c("--no-configure", "--no-libs")`.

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
