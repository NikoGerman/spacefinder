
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
sets (each is one **task**). Describe them, and learn a **region**: the
part of the search space where the good configurations lie.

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
#> * Settings: top_frac = 0.1, max_outlier_frac = 0.2, min_width = 0.01, density = uniform, solver = auto
#> * Trained on: 654 top configurations (144 outliers, 20% of the weight)
#> * Share of the search space: 33%
#> * Bounds (not every combination of values within them is in the region):
#>  parameter    lower upper
#>       cost    0.148  1024
#>      gamma 0.000977  3.76
```

`plot(learner)` shows the region (needs ggplot2):

![The learned region for cost and gamma: the top runs inside it are
blue, those left out orange.](man/figures/README-region.png)

`learner$as_search_space()` hands the region to any ‘mlr3’ tuner. This
code tunes on a new data set. It needs the packages mlr3tuning,
mlr3learners and e1071.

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

### Weights instead of limits

`LearnerSubspaceDensity` learns no region. The whole search space stays
possible, but most configurations are drawn close to good runs of past
tasks:

``` r
set.seed(1)
weighted <- LearnerSubspaceDensity$new()$train(task)
data.table::rbindlist(weighted$as_design(3)$transpose())
#>         cost       gamma
#>        <num>       <num>
#> 1: 248.83021 0.021457522
#> 2:  26.08628 0.017979142
#> 3: 143.49089 0.009892632
```

A tuner takes these draws from `$as_design()` or `$as_sampler()`, not
from a search space. After a few tries on the new data set,
`task_similarity()` lets similar past tasks count more, for every
learner. See [Weighted draws and similar
tasks](https://nikogerman.github.io/spacefinder/articles/weighted-draws.html).

Guides: [Get
started](https://nikogerman.github.io/spacefinder/articles/get-started.html),
[Choose a
region](https://nikogerman.github.io/spacefinder/articles/choose-a-region.html)
and [all articles](https://nikogerman.github.io/spacefinder/articles/).

## When does it help?

A region helps if good configurations lie in a similar place on most
tasks, and if you can only try a few configurations. In tests on real
data with five random configurations, a learned box beat the whole
search space on 88 to 100% of the data sets for support vector machines
with a radial kernel, XGBoost, the elastic net and decision trees. For
random forests it was usually worse, because their best settings differ
between data sets. In another test, weighted draws did better than a box
for random forests, on 8 data sets. `resample_subspace()` tells you
which case yours is for a region.

Bayesian optimisation finds good areas by itself, so a region helps it
less. There, use the region for the first configurations at most, and
then let the tuner search everywhere. The guide [When does a region
help?](https://nikogerman.github.io/spacefinder/articles/when-it-helps.html)
has the numbers.

## From mlr3 archives

If you tune with ‘mlr3’, there is no table to build. Tune some past
tasks, import the results, learn a region and search only there on a new
task:

``` r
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

A tuning instance, its archive and a trained `AutoTuner` all work. To
learn from later rounds inside a learned region as well, also give the
original search space: `as_task_subspace(..., param_set = space)`.

## Status

This is a release candidate for version 1.0.0. Names and arguments
should stay as they are now. Did you try it? Please [tell
us](https://github.com/NikoGerman/spacefinder/issues/new/choose) what
worked and what did not. Changes are in the
[changelog](https://nikogerman.github.io/spacefinder/news/). Coming from
0.2.2? See [Move from
0.2.2](https://nikogerman.github.io/spacefinder/articles/migration.html).

## Installation

The new version is not on CRAN yet. Install it from GitHub:

``` r
install.packages(c("checkmate", "data.table", "paradox", "R6"))
install.packages(
  "https://github.com/NikoGerman/spacefinder/archive/refs/tags/v0.9.0.tar.gz",
  repos = NULL, type = "source"
)
```

Part of the package is written in C. If it cannot be compiled, a message
says so and the package uses a slower version in R instead. This needs
no action on a Mac or on Linux. It works with `install.packages()` as
above, but not with remotes, pak or devtools, which stop if there is no
compiler.

On Windows without
[Rtools](https://cran.r-project.org/bin/windows/Rtools/), or if R stops
with “make: not found”, add this to the second call:
`INSTALL_opts = c("--no-configure", "--no-libs")`.

## Old version

The previous implementation remains available from the tag
`v0.2.2-legacy`, see [Move from
0.2.2](https://nikogerman.github.io/spacefinder/articles/migration.html).

## License

Apache License (\>= 2)
