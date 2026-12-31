
<!-- README.md is generated from README.Rmd. Please edit that file -->

# spacefinder

<!-- badges: start -->

[![R-CMD-check](https://github.com/NikoGerman/spacefinder/actions/workflows/R-CMD-check.yaml/badge.svg)](https://github.com/NikoGerman/spacefinder/actions/workflows/R-CMD-check.yaml)
<!-- badges: end -->

spacefinder will learn regions of promising hyperparameter values from
the results of past tuning runs, and hand them to ‘mlr3’ tuners as
search spaces. The approach follows [Perrone et
al. (2019)](https://doi.org/10.48550/arXiv.1909.12552).

## Status

The package is being rewritten. The development version can prepare past
tuning runs with `as_task_subspace()` and learn a promising region from
them, leaving out unusual results: a range for each hyperparameter with
`LearnerSubspaceBox`, or an ellipsoid with `LearnerSubspaceEllipsoid`.
It cannot hand the regions to tuners yet. The data sets `svm_runs` (real
tuning runs) and `benchmark_data` (simulated) are included. See
[NEWS.md](NEWS.md) for changes.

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
