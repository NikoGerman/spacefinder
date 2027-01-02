# spacefinder 1.0.0 roadmap

Replaces the 11-iteration plan from April 2026 (target 0.3.0). Written 31 December 2026 against commit `8bb578e` (`main` and `rewrite` are identical).

**Goal:** a first CRAN release at 1.0.0 that learns promising regions from past tuning runs and hands them to any mlr3 tuner, with evidence on real data of how well each region transfers to a new task.

## 1. Where things stand

Tested with R 4.5.3, CVXR 1.9.3, paradox 1.0.1, bbotk 1.10.0 and mlr3tuning 1.6.1.

- **The package is broken on current CVXR.** 11 of 16 test files error. Polygon and Ellipsoid do not train at all, and Box trains only with `lambda = NULL`. Causes: `CVXR::solve` is no longer exported, the second positional argument of `Variable()` is now the name, and ECOS is only an optional solver.
- **Nothing flagged it.** 20 of 23 Rd files use `\dontrun`, and the only GitHub workflow builds the website. With tests skipped, `R CMD check` still reports OK.
- **`main` maximises only.** Trained on an error measure, it keeps the worst configurations: mean AUC 0.51 among the "top" ones, against 0.71 overall.

## 2. Design decisions, checked

| April decision | Verdict | Why |
|---|---|---|
| Integrate through paradox, not `mlr3::Learner` | **Keep** | The output is a search space, not a prediction. |
| `$as_sampler()` is the main integration point | **Change** | Only the hyperband and successive-halving tuners take a sampler. `random_search`, `mbo` and `grid_search` do not. `$as_search_space()` becomes the main output. |
| Samplers apply `exp()` to log-scale parameters | **Wrong** | paradox samplers return values on the internal (log) scale and `Design$transpose()` applies the transformation. Doing both would transform twice. |
| Samplers implement `$sample(n)` | **Change** | Implement private `.sample(n)` returning a `data.table`. The inherited `$sample()` wraps it in a `Design`. |
| Box and Polygon map to [0,1]^p, Ellipsoid to the unit ball | **Change** | The code uses [0,1] for Box but [-1,1] for Polygon. All box shapes will use [-1,1]^p. |
| `y = Ax + b` with x in the unit space | **Wrong way round** | In the code, x is the hyperparameter and y the unit space. Fixed in section 3. |
| Polygon as the middle ground between Box and Ellipsoid | **Keep, improve, rename** | It captures correlation and maps exactly to the cube. It is not a rectangle, though, and its fit depends on orientation. See 2.1. |
| Later: allow any invertible A for Polygon | **Done differently** | Optimising over all invertible A is not convex. A positive definite fit in several rotated frames reaches many of them with convex solves only; it is not a guaranteed global optimum. |
| Rejection sampling from the polygon's bounding box | **Change** | Sample the unit shape and map it back, which is exactly uniform. Rejection is needed only where a region leaves the original bounds. |
| `ParamSet` in the task constructor | **Keep** | It supplies types, bounds and log scale for normalisation. |
| Task goes into `$train()`, settings into `param_set` | **Keep** | |
| `augment()` replaced by a density setting | **Keep, extend** | One density for every shape, also for ellipsoids, where `augment()` gave an error. See feature 5. |
| Normalise before fitting | **Keep, now mandatory** | See 2.2. |
| Solver order CLARABEL, SCS, ECOS | **Drop** | Our own solver does it without CVXR: faster, and it does not fail on degenerate data. See DEVLOG, iterations 6 and 7. |
| Backward-compatible wrappers | **Drop** | The package was never on CRAN, so 1.0.0 is the cheapest moment to break the API. Ship a migration table instead. |
| `legacy/` folder in the repo | **Drop** | The tag `v0.2.2-legacy` already exists. |
| `rhub::check_for_cran()` | **Replace** | Defunct. Use `rhub::rhub_setup()` and `rhub::rhub_check()`. |
| R >= 4.1 | **Change** | CVXR 1.9.3 needs R >= 4.3. |

### 2.1 Polygon becomes Parallelotope

**What it does well.** Polygon captures correlation like the ellipsoid, and `u = A^-1 (z - b)` maps the cube onto it exactly. The map is linear, so points spread evenly in the cube stay even in the region, with no rejection for the shape. That also holds for random and grid search in `z`. The ellipsoid can be sampled directly from the ball too, but mapping a *cube* onto it distorts: with 5 hyperparameters, directions within about 27° of a given axis get 0.4% of the points instead of 1.6%.

One limit applies to every tilted shape: parts can stick out of the original bounds (8% for Polygon on SGD), and those points must be rejected when sampling and clipped in a search space. The spread is even only where nothing is clipped.

**What to fix.** With A restricted to symmetric positive definite, the result depends on how the data are rotated, and the shape is a sheared parallelogram rather than a rectangle.

**The fix.** Solve the same convex problem in three rotated frames V (original axes, PCA axes, ellipsoid axes), so that `A = P V'` with P positive definite, and keep the smallest. This family contains Box, Polygon fitted on normalised data, and any box aligned with one of the three frames. With hard constraints its unclipped volume is therefore never larger than theirs, up to solver tolerance. It is **not** guaranteed to beat the best possible rotated box: against the true minimum-area rectangle on small random samples it was sometimes smaller and sometimes larger (ratio 0.85 to 1.30). "Rotated box" in the table is the best box in the three frames:

| Data | Box | Rotated box | Polygon today | Parallelotope |
|---|---|---|---|---|
| Rectangle, 0° | 0.59 | 0.59 | 0.59 | 0.59 |
| Rectangle, 30° | 2.08 | 0.59 | 0.94 | 0.59 |
| Rectangle, 45° | 2.34 | 0.59 | 1.00 | 0.59 |
| Sheared band | 3.57 | 0.65 | 0.97 | 0.62 |
| Rotated box in 5 dimensions | 1.27 | 0.17 | 0.25 | 0.15 |

**Decision:** `LearnerSubspaceParallelotope` replaces `LearnerSubspacePolygon`. A separate rotated-box learner is not needed.

**Before the JSS paper:** check whether the thesis or slides call the Polygon a rotated rectangle.

The Ellipsoid documentation has a related error: the semi-axes are the eigenvalues of `A^-1`, not their square roots. For an ellipse with axes 3 and 1, the documented formula gives 1.73 and 1.

### 2.2 Without normalisation, `lambda` depends on units

With `lambda = 0.1` on raw Adam data, Box keeps 100% of the `learning_rate` range and 40% of `max_depth`. On normalised data it keeps 59% and 50%. Perrone et al. (2019) scale the slack by the initial bounds; the current code hard-codes that factor to 1 although the data are not normalised. In `u` every range is 1, so the factor is dropped.

### 2.3 Solver status cannot be trusted alone

If one hyperparameter is constant among the top configurations, the minimum-volume ellipsoid has no solution. CLARABEL fails. SCS reports "optimal" with a semi-axis of 0.23 where 0.30 is needed, so the outer points lie outside. A minimum width (`lambda_max(A) <= 2 / min_width`) fixes both solvers.

Writing the constraints as one matrix expression instead of one per row cut an ellipsoid fit with 250 points from 2.4 s to 0.07 s.

## 3. Conventions for 1.0

- `x`: hyperparameters on paradox's internal scale (log scale stays log).
- `u`: `x` normalised to [0,1]^p with the task's `ParamSet` bounds. **All fitting happens here.**
- `z = A u + b`: canonical space. The inverse is `u = A^-1 (z - b)` and the centre is `-A^-1 b`.
- Box, Parallelotope: `||z||_inf <= 1`. Box has diagonal A. Parallelotope has `A = P V'` (V orthogonal, P symmetric positive definite), so A itself is not symmetric.
- Ellipsoid: `||z||_2 <= 1`, A symmetric positive definite.
- **Volume** always means the share of the original search space, clipped to its bounds. In a test, 8% of the SGD ellipsoid lay outside the bounds.
- **Integers:** every integer k owns a cell of `u` and is stored at a fixed point inside it. On the linear scale all cells are equal and k sits at the centre. On the log scale the cell runs from log k to log(k + 1), k is stored as `log(k + 0.5)`, and 0 is stored as log(0.5), the lower edge of its cell. Integers are continuous while fitting and decoded on output. Normalising by the bounds and rounding, as first planned, would give the two end values only half the weight. Decoding can move a point just outside the region, so tests check membership before decoding.
- **Integer cells at the edge of a region:** a boundary through a stored point cuts the end cells (in half on the linear scale), so Box covers the whole cells of its end values. An upper cell edge decodes to the *next* integer, and grid search does evaluate the edges. Cell-aligned bounds are therefore pulled inwards by 1e-6 of the **cell width** (or by the rounding error, if that is larger), and a test checks that both ends decode to the end integers. Tilted shapes get no such treatment: in simulated fits, covering whole cells made them clearly larger (up to 3 times in most cases, far more when only a diagonal of integer pairs was good) without need, because every training configuration stays reachable. Their end levels are drawn less often, which is accepted.

## 4. Target API

```r
task <- as_task_subspace(
  benchmark_data,
  target    = "auc",
  direction = "maximize",              # or "minimize"; no silent default
  param_set = ps(
    learning_rate = p_dbl(1e-5, 1, logscale = TRUE),
    max_depth     = p_int(1, 20)
  ),
  task_col = "task",                   # optional
  by       = "optimizer"               # optional categorical, one region per level
)

learner <- LearnerSubspaceEllipsoid$new(top_frac = 0.1, max_outlier_frac = 0.05)
learner$train(task)

learner$as_search_space()   # ParamSet: any tuner searches inside the region
learner$as_param_set()      # ParamSet: plain bounds (bounding box)
learner$as_sampler()        # paradox Sampler, for hyperband and designs
learner$as_design(20)       # warm start
learner$predict(task)       # inside (logical), margin (numeric)
coef(learner)               # A, b and centre of each region
summary(learner)            # size, outliers, bounds, which hyperparameters go together
plot(learner)               # or ggplot2::autoplot(); needs ggplot2

resample_subspace(task, learner)        # leave-one-task-out coverage and volume
tune_subspace(task, learners)           # choose shape and settings from it
```

| Setting | Replaces | Meaning |
|---|---|---|
| `top_frac` | `q_val` | Share kept per task. 0.1 equals the old `q_val = 0.9`. |
| `max_outlier_frac` | | Largest share of the good configurations that may be left out. All learners discard them directly. |
| (none) | `lambda` | Removed. For the same limit, the penalty gave larger regions than discarding directly (17% larger in the median, for the planned grid). |
| `min_width` | | Smallest width per direction, default 0.01 of the range. |
| `density` | `augment()` | How `$as_sampler()` and `$as_design()` draw: `"uniform"` (default) or `"top_runs"`, half evenly and half close to past top runs. |

## 5. New features

### In 1.0.0

1. **Search inside any shape (`$as_search_space()`).** Tuners see a plain cube `z`, and a paradox `.extra_trafo` maps it into the region. For Box and Parallelotope the map is linear and keeps an even spread; for the ellipsoid it does not (see 2.1). *Tested:* `random_search`, `grid_search` and `mbo` (with a custom surrogate) all ran inside a rotated ellipsoid. The obvious alternative, paradox's `.constraint`, does not work here: random search ignored it and only 7% of its points were inside.
2. **Leave-one-task-out validation (`resample_subspace()`, `tune_subspace()`).** Fit on all tasks but one, then report three things for the held-out task: **regret** (how close random search gets to the best known result with a small budget, inside the region against the full space), coverage of its top configurations, and volume. Regret is the main criterion, because on real data smaller regions with less coverage often gave better results (section 6). This answers which shape and which settings to use, and is the strongest argument for the package. Prototype on the **old** `benchmark_data` (tag `v0.2.2-legacy`), top 10%, hard constraints, normalised with the observed range of the full data (`learning_rate` 1.71e-5 to 0.416 on the log scale, `max_depth` 3 to 15). Volumes depend on these bounds; the wider `ParamSet` in section 4 gives smaller ones:

   | Optimizer | Learner | Coverage | Volume |
   |---|---|---|---|
   | SGD (diagonal) | Box | 95% | 62% |
   | SGD | Polygon today | 97% | 19% |
   | SGD | Parallelotope | 93% | 17% |
   | SGD | Ellipsoid | 96% | 17% |
   | Adam (one peak) | Box | 99% | 8% |
   | Adam | Polygon today | 99% | 8% |
   | Adam | Parallelotope | 99% | 8% |
   | Adam | Ellipsoid | 97% | 8% |
   | RMSprop (two peaks) | Box | 98% | 49% |
   | RMSprop | Polygon today | 98% | 35% |
   | RMSprop | Parallelotope | 96% | 25% |
   | RMSprop | Ellipsoid | 98% | 29% |

   A tighter fit is not automatically better: Parallelotope is smaller than today's Polygon but covers slightly less of the held-out task. That trade-off is what this feature makes visible.

   The data are synthetic and two-dimensional, so this shows that the metric separates the learners, not how large the gain is in practice.
3. **Direct import from mlr3 (`as_task_subspace()` for tuning archives).** Accepts one archive or a named list, and reads direction and search space from them. Users no longer have to build the table by hand.
4. **Minimisation and equal task weights.** `direction` is required. Slack is weighted so that a task with 5,000 runs does not outvote one with 50.
5. **Densities for every shape (`density = "top_runs"`).** Half of the configurations are drawn evenly from the region, the other half close to past top configurations. That half is a kernel density in `z`, with a normal distribution cut off at -1 and 1 on every axis, restricted to the region and the bounds. Each top configuration weighs its task weight times `log(m + 0.5) - log(rank)`, with its rank among the `m` top configurations of its task. The old code used all configurations in the region, weighted by the raw measure, which fails for negative or minimised measures. The first plan was a Beta distribution per axis; the studies `data-raw/density_study.R` and `data-raw/density_check.R` compare both. Only `$as_sampler()` and `$as_design()` can use a density, because with a search space the tuner decides where to search.
6. **Warm starts (`$as_design(n)`).** The `design_points` tuner evaluated sampler output directly in a test.

7. **Weighted instead of bounded (`LearnerSubspaceDensity`, added on 2 January 2027).** No region: every configuration of the search space stays possible, but 75% of the draws follow a kernel density around the top runs (as in point 5, over the whole space), and the share `explore` = 25% is even. Idea as in piBO (Hvarfner et al. 2022) and PriorBand (Mallik et al. 2023). See "Weighted draws and similar tasks" in section 6.
8. **Similar tasks count more (`task_similarity()` and `$train(task, weights = )`, same day).** The first tries on a new data set show which past tasks behave alike. Weight of a past task: `exp(n * (C - max(C)))`, where `C` is the share of usable pairs of first tries that the past task puts in the right order (ties count half). A pair is usable if its results differ (and, with `by`, if both tries have the same value). `n = (1 + sqrt(1 + 8 * k)) / 2` for `k` usable pairs, which is the number of first tries if all pairs are usable, so tries without information do not count. Predictions for a past task are a Gaussian smooth of the ranks of its runs in `u`, with width `0.3 * m^(-1 / (p + 4))` for `m` runs. Users can also give their own weights.

### Defaults that follow from real data

- **Outliers must be allowed by default.** With hard constraints, one unusual task is enough to blow up the region: the top 10% of the SVM runs over 28 data sets span 98% of the search space (top 5%: 71%).
- **Decided in iteration 10:** `max_outlier_frac` = 0.1, see the study in section 6. The earlier favourite 0.2 was best only with 5 configurations on `svm_runs`.
- Volumes in `u` are not comparable between Box and the tilted shapes when integer ranges are small, because only Box covers whole cells. Compare shapes by regret.

### After 1.0

- **Several separate good areas** (RMSprop above): a union of regions, or a narrower kernel per group of top runs in `LearnerSubspaceDensity`.
- More than one categorical hyperparameter, and conditional parameters.
- A tuner that widens the region if the best points sit on its edge.

### Left out on purpose

Formal `mlr3::Learner` inheritance, a formula interface (it cannot carry bounds or scales), and multi-objective tuning.

## 6. Benchmarks

**Decision:** real data for claims, simulated data for tests.

| Data | Role | Status |
|---|---|---|
| `svm_runs` (real, 28 OpenML data sets) | Main example in help pages, vignettes and README | In the package, built by `data-raw/svm_runs.R` |
| `benchmark_data` (simulated) | Tests with a known answer, and teaching the shapes | Replaced on 31 December 2026: `data-raw/benchmark_data.R`, truth in the column `good`, a few misleading runs |
| OpenML Random Bot, all six algorithms (about 198,000 runs) | Transfer benchmark, iterations 10 and 14 | Freely downloadable, too large to ship |
| YAHPO Gym `rbv2_*` (surrogates, over 100 instances) | Optional second benchmark with Bayesian optimisation | Iteration 14 |

**First result on real data.** Fit on the top 5% of the past data sets, test on data sets not used for fitting (8 folds). Regret is the normalised gap to the best known AUC, 0 is best and 1 is the median configuration; the table shows the median over data sets after 5 random configurations. Only data sets with at least 150 runs where tuning matters (99% quantile more than 0.01 above the median) were used. `lambda` = 0.1 throughout, which leaves 17 to 18% outliers for the first two and about 40% for XGBoost.

| Algorithm (parameters, data sets) | Full space | Box | Parallelotope | Ellipsoid |
|---|---|---|---|---|
| SVM radial (2, 26) | 0.28 | 0.15 | 0.16 | 0.16 |
| glmnet (2, 37) | 0.094 | 0.011 | 0.011 | 0.010 |
| XGBoost trees (5, 22) | 0.28 | 0.13 | 0.13 | 0.11 |

What this says:

- **Learning a region works.** It beat the full space on 85 to 100% of the unseen data sets, depending on algorithm, shape and setting.
- **The shape matters far less than the simulated data suggest.** Box is as good as the tilted shapes for two parameters. The ellipsoid is slightly ahead for XGBoost with five. The documentation must not promise more than that.
- **Smaller regions did better at this budget**, even though they cover fewer of the top configurations. Larger budgets may favour larger regions; iteration 10 tests this.

These numbers come from a prototype with fixed settings and no confidence intervals.

**Study with the package (iteration 10).** `data-raw/validation.R`, results per data set in `data-raw/validation.csv.gz`: 85 data sets, each left out once, all shapes, `top_frac` 0.05, 0.1 and 0.2, six outlier shares, 5 to 50 random configurations. Repeated in iteration 13 with the new rule for ties; no conclusion changed.

Gain of a Box with the defaults (`top_frac` = 0.1, `max_outlier_frac` = 0.1): median regret and median gain with a 95% interval.

| Algorithm (data sets) | `n_evals` | Full space | In the region | Gain | Data sets with a gain |
|---|---|---|---|---|---|
| SVM radial (26) | 5 | 0.28 | 0.16 | 0.090 (0.061 to 0.131) | 88% |
| | 20 | 0.056 | 0.038 | 0.019 (0.005 to 0.039) | 85% |
| glmnet (37) | 5 | 0.091 | 0.009 | 0.076 (0.066 to 0.108) | 100% |
| | 20 | 0.008 | 0.003 | 0.003 (0.002 to 0.006) | 89% |
| XGBoost trees (22) | 5 | 0.28 | 0.14 | 0.128 (0.114 to 0.147) | 100% |
| | 20 | 0.077 | 0.043 | 0.035 (0.028 to 0.046) | 100% |

Mean regret by outlier share, averaged over algorithms and shapes, `top_frac` = 0.1:

| `n_evals` | Full space | 0 | 0.05 | 0.1 | 0.2 | 0.3 | 0.4 |
|---|---|---|---|---|---|---|---|
| 5 | 0.240 | 0.180 | 0.139 | 0.135 | 0.130 | 0.123 | 0.131 |
| 10 | 0.113 | 0.093 | 0.073 | 0.075 | 0.081 | 0.082 | 0.094 |
| 20 | 0.060 | 0.050 | 0.041 | 0.045 | 0.057 | 0.062 | 0.074 |
| 50 | 0.028 | 0.023 | 0.019 | 0.025 | 0.041 | 0.050 | 0.062 |

- **Why not more outliers?** With 0.2, 60 to 80% of the data sets do slightly better than with 0.1, but a few unusual ones lose their best area. From 20 configurations on, the mean is then close to or worse than searching the full space.
- **Why not fewer?** Between 0.05 and 0.1 there is no clear difference: 0.05 is a little worse on most data sets and a little safer on the unusual ones. 0 is clearly worse.
- **`top_frac`:** 0.05 is slightly better than 0.1, and 0.2 is worse. 0.1 stays the default, because 5% of a small table is only a few runs.
- **Shape:** still no clear difference; all intervals of the median include 0 or are within 0.001 of it.
- **Budget:** the benefit is largest for the first few configurations and shrinks as more are tried.

**Densities, and four more setups (iteration 11).** `data-raw/density_study.R`, `density_check.R` and `density_result.R`; 162 pairs of algorithm and data set. Mean regret of a Box with the defaults:

| Algorithm (data sets) | `n_evals` | Full space | Even draws | `top_runs` | Even draws better than full space on |
|---|---|---|---|---|---|
| glmnet (37) | 5 / 20 | 0.151 / 0.017 | 0.037 / 0.011 | 0.038 / 0.012 | 100% / 92% |
| SVM radial (26) | 5 / 20 | 0.272 / 0.067 | 0.209 / 0.068 | 0.179 / 0.063 | 88% / 88% |
| XGBoost trees (22) | 5 / 20 | 0.297 / 0.096 | 0.165 / 0.059 | 0.146 / 0.051 | 100% / 100% |
| SVM polynomial (26) | 5 / 20 | 0.327 / 0.087 | 0.305 / 0.092 | 0.254 / 0.083 | 81% / 88% |
| Decision tree (33) | 5 / 20 | 0.607 / 0.375 | 0.179 / 0.059 | 0.126 / 0.033 | 100% / 100% |
| Nearest neighbours (10) | 5 / 20 | 0.259 / 0.051 | 0.263 / 0.078 | 0.213 / 0.065 | 80% / 80% |
| Random forest (8) | 5 / 20 | 0.422 / 0.188 | 0.489 / 0.276 | 0.426 / 0.246 | 25% / 12% |

- **`density = "top_runs"`** helps for every shape and is never clearly worse. It is not the default, because `$as_search_space()` cannot use it, and both should draw from the same distribution unless the user decides otherwise.
- **Ties (iteration 13).** Until then, all rows equal to the last one kept counted as top runs. Trees with different settings are often the same tree, so 44% of their runs were "the best 10%", and the box covered 63% of the space. Now ties at the cut-off are kept or left out together, whichever comes closer to `top_frac`; the best result always stays. Box with 5 even draws: decision trees 0.516 to 0.179, volume 63 to 8%; the others except SVM radial change by 0.001 or less. SVM radial gets worse (0.205 to 0.209 with 5 configurations, 0.060 to 0.068 with 20, 0.030 to 0.040 with 50), because of one data set (`kc1`), whose best area the region misses under both rules. Without it: 0.180 to 0.180, 0.046 to 0.046 and 0.020 to 0.022. Measuring "closer" as a ratio instead gave 0.244 for decision trees and the same for the rest. The rule was changed after seeing the decision trees, so their gain is not an independent test. The table above uses the new rule; `density_study.csv.gz` and `density_check.csv.gz`, which decided about `top_runs`, were made with the old one.
- **Regions do not always help.** For random forests and nearest neighbours the good areas differ between data sets. The region is then large (77 and 89% of the space) and still loses the best area of some data sets. The documentation must say so and point to `tune_subspace()`.
- **A stricter default** (`top_frac` = `max_outlier_frac` = 0.05) looked slightly better in iteration 10. On the four new setups it is not (gain 0.000, -0.017 to 0.019 with 5 configurations; 0.005, -0.006 to 0.017 with 20). The defaults stay.

**Transfer benchmark with Bayesian optimisation (iteration 14). Rules fixed before the first run:**

- **Question:** does a region still help if the tuner is Bayesian optimisation (mlr3mbo with a Gaussian process), which finds good areas by itself? And is it better to search only the region, or to start there and then search everywhere?
- **Data:** the seven algorithms of `data-raw/density_result.R`; at most 15 data sets per algorithm, drawn with seed 1. For each, the region is learned from all *other* data sets of the algorithm, with default settings.
- **Objective:** a random forest (ranger) fitted to the real runs of the left-out data set, so that any configuration can be evaluated. This is the usual way (surrogate benchmark), and smoother or rougher than real training. Data sets whose forest explains less than half of the variance (out of bag) are left out and counted.
- **Ways:** (1) random search, whole space; (2) Bayesian optimisation, whole space; (3) random search in the box; (4) Bayesian optimisation in the box; (5) Bayesian optimisation in the ellipsoid; (6) Bayesian optimisation in the whole space, started with draws from the box with `top_runs`; (7) only draws from the box with `top_runs`.
- **Budget:** 30 evaluations, of which the first `max(6, 2 * p)` are the start design; 3 repetitions. The ways share seeds.
- **Measure:** regret after 5, 10, 20 and 30 evaluations: 0 = best value of the forest found on a large sample and by all ways, 1 = median of the past configurations. Averaged over repetitions, then compared per data set.
- **Main comparisons:** (4) with (2), and (6) with (2), after 10 and after 30 evaluations: median gain with a 95% interval, and share of data sets with a gain. Everything else is description.
- Results are reported whatever they are. Defaults are not changed because of them.

**Results.** `data-raw/transfer_benchmark.R` and `.csv.gz`; 93 data sets, 15 of them left out because the forest explains too little: 14 of 15 for XGBoost (its runs also vary hyperparameters that our search space leaves out) and one for decision trees. So XGBoost is practically not tested. Mean regret on the other 78:

| Evaluations | Random, whole | Random, box | BO, whole | BO, box | BO, ellipsoid | BO, started in box | Draws, `top_runs` |
|---|---|---|---|---|---|---|---|
| 5 | 0.306 | 0.232 | 0.306 | 0.232 | 0.199 | 0.221 | 0.221 |
| 10 | 0.194 | 0.150 | 0.147 | 0.089 | 0.090 | 0.070 | 0.129 |
| 20 | 0.110 | 0.094 | 0.051 | 0.052 | 0.051 | 0.030 | 0.083 |
| 30 | 0.091 | 0.082 | 0.035 | 0.043 | 0.041 | 0.023 | 0.072 |

Gain over Bayesian optimisation in the whole space, per data set:

| Way | After | Median gain (95% interval) | Better / worse | Better / worse by more than 0.05 |
|---|---|---|---|---|
| only the box | 10 | 0.003 (0.000 to 0.045) | 60% / 31% | 28 / 7 of 78 |
| only the box | 30 | 0.000 (0.000 to 0.001) | 49% / 37% | 3 / 7 of 78 |
| started in the box | 10 | 0.003 (0.000 to 0.033) | 55% / 36% | 27 / 6 of 78 |
| started in the box | 30 | 0.000 (0.000 to 0.002) | 55% / 28% | 2 / 2 of 78 |

- **For a typical data set there is no clear gain** over Bayesian optimisation; both intervals touch 0. The better means come from some data sets with a large gain at the start, above all decision trees (half of the large gains after 10 evaluations), for which the tie rule was made. Their space also has `cp` on a linear scale, where a log scale alone helps as much. Without them, the means after 10 evaluations are 0.091 (whole), 0.088 (box) and 0.074 (started in the box), and the median gain of the last is 0.000 (-0.001 to 0.004).
- **Staying in the box can hurt later:** after 30 evaluations it is clearly worse on 7 data sets whose best area it misses, and for most there is no difference. The slightly worse mean (0.043 against 0.035) comes from two of them.
- **Starting in the region and then searching everywhere** keeps the early gain and is rarely clearly worse (6 of 78 after 10 evaluations, 4 of them random forests; 2 of 78 after 30). This is what the documentation recommends for Bayesian optimisation.
- **Random forests** were worse with a region in every way, as in iteration 11. Staying in the box was also worse on average for the polynomial SVM (0.041 against 0.005 after 30 evaluations) and for nearest neighbours (0.030 against 0.000).
- **Limits:** a forest instead of real training; small differences after 30 evaluations may be its noise; a cheap search for the next point (1000 random points); in 78 of 5520 steps in the box, the Gaussian process failed and a random point was used, all for nearest neighbours, whose box has fewer than 30 different values. (4) and (6) differ in two things: where they search after the start, and the draws of the start (even against `top_runs`).

### Weighted draws and similar tasks (2 January 2027)

Same surrogate benchmark, all data sets of the seven algorithms: 140 pairs of algorithm and data set after leaving out 22 with a poor forest (21 of 22 for XGBoost). 62 of them were not in the transfer benchmark. Scripts: `data-raw/weighted_study.R` and `data-raw/similarity_study.R`.

**1. Weights instead of limits.** Settings fixed before the run. Mean regret:

| Way | 5 draws | 10 | 20 | 30 |
|---|---|---|---|---|
| Even, whole space | 0.327 | 0.184 | 0.135 | 0.114 |
| Box, even | 0.190 | 0.127 | 0.080 | 0.067 |
| Box, `top_runs` | 0.167 | 0.098 | 0.075 | 0.058 |
| Box, `top_runs`, 25% from the whole space | 0.177 | 0.096 | 0.067 | 0.052 |
| **Weighted, 25% even** (`LearnerSubspaceDensity`) | 0.157 | 0.099 | 0.061 | 0.049 |
| Stretched space (the box takes more room) | 0.205 | 0.123 | 0.079 | 0.062 |

- Against the box with `top_runs`, the gain after 20 draws is 0.015 (95% interval 0.001 to 0.031) on all pairs, but 0.000 (-0.009 to 0.009) on the 62 new ones. So: as good as the best region, not clearly better.
- For random forests (8 data sets) it is the only way that clearly beats the whole space after 20 draws: 0.206 against 0.271 (gain 0.064, 0.003 to 0.125), box 0.315. At 5 and 30 draws the gain is not certain, and with 50% even draws there is none.
- Over all pairs, 25% and 50% even draws differ little. So did 10% in a scratch run that was not kept.
- **With Bayesian optimisation** neither the stretched space nor piBO (expected improvement times the density, fading out) was better than starting in the box and then searching everywhere: 0.025, 0.026 and 0.024 after 30 evaluations, whole space 0.038. Both are left out of the package.
- On these 140 pairs, starting in the box beats plain Bayesian optimisation after 30 evaluations by 0.015 on average (0.004 to 0.027; clearly better on 10, clearly worse on 2), with a median of 0. Most of this is decision trees.

**2. Similar past tasks.** About 20 variants were compared on the 78 old pairs; the choice was then checked once on the 62 new ones. Draws with 25% even; weights updated after 5, 10 and 15 draws. Mean regret on the 62 new pairs:

| Past tasks count | 5 draws | 10 | 20 |
|---|---|---|---|
| all the same | 0.143 | 0.088 | 0.060 |
| by the order of the first tries (chosen) | 0.141 | 0.083 | 0.051 |
| by size, number of features, class balance | 0.141 | 0.091 | 0.063 |
| upper limit: true similarity known | 0.103 | 0.067 | 0.048 |

- **Repeated with the functions of the package** (`data-raw/similarity_check.R`, 25 repetitions, same 62 pairs, three learners). Mean regret with equal weights, with weights for similar tasks, and the gain with its 95% interval:

  | Learner | 10 draws | gain | 20 draws | gain |
  |---|---|---|---|---|
  | Box, even | 0.105 to 0.099 | 0.006 (0.001 to 0.011) | 0.070 to 0.059 | 0.011 (0.005 to 0.019) |
  | Box, `top_runs` | 0.085 to 0.080 | 0.006 (0.000 to 0.012) | 0.061 to 0.050 | 0.010 (0.003 to 0.020) |
  | Weighted draws | 0.088 to 0.084 | 0.004 (0.000 to 0.009) | 0.059 to 0.055 | 0.004 (-0.001 to 0.009) |

  So the gain of 0.009 for weighted draws in the first study (10 repetitions) was partly luck. Regions profit more, because they cannot draw outside when the past tasks do not fit. The median gain is below 0.002 everywhere. The 62 pairs cover only four algorithms (glmnet, rpart, two SVMs).
- **Properties of the data sets did not help.** They are not in the package, but users can pass their own weights.
- Taking the best own tries into the density as well gave a tiny extra gain on the old pairs (0.050 to 0.049). Left out to keep it simple.
- **With Bayesian optimisation** (scratch run, not kept; 10 start points, weights after the first 5): better after 10 evaluations (0.075 against 0.094), no difference from 20 on.
- **Known limits:** one task always gets the largest weight, even if none is similar; the kernel width follows the overall spread, so good areas far apart are smoothed together.

## 7. Iterations

Each ends with `devtools::check()` at 0 errors, 0 warnings, 0 notes and green CI. Size is relative effort: S, M, L.

| # | Iteration | Size | Done when |
|---|---|---|---|
| 0 | **Housekeeping.** Move the GitHub release 0.2.2 to the tag `v0.2.2-legacy`, mark it as legacy, then remove the misleading tag `v2.2.0`. Create the milestone and issues. | S | Milestone and issues exist; the highest version tag is 0.2.x |
| 1 | **Scaffold and CI.** Clean package, new DESCRIPTION, `R CMD check` on Linux, macOS and Windows with R release, oldrel and devel. **Weekly scheduled run** to catch the next CVXR-style break (GitHub runs it only once the workflow is on `main`, pauses it in public repositories after 60 days without activity, and it helps only from the iteration that adds CVXR to Imports). | S | Empty package is green everywhere |
| 2 | **Scaling layer.** `ParamSet` to `u` and back; double, integer, log scale. Clear error for unknown transformations. | M | Round trips exact to 1e-10 |
| 3 | **TaskSubspace.** `direction`, `task_col`, `by`, top selection, task weights. | M | Minimising `1 - auc` selects the same rows as maximising `auc` |
| 4 | **Region geometry.** Internal box, parallelotope and ellipsoid: contains, margin, volume, sample, bounds, cube mapping. No CVXR. | L | Known shapes recovered; samples uniform and inside |
| 5 | **Learner base and Box.** Settings, predict, bounds, outliers. Box discards outliers directly, without a solver. | L | Result unchanged when units are rescaled; Box recovers the known area of Adam in `benchmark_data` |
| 6 | **Ellipsoid.** Own solver for the smallest ellipsoid with `min_width`, and direct discarding of outliers. | M | Axes 3 and 1 recovered; constant column works |
| 7 | **Parallelotope.** Generalise the solver of iteration 6 to the infinity norm (a scratch test worked). Convex fit in each candidate frame, keep the smallest, then turn its axes. | M | Never larger than Box or Polygon fitted on `u` (hard constraints, 1% tolerance); area varies by less than 5% when a true rectangle is rotated |
| 8 | **mlr3 outputs.** `as_search_space`, `as_param_set`, `as_sampler`, `as_design`, including `by`. | L | Random search, grid search, MBO and hyperband each finish a small run |
| 9 | **Archive import.** | S | Tune, import, learn, tune again in under 15 lines |
| 10 | **Validation.** `resample_subspace`, `tune_subspace`. | M | Regret, coverage and volume for all three algorithms in section 6, with intervals; default for `max_outlier_frac` chosen |
| 11 | **Densities.** | M | Draws follow the intended density; better than even draws on algorithms that were not used for choosing it |
| 12 | **Methods and plots.** `print`, `summary`, `coef`, `autoplot`, coverage-volume plot. | M | Same `coef` structure for all learners |
| 13 | **Documentation.** Two short vignettes (get started; choose a region) and longer website articles. Migration table. Runnable examples. | M | No `\dontrun` left |
| 14 | **0.9.0 release candidate.** GitHub release, API freeze, the transfer benchmark from section 6 with Bayesian optimisation, outside testers. | M | Four weeks without a breaking change |
| 15 | **1.0.0 on CRAN.** | S | Accepted |

**Who does what:** subagents with models matched to the task; see `CLAUDE.md`. Opus writes the mathematical core and reviews every iteration, Sonnet writes specified code and documentation, Haiku does mechanical work.

**Critical path:** 1 to 8. Iterations 2 and 4 carry the maths, so take the most care there.

**If time runs short:** iterations 10 and 11 are in the package, so move the plots of iteration 12 to 1.1 first. Keep `print`, `summary` and `coef`.

**Why 0.9.0 first:** 1.0.0 signals a stable API. The April plan chose 0.3.0 precisely to stay flexible; the release candidate gives you that phase without an extra CRAN submission.

## 8. Dependencies

- **Depends:** R (>= 4.2.0), tested on GitHub
- **Imports:** R6, checkmate, data.table, paradox (>= 1.0.1).
- **Compiled code:** one C file, `src/enclose_points.c`, for the solver of the ellipsoid and the parallelotope. It uses nothing but R's own API, so there is no dependency. `R/enclose_points_r.R` is the same solver in R: the fallback if compiling fails, and the reference in the tests. Everything else stays in R
- **Suggests:** bbotk, mlr3, mlr3tuning, mlr3hyperband, rpart, ggplot2, knitr, rmarkdown, testthat (>= 3.0.0), withr
- **Removed:** knitr (from Imports), generics, patchwork, scales

## 9. CRAN checklist

- [ ] `devtools::check(args = "--as-cran")` clean on R release and devel
- [ ] `devtools::check_win_devel()`, `devtools::check_mac_release()`, `rhub::rhub_check()`
- [ ] Every example under 5 s, no more than two cores, no `\dontrun`
- [ ] Tests in CRAN mode: about 75 s on a slow two-core machine after iteration 13, no single test above 2.5 s. Move more to `skip_on_cran()` if CRAN complains
- [ ] Suggested packages guarded with `requireNamespace()` in examples, tests and vignettes
- [ ] `\value` in every exported Rd file
- [ ] DESCRIPTION: Title in title case, method reference `Perrone et al. (2019) <doi:10.48550/arXiv.1909.12552>`, `URL` and `BugReports`
- [ ] New website published (only then do the links in README and vignettes work), and the sentence about it removed from the README
- [ ] `cran-comments.md`, `NEWS.md`, `inst/CITATION`, `urlchecker::url_check()`
- [ ] Reread the CRAN policy on submission day

## 10. Decisions

**Frozen from 0.9.0 on:** exported functions, names and order of arguments, defaults, fields and methods of the learners and of `TaskSubspace`, names of result columns, error instead of silence for unused arguments. Tables may gain columns. Free to change: everything not exported, wording of messages and printed output, looks of plots, speed. A breaking change before 1.0.0 starts the four weeks again.

1. **Agreed:** the API breaks without wrappers.
2. **Agreed:** Polygon stays as the middle ground, renamed `LearnerSubspaceParallelotope` and fitted in several frames.
3. **Decided in iteration 14:** R >= 4.2. The 4.3 came from CVXR, which is no longer used. Older than 4.2 makes no sense, because ggplot2 needs S7, and S7 needs 4.2.

## References

- Perrone et al. (2019), Learning search spaces for Bayesian optimization. https://arxiv.org/abs/1909.12552
- Kühn et al. (2018), Automatic Exploration of Machine Learning Experiments on OpenML. https://arxiv.org/abs/1806.10961
- Li et al. (2022), Transfer Learning based Search Space Design for Hyperparameter Tuning. https://arxiv.org/abs/2206.02511
- CVXR migration guide. https://cran.r-project.org/web/packages/CVXR/vignettes/whats_new.html
- CRAN policy. https://cran.r-project.org/web/packages/policies.html
