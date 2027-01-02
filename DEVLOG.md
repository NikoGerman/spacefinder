# Development log

## Iteration 1: scaffold and CI (31 December 2026)

**Planned:** remove the old implementation, start from a clean package and add
`R CMD check` on Linux, macOS and Windows with a weekly scheduled run.

**What happened:** the old code, tests, vignettes and README figures were
removed (still at tag `v0.2.2-legacy`). The package now holds only
`benchmark_data`, its documentation and tests. DESCRIPTION lists no Imports yet;
each one is added when first used. The GitHub Actions workflow is written but
has not run.

**Example:** the old help page called `max_depth` an integer with one range per
task. The data store it as a double, and each combination of task and optimizer
has its own range. The new help page and tests follow the data.

**Review:** an independent review found that the first version of the new help
page still placed the good areas relative to each task's range. They are at the
same absolute position in all tasks. The tests now check this.

## Iteration 2: scaling layer (31 December 2026)

**Planned:** map hyperparameters from the original scale to `u` in [0,1]^p and
back, for doubles and integers on linear or log scale, with clear errors for
every other kind of `ParamSet`.

**What happened:** `R/scaling.R` holds five internal functions:
`assert_scalable_space()`, `scaling_spec()`, `to_unit()`, `unit_to_internal()`
and `unit_to_original()`. Nothing is exported yet. checkmate, data.table and
paradox are now in Imports, and withr is in Suggests for the tests. A `ParamSet`
with set values is rejected, because paradox would overwrite those columns.

**Changed after the first version:** integers were first scaled by their bounds
and rounded. Uniform `u` on `p_int(1, 3)` then gave 25%, 50% and 25%, while
paradox draws one third each. Now every integer owns a cell of equal width and
data sit at the cell centres, which gives one third each.

**Example:** paradox turns `p_int(1, 100, logscale = TRUE)` into a continuous
parameter and truncates `exp(x)`. In floating point `exp(log(k))` can fall just
below `k`: storing `k` as `log(k)` returned the wrong integer for 455,839 of the
first 1,000,000 integers. Storing it as `log(k + 0.5)` returned all of them.

**Review:** the independent review found no error in the maths. It found that
`integer64` columns, common in database imports, were read as zero without a
message. They are now refused with a hint. It also found that the upper edge of
an integer cell decodes to the next integer, which matters for region bounds.

## Iteration 3: TaskSubspace (31 December 2026)

**Planned:** a task class with a required `direction`, optional `task_col` and
`by`, top selection per group and equal task weights.

**What happened:** added the exported `TaskSubspace` class and the
`as_task_subspace()` generic, with R6 in Imports. The object is read-only and
returns copies of its data. Weights sum to 1 within each `by` level. The
internal `top_unit()` hands the selected points in `u` to the learners to come.

**Example:** `0.07 * 100` is `7.000000000000001` in floating point, so a plain
`ceiling()` keeps 8 of 100 rows instead of 7. The product is shrunk by a
relative 1e-12 first.

**Review:** the selection matched an independent base R version in 1500 random
cases. The review found that a data column named `selected` broke `$top()`,
because data.table looks up names among the columns first, and that scores equal
up to floating point error were not treated as ties. Both are fixed and tested.

## Iteration 4: region geometry (31 December 2026)

**Planned:** internal boxes, parallelotopes and ellipsoids in `u` with
membership, margin, bounds, volume, uniform sampling and the map from the cube,
plus a helper that widens boxes to whole integer cells.

**What happened:** `R/region.R` holds a region as a plain list, defined by
`z = A u + b`. Nothing is exported and no solver is used. The volume inside the
bounds is exact for boxes and for regions inside the cube, and otherwise counted
on a fixed point sequence that leaves the random number generator alone.

**Review:** no error in the maths. The first volume method averaged exact shares
along lines and was more accurate than needed. The review showed that counting
2^17 points gives an error of about 1% at worst for fitted regions, with far less
code, so it replaced the first method. The review also found that very large
integers in a narrow log range could decode to a neighbour. That is fixed.

**Integer cells:** a box through the stored values 4 and 6 of `p_int(1, 10)`
draws them half as often as 5 (25%, 50%, 25%). Widened to whole cells, each gets
one third. Pulling the bounds in by 1e-6 of the cell width is not enough for
huge log-scale ranges: between 10 million and the largest integer, 12% of the
upper ends (integers drawn evenly on the log scale) still decoded to the next integer. The gap is now at least as large as the
rounding error.
Tilted shapes stay as they are: fitting them to whole cells made them larger and
less precise.

**Example:** 0 on a log scale is stored exactly on the edge of its cell, so the
inward pull puts it just outside the box. `region_contains()` therefore accepts
points up to 1e-5 of the half-width outside.

## New benchmark_data (31 December 2026)

**Planned:** the script behind the old simulated data is lost, so make a new set
that can be reproduced and has a known answer.

**What happened:** `data-raw/benchmark_data.R` simulates ten tasks of different
size and difficulty with one known good area per optimizer: a box, a diagonal
ellipse and two discs. A few runs far away look good by chance.

**Example:** the best 10 percent of the Adam runs span `max_depth` 1 to 19,
although the good area is 5 to 12. Only seven misleading runs cause this, which is why
learners need to discard outliers.

## Iteration 5: learner base and Box (31 December 2026)

**Planned:** a common base class for all learners and the Box learner, which can
discard outliers. The plan had foreseen a solver with a penalty `lambda` for this.

**What happened:** Box discards outliers directly, up to `max_outlier_frac` of the
total weight, and needs no solver. The search (`R/trim_box.R`) repeatedly
replaces the interval of one parameter by the shortest one that still keeps
enough weight, from two starting points. The solver and `lambda` move to
iteration 6.

**How good the search is:** with one parameter it is exact. On 2600 random cases
with 12 to 14 points and 2 or 3 parameters, compared with trying all boxes, it
found the smallest box in 97.5%, was 0.2% larger on average and 37% at worst. On
`svm_runs` (676 points) with a limit of 0.1 it is 0.1% larger than the smallest.
5000 points with 10 parameters take up to 1 second at the default limit and about
2.5 seconds at the largest limit of 0.5.

**First idea that was not enough:** cutting off one end after the other, always
the best ratio of volume to weight, and stopping there. In 60 random
cases with 12 points, 3 parameters and a cluster of good points this found the
smallest box in only 23%, and the boxes were 48% larger on average.

**Example:** covering all of the best 10 percent of the Adam runs in
`benchmark_data` takes 70% of the search space. With `max_outlier_frac = 0.05` the
box drops exactly the seven misleading runs and has `max_depth` 5 to 12, the true
range, and `learning_rate` 1.06e-4 to 9.65e-3 (truth: 1e-4 to 1e-2). With 0.1 it
also drops eight good runs and becomes slightly too small.

**Review:** the review found no error in the maths, but more search code than
needed. A shortcut that merged points in the middle saved little time and is
gone. A comparison during the clean-up then showed that rounding in this shortcut
could stop training with an error on large data at the largest limit of 0.5. A third
starting point and a second round of reopening are gone too. Boxes are 0 to 2%
larger on average as a result. The review also asked for tests that fail when
single parts of the code are wrong.

**Effect on real data:** the review measured regret on `svm_runs` (28 data sets, 8
folds, median after 5 random configurations, `top_frac` 0.1, 0 is best). The full
space gives 0.27.

| `max_outlier_frac` | 0 | 0.05 | 0.1 | 0.2 | 0.3 |
|---|---|---|---|---|---|
| Regret | 0.26 | 0.19 | 0.16 | 0.10 | 0.08 |

The 90% quantile is best at 0.2. The default stays 0.1 until iteration 10.

## Iteration 6: Ellipsoid (31 December 2026)

**Planned:** a learner that fits the smallest ellipsoid with CVXR, with a penalty
`lambda` chosen so that `max_outlier_frac` is respected.

**What happened:** `LearnerSubspaceEllipsoid` needs neither CVXR nor `lambda`. Two
ways were compared first. (a) The plan: 16 values of `lambda`, take the largest
one that respects the limit, then fit again to the points inside. (b) Discard
points directly, as Box does, and compute each smallest ellipsoid with our own
Newton solver (`R/enclose_points.R`). On 24 combinations of data set and limit, in
2 to 10 dimensions, (a) was never smaller, 17% larger in the median and 4.3 times
as large at worst, because a penalty rarely uses the whole limit. A stronger
version of (a), which fills the limit for every `lambda` and takes the best,
comes closer: 2% larger in the median, 1.5% smaller at best and 2.4 times as large
at worst. CLARABEL also failed on some problems, so SCS had to take over. The
package uses (b), and CVXR is not a dependency.

**How good the solver is:** a lower bound from the dual problem proves each result.
On 1500 random cases (1 to 10 parameters, 1 to 400 points, also constant,
collinear, equal and integer data) the volume was about 0.0002% above it at most (0.005% in
the harder cases of the review). CVXR
gives the same volumes.

**How good the search was at first:** compared with trying all choices of points, it found
the smallest ellipsoid in 96% of 180 random cases with 12 points and 2 parameters
(0.3% larger on average, 23% at worst), and in 88% of 180 cases with 11 points and
3 parameters (2.1% larger on average, 66% at worst). At a limit of 0.1 it was at
most 3% larger. The bad cases have a higher limit and few points left (6 to 9);
the slow tests contain one that is 83% larger.

**Review:** the review compared the solver with CVXR on 120 further cases, and CVXR
never found a smaller ellipsoid. It found one failure: for `min_width` near 1e-4
the solver could stop with an error, because the points were not centred before
solving. That is fixed (12 failures in 400 hard cases before, none now). It also
showed that the search missed more than stated above, also with 40 to 200 points.
The search now has additional starts around single points. On 120 new small cases it
found the smallest ellipsoid every time (92% before), and on 25 sets of 60 to 300
points it was up to 16% smaller and never larger. Rare bad cases remain: with 8
points of which 4 may be left out, one result is 6 times too large.
`svm_runs` takes about 0.6 seconds, 5000 points with 10 parameters about 3.5
(faster since 1 January 2027, see below).

**Example:** the good area of SGD in `benchmark_data` is an ellipse with semi-axes
0.42 and 0.12 at 45 degrees. With `max_outlier_frac = 0.05` the learner finds 0.42
and 0.11 at 45 degrees and leaves out both misleading runs, but also six good
ones. With 0.1 it leaves out 14 good runs and becomes slightly too small.

**Found on the way:** the solver stopped when `n / t <= gap` with `t = n / gap`.
In floating point `7 / (7 / gap)` can be larger than `gap`, and the loop never
ended. A test covers this now. Another surprise: more accurate fits during the
search gave worse results, up to 5% larger on `svm_runs`. A loose fit shows which
points pull hardest, and the search then leaves these out first.

**Effect on real data:** regret on `svm_runs` as for iteration 5 (28 data sets, 8
folds, median after 5 random configurations, mean of 6 random assignments to
folds; 0 is best, the full space gives 0.27). The two shapes do not differ more
than the assignments do.

| `max_outlier_frac` | 0 | 0.1 | 0.2 | 0.3 |
|---|---|---|---|---|
| Box | 0.26 | 0.16 | 0.10 | 0.08 |
| Ellipsoid | 0.27 | 0.16 | 0.10 | 0.09 |

## Iteration 7: Parallelotope (1 January 2027)

**Planned:** a learner for a tilted and sheared box, fitted in three frames (the
original axes, the principal axes, the axes of the smallest ellipsoid), if
possible with the solver of iteration 6 instead of CVXR.

**What happened:** `LearnerSubspaceParallelotope` works without CVXR. The solver
(`R/enclose_points.R`) got an argument `shape`; only the slack of a point and its
derivatives differ between the two shapes. Results for ellipsoids are the same up
to rounding (1e-9). Leaving out points reuses the search of the ellipsoid
(`R/trim_parallelotope.R`): it starts from the points that the ellipsoid search
keeps and from the best box in each frame, fits each start exactly, and improves
each one in its best frame.

**How good the solver is:** on 40 random problems with 1 to 6 parameters, in 23 of
which the minimum width matters (single points, constant columns, few points), the
volume was never more than 0.0001% above that of CVXR. The tests
prove optimality a second way, with a lower bound from the dual problem whose
multipliers do not come from the solver.

**What the review found:** three frames are not enough. If a shape is about equally
long in all directions, its main directions are a matter of chance. A tilted square
came out up to 1.6 times too large, a tilted cube with five parameters up to 5
times. My first test used only a long, thin rectangle, where the frames are easy to
find. Now `turn_frame()` turns the best axes two at a time, in steps from 30 down to
2 degrees. All these shapes are then at most 5% too large. The axes are turned only
where the points spread more than `min_width`. Otherwise a constant parameter gets a
diamond instead of a narrow range.

The review also halved the time: a quick ellipsoid search is enough as a start if
there are more than 30 points.

**How good the search is:** compared with trying all choices of points, it found
the smallest result in 92% of 60 random cases with 8 or 9 points (0.7% larger on
average, 25% at worst).

**What simpler schemes would lose:** the starts alone, without improving them, were
up to 6% too large in 40 cases with 40 points. Before the axes were turned, leaving
out the box starts made results up to 15% larger, and improving only the best start
up to 13%.

**A surprise:** one result was 4% smaller than the "smallest" from trying all
choices, which left out as many points as allowed. The axes depend on the points
that are kept, so keeping one more point can lead to better axes and a smaller
shape. Another one: along a thin diagonal line the best shape is not a narrow
rectangle but a diamond with half its area.

**Example:** 300 random points in a rectangle with half-widths 0.3 and 0.05 (area
0.06) get an area of 0.059 at every angle from 0 to 75 degrees. At 45 degrees a box
needs 0.20 and the best fit in the original axes 0.10.
For SGD in `benchmark_data`, whose good area is a tilted ellipse with an area of
0.158, the learner finds 0.148 with `max_outlier_frac = 0.05` (ellipsoid 0.145, box
0.30). It leaves out both misleading runs and six good ones.

**Speed:** `svm_runs` (676 points) takes 1 to 2 seconds, about twice as long as for
the ellipsoid. 1000 points with 5 parameters take about 5, and 5000 points with 10
parameters about 20. Turning the axes takes most of this time. (Faster since 1
January 2027, see below.)

**Effect on real data:** regret on `svm_runs` as for iteration 6, mean of 2 random
assignments to folds (full space 0.26). The three shapes do not differ clearly.

| `max_outlier_frac` | 0.1 | 0.2 | 0.3 |
|---|---|---|---|
| Box | 0.16 | 0.09 | 0.06 |
| Ellipsoid | 0.16 | 0.08 | 0.08 |
| Parallelotope | 0.15 | 0.09 | 0.06 |

## Iteration 8: mlr3 outputs (1 January 2027)

**Planned:** `$as_search_space()`, `$as_param_set()`, `$as_sampler()` and
`$as_design()`, including `by`, so that random search, grid search, MBO and
hyperband run inside a region.

**What happened:** all four methods exist for every shape, and all four tuners ran.
A single box gives a plain `ParamSet` with narrower bounds, so archives stay
readable. Everything else is a cube of `z1`, `z2` and so on with an
`.extra_trafo`. This function uses base R only and carries its numbers with it, so
it works in parallel workers and from saved files even without spacefinder. It
takes about 0.1 ms per configuration, less than paradox's own overhead. MBO was
tested by hand with a small surrogate (bagged trees), because the usual ones need
packages that were not available.

**Example:** past runs of a decision tree, learned with a box and an ellipsoid, then
hyperband on `sonar` with `xval` in the role of a budget (it does not change the
result, this only tests the mechanics): 35 evaluations with budgets 1, 2, 4 and 8,
all inside the region, both with `$as_sampler()` and with the budget added to the
search space by `c()`.

**Points outside the bounds:** the plan was to clip `u` to [0, 1]. If a tilted
region sticks out of the search space, the clipped point can lie outside the
region. This did not happen for `svm_runs` and `benchmark_data`, but in 57% of 143
random fits near the bounds (0.1% of the points in the median, 15% at worst). Such
points now move from the clipped position towards an inner point until they are in
the region. The inner point is the centre. The review showed that the centre of a
parallelotope can lie outside the bounds with three or more parameters, so then it
is the mean of points that are in both.

**Review:** no critical finding. All tuners ran. The review corrected the help: with
a tilted region, rounding integers often gives configurations that `$predict()`
calls outside (up to a third of them if an integer has only five values).

**Found on the way:** paradox 1.0.1 adds a prefix twice if a search space has an
`.extra_trafo` (`ps_union(list(m = s))` returns `m.m.a`), so prefixes for
pipelines must be in the names from the start. And the archive of mlr3tuning shows
the real values only with `unnest = "x_domain"`; a first test missed this,
because `all(NULL >= 1)` is `TRUE`.

## Iteration 9: archive import (1 January 2027)

**Planned:** `as_task_subspace()` for tuning archives, tuning instances,
`AutoTuner`s and named lists of them, so that tune, import, learn and tune again
takes under 15 lines.

**What happened:** all work, and the loop in the README takes 12 lines. The methods
only read fields of the objects, so there is no new dependency. Values come from
`x_domain`, never from the archive columns, which are logged for log scales. A
learned or otherwise transformed search space needs `param_set`. With hyperband,
only evaluations with the highest budget are used, and budget parameters are not
compared between archives. A task of a list with only failed runs is an error
rather than being dropped. Asynchronous archives are tested with a stand-in,
because a real one needs a Redis server.

**What the review found:** no wrong values. But runs searched inside a learned box
looked like any other runs, so the next region could never become wider than the
box. Learned limits now carry the tag `"learned_region"`, and the import asks for the
original search space. Several messages now say what to do, for example for a
hyperparameter that depends on another one.

**Example:** hyperband on `sonar` with `xval` as budget gave 35 evaluations, of
which 8 had the highest budget and were imported. A second round inside the
learned ellipsoid, imported together with the first and `param_set`, gave 16 of
70.

## Faster training (1 January 2027)

**Planned:** training should not make anyone wait. Port the solver to C, then reduce
what is left.

**What happened:** over 90% of the time went into thousands of tiny problems, where
R spends most of it on calling functions. `enclose_points()` is now plain C99
(`src/enclose_points.c`). It needs no library, not even BLAS: the matrices are so
small that simple loops are fast enough, and the result does not depend on which BLAS
R uses. The solution is the same: on 600 random problems, many of them without an
extent in some direction, the log volume differs from that of the old solver, which
now lives in the tests, by at most 0.0000004, and no constraint is violated.

What else helped:

- **Fewer steps.** When the barrier gets weaker, Newton's method first goes much too
  far and then needs many short steps. A primal-dual step, which also estimates how
  strongly each point pulls, needs 35 to 45% fewer.
- **Turning the axes** measures how far out the points are once per frame, not once
  per attempt. A frame that is clearly worse than the best one is no longer solved
  to the end.
- **The box search** looks only at points near the ends of a range. The others cannot
  be left out anyway, and the result is identical.
- **Rough boxes** are enough as starts in tilted frames.

Seconds for training, both versions measured on the same machine one after the other,
`max_outlier_frac = 0.1`, uniform random data except for `svm_runs`:

| | Box | Ellipsoid | Parallelotope |
|---|---|---|---|
| `svm_runs` (676 points, 2 parameters) | 0.04, now 0.03 | 0.75, now 0.11 | 1.31, now 0.11 |
| 1000 points, 5 parameters | 0.05, now 0.04 | 1.29, now 0.24 | 4.70, now 0.32 |
| 1000 points, 10 parameters | 0.11, now 0.09 | 4.08, now 0.74 | 12.7, now 1.1 |
| 5000 points, 10 parameters | 0.35, now 0.22 | 1.93, now 0.66 | 20.2, now 2.1 |

**Are the regions as small as before?** On average, yes. The first fast version gave
ellipsoids that were 0.1% smaller on average in 160 random sets (at most 4% larger
and 7% smaller), but single parallelotopes that were up to 32% larger. I first
blamed chance. The review found the real reason: some starts had been left out. With
up to 100 points they are back, because they cost little there. In 72 new sets
(uniform, clustered, integer, correlated; 2 to 10 parameters, 20 to 500 points) the
parallelotopes are now 0.4% smaller on average than with the old version. Two are
more than 3% larger (15% at worst, both with 60 points and 10 parameters), six more
than 3% smaller (19% at most). Training took 0.2 instead of 2.3 seconds on average.

On the real data nothing changed: the regret on `svm_runs` is the same as in
iteration 7 for the box and the parallelotope, and within 0.01 for the ellipsoid.

**Example:** learning a parallelotope from `svm_runs` takes 0.11 seconds instead of
1.3 and gives the same volume, 0.5583.

**What did not help:** starting a turned frame from the region of the previous one
saves hardly any steps. Leaving out the box starts with thousands of points would
halve the time, but made single regions up to 74% larger.

**Found on the way:** learning an ellipsoid or parallelotope from exactly 7 points
with a single parameter stopped with an error, because the old solver selected more
points than there were. This is fixed and tested. Running the tests takes
about 50 seconds as on CRAN (89 before), although four slow tests now run there too.

## Two solvers (1 January 2027)

**Planned:** Niko asked for the R solver as a fallback if compiling the C code
fails, with a message, and for a choice between the two.

**What happened:** the script `configure` compiles the C code once as a test. If that
fails, it sets `src/` aside, so R installs the package without it. A message appears
during the installation and when the package is attached. The setting `solver` of the
ellipsoid and the parallelotope chooses between `"auto"`, `"C"` and `"R"`. One GitHub
job now runs all checks with a broken compiler.

**Limits:** the script cannot help where R stops before it runs: on Windows without
Rtools, and on Linux without the program `make`. The packages remotes, pak and
devtools also stop first if there is no compiler, which the new GitHub job showed;
`install.packages()` does not. In the first two cases, the options `--no-configure
--no-libs` install the package without the C code. Ready-made packages from CRAN
contain it, so most users will never notice any of this.

**Do both give the same regions?** Without outliers yes, in 49 of 50 cases (one
parallelotope was 6% smaller with R). With outliers, 12% of the regions differed by
more than 0.1% in size, by 6% at most and in both directions. The searches for
outliers use rough solutions, which differ a little, and then sometimes leave out
other points. R takes 3 to 11 times as long.

**Example:** a parallelotope from `svm_runs` takes 0.15 seconds with C and 1.4 with R.

## Iteration 10: validation (1 January 2027)

**Planned:** `resample_subspace()` and `tune_subspace()`: leave a past task out,
learn from the others and see how the region does on it; then choose shape and
settings from that, and the default of `max_outlier_frac`.

**What happened:** the regret is computed exactly instead of by simulating random
search: the best of `k` runs drawn with replacement has a known expected value.
A held-out task without any run inside the region counts as "no gain", and tasks
whose runs are all equally good are left out. The interval of the median gain
comes from the sign test, so nothing depends on random numbers. With a `by`
column, `tune_subspace()` averages the levels of each task first, so that the
tasks remain the independent units.

**Study on real data:** 85 data sets and three algorithms (SVM, glmnet, XGBoost),
each data set left out once (ROADMAP section 6). With 5 random configurations, a
region with the default settings beats the full search space on 92 to 100% of the
data sets. The shape hardly matters.

The review checked that the method does not flatter: with results shuffled at random
the gain is about 0. The best of many combinations still shows a gain by chance, so
`tune_subspace()` now prints its interval and says if there is no clear benefit.

It also changed a plan: my favourite default for `max_outlier_frac` was 0.2, because
it was best with 5 configurations on `svm_runs`. With 20 or more configurations, and
on average over all three algorithms, it is worse than 0.1. It helps most data sets a
little, but cuts off the best area of a few unusual ones. So 0.1 stays.

**Example:** on `svm_runs`, leaving one data set out at a time, 5 random
configurations inside a box with the default settings have a median regret of
0.15, against 0.26 in the whole search space. The median gain is 0.09 (95%
interval 0.07 to 0.13).

## Iteration 11: densities (1 January 2027)

**Planned:** a setting `density` that draws more configurations where past runs were
good, instead of evenly across the region.

**What happened:** `density = "top_runs"` draws half of the configurations evenly and
the other half close to past top configurations. Each of these has a small bell-shaped
hill around it, cut off at the edge of the region, and the best ones of each task have
the highest hills. The first plan was one Beta distribution per axis. Hills work for
every shape in the same way and can follow two separate good areas.

The default is still `"uniform"`. For the same seed, its draws and the results of
`resample_subspace()` and `tune_subspace()` are identical to those of the previous
version. This was compared on `svm_runs` and `benchmark_data` with all shapes, for
`tune_subspace()` on `svm_runs` with the box and the ellipsoid.

- **Only for `$as_sampler()` and `$as_design()`.** With a search space, the tuner
  decides where to look, so `$as_search_space()` and `$as_param_set()` say that the
  density has no effect there. The help page shows how to use the draws for random
  search, hyperband and as a start for Bayesian optimization. The first two were run as
  printed, the third with another model, because DiceKriging is missing here.
- **Validation:** `resample_subspace()` now picks held-out runs with the probability
  that the density gives them. The expected best of several draws is still exact, so the
  result does not depend on chance.
- **Comparing both values** in `tune_subspace()` learns each region only once.

**Does it help?** Measured on 162 pairs of algorithm and data set:

| Shape | Configurations | Whole space | Even draws | `top_runs` | Gain (95% interval) | Better on |
|---|---|---|---|---|---|---|
| Box | 5 | 0.33 | 0.28 | 0.23 | 0.051 (0.030 to 0.069) | 83% |
| Ellipsoid | 5 | 0.33 | 0.27 | 0.23 | 0.038 (0.016 to 0.054) | 80% |
| Parallelotope | 5 | 0.33 | 0.27 | 0.23 | 0.040 (0.018 to 0.058) | 80% |
| Box | 20 | 0.13 | 0.13 | 0.098 | 0.028 (0.020 to 0.035) | 82% |
| Ellipsoid | 20 | 0.13 | 0.12 | 0.100 | 0.022 (0.015 to 0.028) | 77% |
| Parallelotope | 20 | 0.13 | 0.12 | 0.096 | 0.025 (0.018 to 0.032) | 78% |

(Mean regret over seven algorithms, each counting the same.)

**How the decision was made.** I first wanted to drop densities. In a test on three
algorithms, with a rule fixed beforehand, the planned Beta distributions failed: they
helped with 5 configurations, but not clearly with 20. The review of this test found a
mixture with even draws that looked better, but only after about 60 attempts on the same
data. So I tested this one mixture on four algorithm setups that had not been used. It
passed clearly: better on 87% of the data sets with 5 configurations and on 84% with 20.
Only then did I build it, with hills instead of Betas, because these also help
ellipsoids. The change was compared on all seven algorithms, so the table is a little too
good; most of it comes from the four new setups, though.

**The same data show where regions do not help.** With 20 even draws, a box is on average
worse than the whole space for random forests (0.28 against 0.19, 8 data sets) and
nearest neighbours (0.08 against 0.05, 10 data sets). Their data sets have no good area in
common. The learned regions are then large, with 77 and 89% of the space, against 35 to
68% for the others. So a large region is a warning.

**How do we know that the draws are right?** For five regions, two of which reach beyond
the bounds, 20,000 draws agree with the density added up on a fine grid (chi-square
test). The density itself is compared with the formula written out point by point.

**What it costs:** hardly anything. On `svm_runs`, training takes 0.05 to 0.17 seconds
with and without the density, and 1000 configurations take 4 instead of 3 milliseconds.
If less than one draw in a thousand lands inside the region, past top configurations
themselves are used, so sampling never hangs.

**Example:** the ellipsoid from `svm_runs` has 601 top configurations inside. Of 10,000
draws, 47% have a `cost` above 1 and a `gamma` between 1/256 and 1, against 35% of
even draws. On data sets left out one at a time, the median regret of 5 configurations
falls from 0.15 to 0.12 (whole search space: 0.26).

## Iteration 12: methods and plots (1 January 2027)

**Planned:** `summary()`, `coef()` and plots, with the same `coef` structure for all
learners.

**What happened:**

- **`coef()`** gives `A`, `b` and the centre of each region as list columns, for every
  shape alike. Help and tests compute membership by hand from them.
- **`summary()`** adds the correlation of configurations spread evenly over the region,
  in words. Training now also stores the top configurations and their number per level;
  learners saved earlier still work.
- **Plots** for learners, validation and tuning use ggplot2, which is only suggested.
  With three or more hyperparameters each panel shows the exact shadow of the region on
  two of them. Everything is drawn on the scale from 0 to 1 and labelled with the
  original values, so log and linear axes can stand next to each other.
- The points of the strip for one hyperparameter get heights from a fixed formula, not
  from random numbers, so the user's random numbers stay as they are.

**Example:** on `benchmark_data`, `summary()` of the ellipsoid says for SGD "learning_rate
and max_depth: 0.86 (if learning_rate is higher, good values of max_depth are higher)",
and the plot shows a narrow ellipse along the diagonal.

**After the review** (no error in the calculations, but in the plots):

- Rounded tick labels could repeat or be wrong for narrow ranges, and very large numbers
  overlapped. Labels now get as many digits as needed.
- Plots of one or two hyperparameters are drawn in original values, so own points can be
  added. Panels of three or more keep the internal positions.
- A shadow is now called a shadow in the legend, and the help says that it can be too
  large where the region reaches beyond the bounds of a hidden hyperparameter.
- Five deliberate bugs (such as swapped axes) passed all tests. The tests now compare the
  drawn data with the runs, the region and the results.
- Long names are shortened and wrapped in strips; `summary()` warns about few top runs.

## Iteration 13: documentation (1 January 2027)

**Planned:** two short vignettes (get started; choose a region), website articles, a
migration table, runnable examples, no `\dontrun`.

**What happened:**

- Vignettes "Get started" and "Choose a region", and the article "Move from 0.2.2" with a
  table from old to new names.
- Six more website articles: a complete example, own past runs, tuners, one region per
  level, when a region helps, how it works.
- Writing the complete example uncovered a weakness. Decision trees with different settings
  are often the same tree, so with all ties kept, 44% of the runs counted as "the best 10%",
  and the box covered 63% of the space; now it is 8%. Ties at the cut-off are now kept or left
  out together, whichever comes closer to `top_frac`. Both studies were repeated: big gain
  for decision trees, next to no change for the others, same defaults.
- `summary()` no longer makes much of weak relations (below 0.2: "hardly related").
- 20 slow tests are skipped on CRAN; the rest takes about 75 s here.
- The website is now also built, but not published, for the branch `rewrite`.
- The website has three article menus and a grouped reference index.
- knitr and rmarkdown are new in Suggests, with `VignetteBuilder: knitr`.
- README shortened, and its printed learner output renewed.
- Help pages got links between related pages.
- "Get started" cannot tune an SVM, because e1071 is not installed here. It shows that
  code as not run and does a complete run with a decision tree.

**Example:** tuning a decision tree on `sonar` with 15 random configurations gives a median
AUC of 0.726 in the whole space and 0.753 in the learned box with `top_runs`. A hand-chosen log
scale for `cp` gives 0.751 without past runs.

## Iteration 14: release candidate 0.9.0 (1 January 2027)

**Planned:** freeze the interface, test regions with Bayesian optimisation, release 0.9.0,
find outside testers. In addition two guides: sharing a region, common questions.

**What happened:**

- A reviewer looked only at the interface and found what could not be changed later. For
  example, `$as_design()` returned logarithms in a plain table, and `$predict()` accepted
  them with a wrong answer. It now returns a paradox `Design`. The `by` value is always in
  the column `level`, and unused arguments are an error.
- Saved learners carry the code of their version. Training them again does not help, so
  they now say to create a new one.
- The rules of the benchmark were written down before the first run (ROADMAP section 6).
  For a typical data set a region brings no clear gain over Bayesian optimisation. It
  helps at the start, mostly for decision trees. Staying inside it can hurt later, so the
  advice is now: start in the region, then search everywhere.
- R 4.2 is enough and is tested on GitHub.

**Example:** mean regret after 10 evaluations of Bayesian optimisation: 0.147 in the whole
space, 0.089 only in the box, 0.070 started in the box. After 30: 0.035, 0.043 and 0.023.

### Addition: weighted draws and similar tasks (2 January 2027)

**Planned:** before the freeze, check ideas that would be hard to add later. Niko's idea:
weight the search space instead of bounding it, and let similar past tasks count more.

**What happened:**

- Ideas were tested before they were built, with rules written down first. Weighted draws
  are as good as the best region and rule nothing out. Stretched spaces and piBO gave no
  extra gain and were left out.
- Similar tasks are found from the first tries on the new data set. Size, number of features
  and class balance of a data set did not help.
- The first confirmation looked better than it was. A repeat with the package itself and
  more repetitions showed a real gain for boxes and a small, uncertain one for weighted
  draws.
- GitHub found two errors that did not show up here: R 4.2 drops dimensions in `pnorm()`, and
  on a Mac the order of the rows changed the last bits of a sum and with them the draws.

**Example:** mean regret of a box with `top_runs` after 20 draws on 62 pairs: 0.061 if all
past tasks count the same, 0.050 if similar ones count more.
