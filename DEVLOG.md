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
