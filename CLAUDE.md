# CLAUDE.md: spacefinder

R package that learns promising hyperparameter regions (Box, Parallelotope, Ellipsoid) from past tuning runs and hands them to mlr3 tuners. Target: 1.0.0 on CRAN. Reasons and evidence are in `ROADMAP.md`; read the relevant section before changing a design decision.

## Progress

- [x] 0 Housekeeping
- [x] 1 Scaffold and CI
- [x] 2 Scaling layer
- [x] 3 TaskSubspace
- [x] 4 Region geometry
- [x] 5 Learner base and Box
- [x] 6 Ellipsoid
- [x] 7 Parallelotope
- [x] 8 mlr3 outputs
- [x] 9 Archive import
- [x] 10 Validation
- [x] 11 Densities
- [x] 12 Methods and plots
- [x] 13 Documentation
- [ ] 14 0.9.0 release candidate
- [ ] 15 1.0.0 on CRAN

At the start of a session, name the active iteration. Do not start the next one until the current one meets its "Done when" in `ROADMAP.md`.

## Commands

```r
devtools::load_all()
devtools::document()
devtools::test()
devtools::check(args = "--as-cran")
```

## Subagents and models

The main session plans, delegates, checks results and talks to Niko. Agents live in `.claude/agents/`.

| Agent | Model | For |
|---|---|---|
| `math-coder` | opus | Geometry, solvers, densities, search-space mapping (iterations 2, 4 to 8, 11) |
| `r-coder` | sonnet | Specified package code and CI (1, 3, 9, 10, 12, 14) |
| `docs-writer` | sonnet | Vignettes, README, help pages (13) |
| `chores` | haiku | Checks, logs, NEWS, spelling, renames |
| `reviewer` | opus | Independent review, every iteration |

Rules:

- Each iteration: one coding agent, then `reviewer`, then fixes, then commit.
- Never let an agent review its own work.
- Hand over the iteration number, the files in scope and the "Done when" criterion. Agents start without this conversation.
- Two agents may not edit the same files at once. Run in parallel only for separate files, such as code and documentation.
- Do a change of a few lines directly; an agent costs more than it saves there.
- If `r-coder` fails twice on the same problem, pass it to `math-coder` with both attempts.
- Do not raise a model or effort level without asking.

## Maths: do not deviate

- `x`: paradox internal scale (log scale stays log). `u`: `x` normalised to [0,1]^p by the task's `ParamSet` bounds. `z = A u + b`: canonical space.
- Fit in `u`, never in raw units.
- Top runs: ties at the cut-off are kept or left out together, whichever comes closer to `top_frac`; the best result always stays.
- Box, Parallelotope: `||z||_inf <= 1`. Ellipsoid: `||z||_2 <= 1`. Never apply box logic to the ellipsoid.
- Inverse `u = A^-1 (z - b)`, centre `-A^-1 b`.
- Parallelotope: `A = P V'`, V orthogonal, P symmetric positive definite. Fit P on `u V` for V in original, PCA and ellipsoid axes, then turn the best V; keep the frame with the smallest unclipped volume `2^p / det(P)`. A is not symmetric, and the shape is not a rectangle in general.
- Ellipsoid: A symmetric positive definite. Semi-axes are the eigenvalues of `A^-1`, with no square root.
- Uniform sampling: sample `z` uniformly in the canonical shape, map back, reject points outside [0,1]^p.
- Volume: share of [0,1]^p, clipped to the bounds.
- Integers: every integer owns a cell of `u` and is stored inside it, at `(k - lower + 0.5) / (upper - lower + 1)`, or at the normalised `log(k + 0.5)` on log scale (cells unequal, not the centre). Continuous while fitting, decoded only on output. Test membership with `region_contains()`, never `margin >= 0`, and before decoding. Region bounds never lie exactly on a cell edge (ROADMAP section 3); use `widen_to_cells()` for Box, nothing for the tilted shapes.

## paradox and mlr3 rules

- Samplers inherit from `paradox::Sampler` and implement private `.sample(n)`, returning a `data.table` on the internal scale. Never apply `exp()` there; `Design$transpose()` does it.
- `as_search_space()` returns a `ParamSet` over `z` in [-1,1]^p with `.extra_trafo` mapping to hyperparameters. A single box is the exception: it returns a plain `ParamSet` with narrower bounds. In this order: map `z` to `u`, clip `u` to [0,1], if that leaves the region move towards the centre until it is inside, map to `x`, decode integers, then apply the original `ParamSet`'s transformation (so log-scale values are returned on the original scale, unlike in samplers). paradox does not check the result, so an unclipped value reaches the learner and stops the tuning. Do not use `.constraint`; random search ignores it.
- Cube to ball: `z * max(abs(z)) / sqrt(sum(z^2))`, and 0 stays 0. This does not spread points evenly, so use it for search spaces only, never for uniform sampling. Box and Parallelotope map linearly and spread evenly wherever nothing is clipped.
- A sampler for hyperband must leave out the budget parameter.
- `paradox::ps_union()` (1.0.1) adds a prefix twice if a space has an `.extra_trafo`. Users should train with prefixed names instead.
- `as_param_set()` returns the bounding box. Say in its documentation that it loses the shape.

## Solvers

- No external solver and no `lambda`. CVXR is only a reference for checking results in scratch scripts (`psolve()`, `value()`, `status()`; Clarabel often fails with the minimum width constraint, SCS is slow and slightly infeasible).
- Hard problem: `enclose_points()`, a barrier method for `shape = "ellipsoid"` or `"parallelotope"`. Always feasible, with the minimum width as `lambda_max(A) <= 2 / min_width`.
- It exists twice: in C (`src/enclose_points.c`) and in R (`R/enclose_points_r.R`). If the problem changes, change both; the tests compare them. `configure` tries to compile, and if that fails it installs the package without `src/` and prints a message (in a git checkout it stops instead, so that no files are touched). `.onLoad()` in `R/zzz.R` loads the C code if it is there, so there is no `useDynLib()`. Users choose with the setting `solver` (`"auto"`, `"C"`, `"R"`).
- `devtools::load_all()` rebuilds the C code; `pkgbuild::clean_dll()` first if in doubt. For timings use an installed package, because `load_all()` compiles without optimisation.
- Parallelotope: `enclose_in_frames()` solves in up to three frames, keeps the smallest, and `turn_frame()` turns its axes as long as the volume falls. Test with squares and cubes, not only with long rectangles.
- Outliers: `trim_box()`, `trim_ellipsoid()`, `trim_parallelotope()` choose which points to leave out. They are local searches; the limit on the weight is never exceeded.
- Box takes min and max of the kept points, widens to `min_width` where narrower (moved inside [0,1]) and to whole integer cells.

## Code rules

- Imports: R6, checkmate, data.table, paradox. Add each to DESCRIPTION in the iteration that first uses it (unused Imports cause a NOTE). Ask before adding any other dependency.
- Use `pkg::fun()` or `@importFrom`, never `@import` (except data.table) and never `:::`.
- Suggested packages always behind `requireNamespace()`.
- C only for the solver, and only if profiling shows that R is too slow: C99, R's own API, no Rcpp, no compiler extensions, memory from `R_alloc()`, `R_CheckUserInterrupt()` in long loops.
- Validate public inputs with checkmate. Errors via `stop(..., call. = FALSE)` that say how to fix the problem.
- `data.table` for tables, native `|>`, `TRUE`/`FALSE` written out, no tidyverse.
- In `dt[i, ]`, `i` must be a bare local variable or built outside the brackets; expressions like `x$rows` clash with column names.
- The interface is frozen from 0.9.0 on (ROADMAP section 10). Do not rename, reorder or remove anything public without asking.
- Never modify the user's data by reference; `copy()` it first.
- `man/` and `NAMESPACE` are generated. Never edit them by hand.
- For the old implementation use `git show v0.2.2-legacy:R/<file>`. Consult it for ideas only; its maths has known errors (ROADMAP section 2).

## Tests

Test properties, not just that code runs. The old suite checked mostly classes and non-NULL results.

- Rescaling units (e.g. seconds to milliseconds) leaves the region unchanged.
- Minimising `1 - y` equals maximising `y`.
- Known shapes are recovered.
- Every training point is inside, or listed as an outlier.
- Constant columns, a single hyperparameter, very few points, all-integer spaces.
- Each tuner runs end to end inside a learned region.
- Seeds via `withr::with_seed()`. Slow tests use `skip_on_cran()`, but the CRAN run must still cover every learner.

## Documentation

- Every export has `@param`, `@return` and a runnable example under 5 s. No `\dontrun`.
- Claims about benefits use real data (`svm_runs`, ROADMAP section 6), never only `benchmark_data`.
- At most two cores in examples, tests and vignettes.

## Commits

`type(scope): imperative sentence`, then `Refs #issue`. Issues 1 to 15 have the same number as their iteration; close them when the work is on `rewrite` and CI is green. Types: feat, fix, perf, refactor, test, docs, chore. One logical change per commit, and `load_all()` and `test()` must pass at each. Author: `Nikolai German <129080480+NikoGerman@users.noreply.github.com>`. Reviewed work goes to the branch `rewrite`; never push to `main` or change tags and releases without asking.

After each iteration, add to `DEVLOG.md`: what was planned, what happened, one concrete example.
