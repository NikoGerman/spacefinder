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
