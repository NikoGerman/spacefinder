## Submission

This is a new submission.

## Test environments

* GitHub Actions: Ubuntu (R devel, release, oldrel-1 and 4.1), macOS (release),
  Windows (release), and Ubuntu with a C compiler that fails
* win-builder (devel), macOS builder (release): to be done before submission

## R CMD check results

0 errors | 0 warnings | 1 note (new submission)

## Notes for the reviewer

* `configure` and `configure.win` test whether the C code can be compiled. If not, the
  package installs without it, says so, and uses the same algorithm written in R. Both
  scripts write only to a temporary folder and to the unpacked source package.
* The words Perrone, parallelotope and hyperparameter in DESCRIPTION or the help are
  spelled correctly.
