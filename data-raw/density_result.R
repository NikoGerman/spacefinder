# The effect of `density = "top_runs"` as it is in the package, on all seven algorithms
# of data-raw/density_study.R and density_check.R, each data set left out once. Run like
# these; writes data-raw/density_result.csv.gz. Part of the design was chosen with the
# same data, so the numbers for the first three algorithms are a little too good.
lines <- readLines("data-raw/density_check.R")
eval(parse(text = lines[seq_len(grep("^strict <- list", lines) - 1)]))
lines <- readLines("data-raw/validation.R")
first <- new.env(parent = globalenv())
eval(parse(text = lines[grep("^p_log <-", lines):(grep("^past_runs <-", lines) - 1)]), first)
spaces <- c(first$spaces, spaces)
wanted <- c(first$wanted, wanted)

result <- rbindlist(lapply(names(spaces), function(name) {
  task <- past_runs(name)
  settings <- expand.grid(shape = c("Box", "Ellipsoid", "Parallelotope"),
    density = c("uniform", "top_runs"), stringsAsFactors = FALSE)
  rbindlist(parallel::mclapply(seq_len(nrow(settings)), function(i) {
    class <- getExportedValue("spacefinder", paste0("LearnerSubspace", settings$shape[i]))
    learner <- class$new(density = settings$density[i])
    data.table(algorithm = name, settings[i, ],
      resample_subspace(task, learner, n_evals = n_evals)$results)
  }, mc.cores = 2, mc.preschedule = FALSE))
}))
number <- vapply(result, is.double, logical(1))
result[, names(result)[number] := lapply(.SD, signif, 5), .SDcols = number]
fwrite(result, "data-raw/density_result.csv.gz")
