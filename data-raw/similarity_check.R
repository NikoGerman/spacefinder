# Do weights for similar tasks help with the functions of the package (ROADMAP section 6,
# "Weighted draws and similar tasks")? data-raw/similarity_study.R chose the method with its
# own code and only for weighted draws. Here: `task_similarity()` and
# `$train(task, weights = )` with three learners, only on the 62 pairs of algorithm and
# data set that played no part in the choice, 25 repetitions. 20 draws each, weights
# updated after 5, 10 and 15.
#
# Run from the package root like data-raw/transfer_benchmark.R; about 30 minutes on two
# cores. Writes data-raw/similarity_check.csv.gz.
lines <- readLines("data-raw/weighted_study.R")
eval(parse(text = lines[seq_len(grep("^message\\(length\\(chosen_jobs", lines) - 1)]))
n_rep <- 25L
n_draws <- 20L
at <- c(5L, 10L, 20L)
used <- unique(as.data.table(read.csv(gzfile("data-raw/transfer_benchmark.csv.gz")))[
  left_out == FALSE, paste(algorithm, task)])
jobs <- Filter(function(job) !paste(job$algorithm, job$task) %in% used, jobs)
learners <- list(
  box = LearnerSubspaceBox$new(), box_top = LearnerSubspaceBox$new(density = "top_runs"),
  weighted = LearnerSubspaceDensity$new()
)

one_pair <- function(job) {
  param_set <- spaces[[job$algorithm]]
  ids <- param_set$ids()
  x <- internal_scale(job$real, param_set)
  forest <- ranger::ranger(x = x, y = job$real$auc, num.threads = 1, seed = 1)
  if (forest$r.squared < 0.5) {
    return(NULL)
  }
  at_forest <- function(x) predict(forest, data = as.data.frame(x), num.threads = 1)$predictions
  past <- as_task_subspace(job$others[, c("task", ids, "auc"), with = FALSE],
    target = "auc", direction = "maximize", param_set = param_set, task_col = "task")
  at_runs <- at_forest(x)
  set.seed(5)
  best <- max(at_runs, at_forest(generate_design_random(param_set, 2e4)$data))

  grid <- CJ(learner = names(learners), repetition = seq_len(n_rep), similar = c(FALSE, TRUE))
  results <- rbindlist(lapply(seq_len(nrow(grid)), function(i) {
    setting <- grid[i, ]
    equal <- learners[[setting$learner]]$clone(deep = TRUE)$train(past)
    learner <- equal
    set.seed(1000 * job$index + setting$repetition)
    tries <- data.table()
    while (nrow(tries) < n_draws) {
      if (setting$similar && length(unique(tries$auc)) > 1) {
        learner <- equal$clone(deep = TRUE)
        suppressMessages(learner$train(past, weights = task_similarity(past, tries)))
      }
      design <- learner$as_design(5)
      tries <- rbind(tries, cbind(rbindlist(design$transpose()), auc = at_forest(design$data)))
    }
    data.table(setting, n_evals = at, y = cummax(tries$auc)[at])
  }))
  best <- max(best, results$y)
  results <- results[, .(regret = mean((best - y) / (best - median(at_runs)))),
    by = .(learner, similar, n_evals)]
  cbind(algorithm = job$algorithm, task = job$task, results)
}

parts <- parallel::mclapply(jobs, one_pair, mc.cores = 2, mc.preschedule = FALSE)
failed <- vapply(parts, inherits, logical(1), "try-error")
if (any(failed)) stop(parts[failed][[1]])
result <- rbindlist(parts)[, regret := signif(regret, 5)]
fwrite(result, "data-raw/similarity_check.csv.gz")
print(dcast(result, learner + similar ~ n_evals, value.var = "regret", fun.aggregate = mean), digits = 3)
