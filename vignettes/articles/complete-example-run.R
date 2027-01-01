# The comparison in the article "A complete example": random search on `sonar` and `wine`
# in four ways, 30 repetitions of 15 evaluations each. Run from this folder with the
# packages spacefinder, mlr3tuning and mlr3measures installed. Takes several minutes on
# two cores and writes complete-example-results.csv.
library(data.table)
library(paradox)
library(mlr3)
library(mlr3tuning)
library(spacefinder)

lgr::get_logger("mlr3")$set_threshold("warn")
lgr::get_logger("bbotk")$set_threshold("warn")

runs <- readRDS("tree_runs.rds")
space <- ps(cp = p_dbl(0, 1), maxdepth = p_int(1, 30), minbucket = p_int(1, 60),
  minsplit = p_int(1, 60))
log_space <- ps(cp = p_dbl(1e-4, 1, logscale = TRUE), maxdepth = p_int(1, 30),
  minbucket = p_int(1, 60), minsplit = p_int(1, 60))
past <- as_task_subspace(runs, target = "auc", direction = "maximize",
  param_set = space, task_col = "task")
# the same region twice, drawn from in two ways
even <- LearnerSubspaceBox$new()$train(past)
top <- LearnerSubspaceBox$new(density = "top_runs")$train(past)

methods <- c("whole space", "whole space, log cp", "region, even draws", "region, top_runs")
measures <- list(sonar = "classif.auc", wine = "classif.mauc_au1p")

compare <- function(data, method) {
  folds <- rsmp("cv", folds = 3)
  set.seed(1)
  folds$instantiate(tsk(data)) # the same folds for every method
  search_space <- if (method == "whole space, log cp") log_space else space
  rbindlist(lapply(1:30, function(rep) {
    instance <- ti(tsk(data), lrn("classif.rpart", predict_type = "prob"), folds,
      msr(measures[[data]]), search_space = search_space, terminator = trm("none"))
    set.seed(rep)
    design <- switch(method, # $as_design() returns a data.table, paradox an object
      "region, even draws" = even$as_design(15),
      "region, top_runs" = top$as_design(15),
      generate_design_random(search_space, 15)$data
    )
    instance$eval_batch(design)
    archive <- as.data.table(instance$archive, unnest = "x_domain")
    data.table(data = data, method = method, rep = rep, evaluation = 1:15,
      cp = archive$x_domain_cp, score = archive[[measures[[data]]]])
  }))
}

jobs <- CJ(data = names(measures), method = methods, sorted = FALSE)
results <- rbindlist(parallel::mclapply(seq_len(nrow(jobs)), function(i) {
  compare(jobs$data[i], jobs$method[i])
}, mc.cores = 2, mc.preschedule = FALSE))
fwrite(results, "complete-example-results.csv")
