# The study behind the default of `max_outlier_frac` (ROADMAP section 6): how much does
# a learned region help on data sets that it has not seen? Uses the results of the
# OpenML Random Bot, as data-raw/svm_runs.R does. Run from the package root. Needs
# data.table and the installed package; takes about 10 minutes on two cores and writes
# data-raw/validation.csv.gz.
library(data.table)
library(spacefinder)

commit <- "7f028252a9e9061401495fdbe377285e483e0f39"
fetch <- function(name) {
  # a folder with the downloaded files, if there is one
  file <- file.path(Sys.getenv("OMLBOTS"), name)
  if (!file.exists(file)) {
    file <- tempfile()
    url <- paste0("https://raw.githubusercontent.com/ja-thomas/OMLbots/", commit, "/shiny/", name)
    options(timeout = 600)
    download.file(url, file, mode = "wb")
  }
  envir <- new.env()
  load(file, envir = envir)
  as.data.table(get(ls(envir), envir = envir))
}
results <- fetch("results.RData")
hyperpars <- fetch("hyperpars.RData")
auc <- results[measure.name == "area.under.roc.curve" & !is.na(measure.value), .(
  run.id, task = data.name, openml_task = task.id, auc = measure.value,
  algorithm = sub("mlr.classif.", "", learner.name, fixed = TRUE)
)]
hyperpars <- unique(hyperpars[!is.na(hyperpar.name) & hyperpar.name != ""])
runs <- merge(auc, dcast(hyperpars, run.id ~ hyperpar.name, value.var = "hyperpar.value"),
  by = "run.id")

p_log <- function(lower, upper) paradox::p_dbl(2^lower, 2^upper, logscale = TRUE)
spaces <- list(
  svm = paradox::ps(cost = p_log(-10, 10), gamma = p_log(-10, 10)),
  glmnet = paradox::ps(alpha = paradox::p_dbl(0, 1), lambda = p_log(-10, 10)),
  xgboost = paradox::ps(
    eta = p_log(-10, 0), nrounds = paradox::p_int(1, 5000), max_depth = paradox::p_int(1, 15),
    min_child_weight = p_log(0, 7), subsample = paradox::p_dbl(0, 1)
  )
)
wanted <- list(
  svm = quote(algorithm == "svm" & kernel == "radial"),
  glmnet = quote(algorithm == "glmnet"),
  xgboost = quote(algorithm == "xgboost" & booster == "gbtree")
)

past_runs <- function(name) {
  rows <- runs[, eval(wanted[[name]])]
  data <- runs[which(rows), ]
  ids <- spaces[[name]]$ids()
  for (id in ids) set(data, j = id, value = as.numeric(data[[id]]))
  data <- data[complete.cases(data[, ids, with = FALSE]), ]
  # some data sets were used with two evaluation setups: keep the larger one
  setup <- data[, .N, by = .(task, openml_task)][order(-N, openml_task)][, .SD[1], by = task]
  data <- data[setup[N >= 150], on = c("task", "openml_task")]
  # only data sets on which tuning matters
  spread <- data[, .(gap = quantile(auc, 0.99) - median(auc)), by = task]
  data <- data[task %in% spread[gap > 0.01, task], ]
  set.seed(1)
  data <- data[, .SD[sample(.N, min(.N, 500))], by = task]
  as_task_subspace(data[, c("task", ids, "auc"), with = FALSE], target = "auc",
    direction = "maximize", param_set = spaces[[name]], task_col = "task")
}

settings <- expand.grid(
  max_outlier_frac = c(0, 0.05, 0.1, 0.2, 0.3, 0.4), top_frac = c(0.05, 0.1, 0.2),
  shape = c("Box", "Ellipsoid", "Parallelotope"), stringsAsFactors = FALSE
)
study <- lapply(names(spaces), function(name) {
  task <- past_runs(name)
  message(name, ": ", task$n_configs, " runs, ", length(task$task_names), " data sets")
  parts <- parallel::mclapply(seq_len(nrow(settings)), function(i) {
    row <- settings[i, ]
    class <- getExportedValue("spacefinder", paste0("LearnerSubspace", row$shape))
    learner <- class$new(top_frac = row$top_frac, max_outlier_frac = row$max_outlier_frac)
    held_out <- resample_subspace(task, learner, n_evals = c(5, 10, 20, 50))
    data.table(algorithm = name, row, held_out$results)
  }, mc.cores = 2, mc.preschedule = FALSE)
  rbindlist(parts)
})
study <- rbindlist(study)
number <- vapply(study, is.double, logical(1))
study[, names(study)[number] := lapply(.SD, round, 4), .SDcols = number]
fwrite(study, "data-raw/validation.csv.gz")
