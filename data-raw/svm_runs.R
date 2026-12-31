# Builds data/svm_runs.rda from the results of the OpenML Random Bot:
# https://github.com/ja-thomas/OMLbots (shiny/results.RData, shiny/hyperpars.RData)
# Run from the package root. Needs data.table.
library(data.table)

commit <- "7f028252a9e9061401495fdbe377285e483e0f39"
fetch <- function(name) {
  file <- tempfile()
  url <- paste0("https://raw.githubusercontent.com/ja-thomas/OMLbots/", commit, "/shiny/", name)
  options(timeout = 600)
  download.file(url, file, mode = "wb")
  envir <- new.env()
  load(file, envir = envir)
  as.data.table(get(ls(envir), envir = envir))
}
results <- fetch("results.RData")
hyperpars <- fetch("hyperpars.RData")

auc <- results[
  learner.name == "mlr.classif.svm" & measure.name == "area.under.roc.curve",
  .(run_id = run.id, task = data.name, openml_task = task.id, auc = measure.value)
]
values <- dcast(
  unique(hyperpars[hyperpar.name %in% c("kernel", "cost", "gamma")]),
  run.id ~ hyperpar.name, value.var = "hyperpar.value"
)
runs <- merge(auc, values, by.x = "run_id", by.y = "run.id")[kernel == "radial"]

# some data sets were used with two evaluation setups: keep the larger one
setup <- runs[, .N, by = .(task, openml_task)][order(-N, openml_task)][, .SD[1], by = task]
runs <- runs[setup[N >= 150], on = c("task", "openml_task")]

set.seed(1)
runs <- runs[, .SD[sample(.N, min(.N, 200))], by = task]
svm_runs <- runs[, .(
  task,
  cost = as.numeric(cost),
  gamma = as.numeric(gamma),
  auc,
  run_id = as.integer(run_id)
)][order(task, run_id)]

save(svm_runs, file = "data/svm_runs.rda", compress = "xz", version = 3)
