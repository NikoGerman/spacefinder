# Builds vignettes/articles/tree_runs.rds, real runs of decision trees (rpart), for the
# website article "A complete example". Same source and selection as
# data-raw/density_check.R: the OpenML Random Bot,
# https://github.com/ja-thomas/OMLbots, results under CC BY 4.0 (see ?svm_runs).
# Run from the package root. Needs data.table and the installed package.
lines <- readLines("data-raw/density_check.R")
eval(parse(text = lines[seq_len(grep("^strict <- list", lines) - 1)]))
runs <- as.data.table(past_runs("rpart")$data)
runs[, `:=`(cp = signif(cp, 4), auc = round(auc, 5))]
setorder(runs, task)
saveRDS(as.data.frame(runs), "vignettes/articles/tree_runs.rds", compress = "xz")
