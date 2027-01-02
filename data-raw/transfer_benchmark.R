# Does a learned region still help if the tuner is Bayesian optimisation (ROADMAP section
# 6, iteration 14; the rules were fixed there before the first run)? For each of the seven
# algorithms of data-raw/density_result.R, at most 15 data sets are left out once. A random
# forest fitted to all real runs of the left-out data set is the objective, and seven ways
# of tuning get 30 evaluations each, 3 times.
#
# Run from the package root with the installed package, single-threaded:
#   OMP_NUM_THREADS=1 OPENBLAS_NUM_THREADS=1 Rscript data-raw/transfer_benchmark.R
# Needs mlr3mbo, mlr3learners, bbotk, DiceKriging, rgenoud and ranger. Takes a few hours
# on two cores and writes data-raw/transfer_benchmark.csv.gz. Each finished data set is
# kept in the folder TRANSFER_CACHE, so an interrupted run continues where it stopped.
# TRANSFER_PILOT=2 runs only 2 data sets.
lines <- readLines("data-raw/density_check.R")
eval(parse(text = lines[seq_len(grep("^strict <- list", lines) - 1)]))
lines <- readLines("data-raw/validation.R")
first <- new.env(parent = globalenv())
eval(parse(text = lines[grep("^p_log <-", lines):(grep("^past_runs <-", lines) - 1)]), first)
spaces <- c(first$spaces, spaces)
wanted <- c(first$wanted, wanted)

suppressMessages({
  library(mlr3mbo)
  library(bbotk)
  library(paradox)
})
setDTthreads(1)
lgr::get_logger("mlr3")$set_threshold("error")
lgr::get_logger("mlr3/bbotk")$set_threshold("off")

budget <- 30L
repetitions <- 3L
checkpoints <- c(5L, 10L, 20L, 30L)
way_names <- c("random_full", "mbo_full", "random_box", "mbo_box", "mbo_ellipsoid",
  "mbo_start_box", "top_runs_box")
cache <- Sys.getenv("TRANSFER_CACHE", file.path(tempdir(), "transfer"))
dir.create(cache, showWarnings = FALSE, recursive = TRUE)

# Like past_runs(), but with all runs of the data sets instead of at most 500: the
# forest is fitted to all of them.
all_runs <- function(name, ids) {
  data <- runs[which(runs[, eval(wanted[[name]])]), ]
  for (id in ids) set(data, j = id, value = as.numeric(data[[id]]))
  data <- data[complete.cases(data[, ids, with = FALSE]), ]
  setup <- data[, .N, by = .(task, openml_task)][order(-N, openml_task)][, .SD[1], by = task]
  data[setup, on = c("task", "openml_task"), nomatch = NULL]
}

# hyperparameters on paradox's internal scale (logged where `logscale`)
internal_scale <- function(x, param_set) {
  x <- as.data.frame(x)[, param_set$ids(), drop = FALSE]
  for (id in param_set$ids()) {
    x[[id]] <- as.numeric(x[[id]])
    if (param_set$is_logscale[[id]]) x[[id]] <- log(x[[id]])
  }
  x
}

# the original bounds without transformation: what reaches the objective
original_domain <- function(param_set) {
  do.call(ps, sapply(param_set$ids(), function(id) {
    limit <- c(param_set$lower[[id]], param_set$upper[[id]])
    if (param_set$is_logscale[[id]]) limit <- exp(limit)
    if (param_set$class[[id]] == "ParamInt") {
      p_int(round(limit[1]), round(limit[2]))
    } else {
      p_dbl(limit[1], limit[2])
    }
  }, simplify = FALSE))
}

# one run of one way; `start` is a design in `space`, `mbo` continues after it
run_way <- function(objective, space, start, mbo, seed) {
  instance <- OptimInstanceBatchSingleCrit$new(objective = objective, search_space = space,
    terminator = trm("evals", n_evals = budget), check_values = FALSE)
  instance$eval_batch(start)
  random <- 0L
  if (mbo) {
    set.seed(seed)
    surrogate <- srlrn(default_gp())
    acq_function <- acqf("ei")
    acq_optimizer <- acqo(opt("random_search", batch_size = 1000L),
      terminator = trm("evals", n_evals = 1000L))
    optimizer <- opt("mbo", loop_function = bayesopt_ego, surrogate = surrogate,
      acq_function = acq_function, acq_optimizer = acq_optimizer)
    optimizer$optimize(instance)
    # if the Gaussian process fails, mlr3mbo evaluates a random point instead, which
    # has no value of the acquisition function
    proposed <- instance$archive$data[-seq_len(nrow(start)), ]
    random <- if ("acq_ei" %in% names(proposed)) sum(is.na(proposed$acq_ei)) else nrow(proposed)
  }
  data <- instance$archive$data
  stopifnot(nrow(data) == budget)
  # the values that reached the objective; bbotk keeps no `x_domain` without a trafo
  x <- if (space$has_trafo) rbindlist(data$x_domain) else data[, space$ids(), with = FALSE]
  stopifnot(nrow(x) == budget, objective$domain$ids() %in% names(x))
  list(y = data$y, x = x, random = as.integer(random))
}

one_data_set <- function(job) {
  name <- job$algorithm
  param_set <- spaces[[name]]
  ids <- param_set$ids()
  real <- job$real
  x <- internal_scale(real, param_set)
  forest <- ranger::ranger(x = x, y = real$auc, num.threads = 1, seed = 1)
  info <- data.table(algorithm = name, task = job$task, r2 = forest$r.squared,
    n_runs = nrow(real))
  if (forest$r.squared < 0.5) {
    return(cbind(info, left_out = TRUE))
  }
  predict_forest <- function(x) {
    predict(forest, data = internal_scale(x, param_set), num.threads = 1)$predictions
  }
  domain <- original_domain(param_set)
  objective <- ObjectiveRFunDt$new(
    fun = function(xdt) data.table(y = predict_forest(xdt)),
    domain = domain, codomain = ps(y = p_dbl(tags = "maximize")), check_values = FALSE)

  # the regions, learned from all other data sets with the default settings
  train <- as_task_subspace(job$others[, c("task", ids, "auc"), with = FALSE],
    target = "auc", direction = "maximize", param_set = param_set, task_col = "task")
  box <- LearnerSubspaceBox$new()$train(train)
  box_top <- LearnerSubspaceBox$new(density = "top_runs")$train(train)
  ellipsoid <- LearnerSubspaceEllipsoid$new()$train(train)
  box_space <- box$as_search_space()
  ellipsoid_space <- ellipsoid$as_search_space()

  n_start <- max(6L, 2L * length(ids))
  results <- rbindlist(lapply(seq_len(repetitions), function(r) {
    seed <- 1000L * job$index + r
    draw <- function(expr) {
      set.seed(seed)
      expr
    }
    full <- draw(generate_design_random(param_set, budget)$data)
    in_box <- draw(box$as_design(budget)$data)
    in_ellipsoid <- draw(generate_design_random(ellipsoid_space, budget)$data)
    top <- draw(box_top$as_design(budget)$data)
    first_of <- function(design) design[seq_len(n_start), ]
    ways <- list(
      random_full = list(param_set, full, FALSE),
      mbo_full = list(param_set, first_of(full), TRUE),
      random_box = list(box_space, in_box, FALSE),
      mbo_box = list(box_space, first_of(in_box), TRUE),
      mbo_ellipsoid = list(ellipsoid_space, first_of(in_ellipsoid), TRUE),
      mbo_start_box = list(param_set, first_of(top), TRUE),
      top_runs_box = list(param_set, top, FALSE)
    )[way_names]
    rbindlist(lapply(way_names, function(way) {
      started <- Sys.time()
      w <- ways[[way]]
      out <- run_way(objective, w[[1]], w[[2]], w[[3]], seed)
      # what reaches the objective: on the original scale and, where it must be, inside
      # the region
      for (id in ids) {
        limit <- c(domain$lower[[id]], domain$upper[[id]])
        stopifnot(out$x[[id]] >= limit[1] - 1e-8 * abs(limit[1]),
          out$x[[id]] <= limit[2] + 1e-8 * abs(limit[2]))
      }
      outside <- NA_integer_
      region <- switch(way, random_box = , mbo_box = , top_runs_box = box,
        mbo_ellipsoid = ellipsoid)
      if (!is.null(region)) outside <- sum(!region$predict(out$x)$inside)
      if (way == "mbo_start_box") {
        stopifnot(box$predict(out$x[seq_len(n_start), ])$inside)
      }
      data.table(way = way, repetition = r, eval = seq_len(budget), y = out$y,
        random = out$random, outside = outside,
        seconds = as.numeric(difftime(Sys.time(), started, units = "secs")))
    }))
  }))

  # 0: best value of the forest on a large sample, at the real runs and by all ways;
  # 1: median of the forest at the past configurations of this data set
  set.seed(1)
  sample <- generate_design_random(param_set, 1e5)$data
  at_sample <- predict(forest, data = as.data.frame(sample), num.threads = 1)$predictions
  at_runs <- predict_forest(real)
  best <- max(results$y, at_runs, at_sample)
  middle <- median(at_runs)
  results <- results[, .(
    n_evals = checkpoints,
    regret = (best - cummax(y)[checkpoints]) / (best - middle),
    random = random[1], outside = outside[1], seconds = seconds[1]
  ), by = .(way, repetition)]
  results[, volume := fcase(
    way == "mbo_ellipsoid", unname(ellipsoid$volume),
    way %in% c("random_box", "mbo_box", "mbo_start_box", "top_runs_box"), unname(box$volume)
  )]
  cbind(info, left_out = FALSE, results)
}

# at most 15 data sets per algorithm
jobs <- unlist(lapply(names(spaces), function(name) {
  past <- past_runs(name)
  real <- all_runs(name, spaces[[name]]$ids())
  tasks <- sort(past$task_names, method = "radix")
  set.seed(1)
  chosen <- tasks[sample.int(length(tasks), min(15, length(tasks)))]
  lapply(chosen, function(held) {
    list(algorithm = name, task = held, real = real[task == held, ],
      others = past$data[task != held, ])
  })
}), recursive = FALSE)
for (i in seq_along(jobs)) jobs[[i]]$index <- i
pilot <- as.integer(Sys.getenv("TRANSFER_PILOT", "0"))
# one data set of a two-dimensional and one of the five-dimensional algorithm
chosen_jobs <- if (pilot > 0) {
  which(!duplicated(vapply(jobs, `[[`, "", "algorithm")))[c(1, 3)][seq_len(pilot)]
} else {
  seq_along(jobs)
}

message(length(chosen_jobs), " data sets")
parts <- parallel::mclapply(chosen_jobs, function(i) {
  file <- file.path(cache, paste0("job", i, ".rds"))
  if (file.exists(file)) return(readRDS(file))
  started <- Sys.time()
  out <- one_data_set(jobs[[i]])
  saveRDS(out, paste0(file, ".part"))
  file.rename(paste0(file, ".part"), file)
  message(format(Sys.time(), "%H:%M:%S"), " job ", i, " ", jobs[[i]]$algorithm, " ",
    jobs[[i]]$task, ": ", round(as.numeric(difftime(Sys.time(), started, units = "secs"))),
    " s, R2 ", round(out$r2[1], 2))
  out
}, mc.cores = 2, mc.preschedule = FALSE)
failed <- !vapply(parts, is.data.table, logical(1))
if (any(failed)) {
  print(parts[failed])
  stop("Some data sets failed: jobs ", toString(chosen_jobs[failed]), call. = FALSE)
}
result <- rbindlist(parts, fill = TRUE)
setcolorder(result, c("algorithm", "task", "way", "repetition", "n_evals", "regret"))
result[, `:=`(regret = signif(regret, 5), r2 = round(r2, 3), volume = signif(volume, 4),
  seconds = round(seconds, 1))]
if (pilot == 0) {
  fwrite(result, "data-raw/transfer_benchmark.csv.gz")
}

# summary: mean over repetitions, then over data sets
used <- result[left_out == FALSE, ]
regret <- used[, .(regret = mean(regret)), by = .(algorithm, task, way, n_evals)]
options(width = 160)
print(unique(result[, .(algorithm, task, left_out)])[, .(data_sets = .N,
  left_out = sum(left_out)), by = algorithm])
cat("\nMean regret\n")
print(dcast(regret, algorithm + n_evals ~ factor(way, way_names), value.var = "regret",
  fun.aggregate = mean), digits = 3, nrows = 200)
cat("\nMean regret, all data sets\n")
print(dcast(regret, n_evals ~ factor(way, way_names), value.var = "regret",
  fun.aggregate = mean), digits = 3)

# as median_interval() of R/resample_subspace.R
median_interval <- getFromNamespace("median_interval", "spacefinder")
wide <- dcast(regret, algorithm + task + n_evals ~ way, value.var = "regret")
for (other in c("mbo_box", "mbo_start_box")) {
  cat("\nGain of", other, "over mbo_full\n")
  gain <- wide[n_evals %in% c(10, 30), .(algorithm, n_evals, gain = mbo_full - get(other))]
  gain <- rbind(gain, copy(gain)[, algorithm := "all"])
  print(gain[, {
    interval <- median_interval(gain)
    .(data_sets = .N, median_gain = median(gain), lower = interval[1], upper = interval[2],
      share_gain = mean(gain > 0), share_loss = mean(gain < 0), mean_gain = mean(gain))
  }, by = .(algorithm, n_evals)][order(algorithm, n_evals)], digits = 3, nrows = 200)
}
cat("\nRuns\n")
print(used[n_evals == 30, .(runs = .N, random_proposals = sum(random),
  runs_with_outside = sum(outside > 0), outside_points = sum(outside),
  seconds = mean(seconds), volume = mean(volume)), by = way])
