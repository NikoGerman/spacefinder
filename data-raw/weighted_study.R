# Weighted instead of bounded search spaces (ROADMAP section 6, "Weighted draws and
# similar tasks"). Same surrogate benchmark as data-raw/transfer_benchmark.R, but all
# data sets of the seven algorithms, 2 repetitions and twelve ways of searching. The
# shares and settings were fixed before the first run; nothing was tuned here.
#
# random_*: only draws. full: even in the whole space; box: even in the box; box_top: with
#   density = "top_runs"; box_mix: 25% of them from the whole space instead; kernel50,
#   kernel75: no region, 50% or 25% even draws and the rest close to top runs; warp: even
#   in a space in which the axes are stretched, so that the box fills more of it.
# mbo_*: Bayesian optimisation after 6 to 10 start points. start_*: in the whole space,
#   start points from there; warp: in the stretched space; pi: expected improvement times
#   prior^(beta / n) with the density of kernel75, Hvarfner et al. (2022).
#
# Run as described in data-raw/transfer_benchmark.R; about 90 minutes on two cores. Writes
# data-raw/weighted_study.csv.gz.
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
repetitions <- 2L
checkpoints <- c(5L, 10L, 20L, 30L)
way_names <- c("random_full", "random_box", "random_box_top", "random_box_mix", "random_kernel50",
  "random_kernel75", "random_warp", "mbo_full", "mbo_start_box", "mbo_start_kernel", "mbo_warp", "mbo_pi")
internal <- function(name) getFromNamespace(name, "spacefinder")
even <- 0.25
beta <- budget / 10

# expected improvement times prior^(beta / n), Hvarfner et al. (2022)
AcqPi <- R6::R6Class("AcqPi", inherit = AcqFunctionEI, public = list(prior = NULL, n_start = NULL),
  private = list(.fun = function(xdt, ...) {
    out <- super$.fun(xdt, ...)
    n <- max(1, nrow(self$surrogate$archive$data) - self$n_start + 1)
    out[[1]] <- out[[1]] * self$prior(xdt)^(beta / n)
    out
  }))

# every axis is stretched so that the region takes the share `inner`; everything stays reachable
warped_space <- function(model, spec) {
  b <- internal("region_bounds")(model$regions[[1]], clip = TRUE)
  lo <- b[[1]]; hi <- b[[2]]
  free <- (hi - lo) < 1 - 1e-9
  inner <- ifelse(free, pmax(hi - lo, (1 - even)^(1 / max(1, sum(free)))), 1)
  left <- ifelse(free, (1 - inner) * lo / (1 - (hi - lo)), 0)
  knots_z <- rbind(0, left, left + inner, 1); knots_u <- rbind(0, lo, hi, 1)
  p <- length(lo)
  map <- function(from, to) function(x) {
    for (j in seq_len(p)) {
      keep <- c(TRUE, diff(from[, j]) > 1e-12)
      x[, j] <- approx(from[keep, j], to[keep, j], xout = pmin(pmax(x[, j], 0), 1), rule = 2)$y
    }
    x
  }
  to_u <- map(knots_z, knots_u)
  back <- internal("unit_to_original")
  space <- do.call(ps, setNames(rep(list(p_dbl(0, 1)), p), paste0("z", seq_len(p))))
  space$extra_trafo <- function(x) {
    u <- to_u(matrix(unlist(x[paste0("z", seq_len(p))]), 1))
    colnames(u) <- spec$ids
    as.list(as.data.frame(back(u, spec)))
  }
  list(space = space, to_z = map(knots_u, knots_z))
}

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
run_way <- function(objective, space, start, mbo, seed, prior = NULL) {
  instance <- OptimInstanceBatchSingleCrit$new(objective = objective, search_space = space,
    terminator = trm("evals", n_evals = budget), check_values = FALSE)
  instance$eval_batch(start)
  random <- 0L
  if (mbo) {
    set.seed(seed)
    surrogate <- srlrn(default_gp())
    acq_function <- if (is.null(prior)) acqf("ei") else AcqPi$new()
    if (!is.null(prior)) {
      acq_function$prior <- prior
      acq_function$n_start <- nrow(start)
    }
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
  # no region: the box is the whole space
  open <- LearnerSubspaceBox$new(density = "top_runs", min_width = 1, max_outlier_frac = 0)$train(train)
  m_box <- box$.__enclos_env__$private$.model
  m_open <- open$.__enclos_env__$private$.model
  if (open$volume < 0.98) stop("open volume ", open$volume)
  spec <- m_open$spec
  kernel_draw <- function(n) {
    u <- internal("kernel_sample")(m_open$regions[[1]], m_open$kernels[[1]], n)
    as.data.table(as.data.frame(internal("unit_to_internal")(u, spec, round = TRUE)))
  }
  mixed <- function(n, a, b) { # share `even` of a, rest b
    pick <- runif(n) < even
    out <- copy(b); for (id in ids) out[[id]] <- ifelse(pick, a[[id]], b[[id]])
    for (id in ids) if (param_set$class[[id]] == "ParamInt" && !param_set$is_logscale[[id]]) out[[id]] <- as.integer(round(out[[id]]))
    out[, ids, with = FALSE]
  }
  unit_of <- function(x) { # internal scale to the unit cube
    x <- as.data.frame(x)[, ids, drop = FALSE]
    for (id in ids) {
      if (param_set$is_logscale[[id]]) x[[id]] <- exp(x[[id]])
      if (param_set$class[[id]] == "ParamInt") {
        x[[id]] <- pmin(pmax(floor(x[[id]] + 1e-9), ceiling(domain$lower[[id]])), domain$upper[[id]])
      }
      x[[id]] <- pmin(pmax(x[[id]], domain$lower[[id]]), domain$upper[[id]])
    }
    u <- internal("to_unit")(x, spec)
    matrix(as.numeric(as.matrix(u)), ncol = length(ids), dimnames = list(NULL, ids))
  }
  prior <- function(x) {
    f <- internal("region_density")(m_open$kernels[[1]], 2 * unit_of(x) - 1) * 2^length(ids)
    even + (1 - even) * f
  }
  warped <- warped_space(m_box, spec)

  n_start <- max(6L, 2L * length(ids))
  results <- rbindlist(lapply(seq_len(repetitions), function(r) {
    seed <- 1000L * job$index + r
    draw <- function(expr) {
      set.seed(seed)
      expr
    }
    full <- draw(generate_design_random(param_set, budget)$data)
    in_box <- draw(box$as_design(budget)$data)
    top <- draw(box_top$as_design(budget)$data)
    k50 <- draw(open$as_design(budget)$data)
    k75 <- draw(mixed(budget, generate_design_random(param_set, budget)$data, kernel_draw(budget)))
    mix <- draw(mixed(budget, generate_design_random(param_set, budget)$data, box_top$as_design(budget)$data))
    w_even <- draw(generate_design_random(warped$space, budget)$data)
    first_of <- function(design) design[seq_len(n_start), ]
    w_top <- as.data.table(warped$to_z(unit_of(first_of(top))))
    setnames(w_top, warped$space$ids())
    original_start <- as.list(as.data.frame(first_of(top))); for (id in ids) if (param_set$is_logscale[[id]]) original_start[[id]] <- exp(original_start[[id]])
    for (id in ids) if (param_set$class[[id]] == "ParamInt") original_start[[id]] <- pmin(floor(original_start[[id]] + 1e-9), domain$upper[[id]])
    ways <- list(
      random_full = list(param_set, full, FALSE), random_box = list(param_set, in_box, FALSE),
      random_box_top = list(param_set, top, FALSE), random_box_mix = list(param_set, mix, FALSE),
      random_kernel50 = list(param_set, k50, FALSE), random_kernel75 = list(param_set, k75, FALSE),
      random_warp = list(warped$space, w_even, FALSE),
      mbo_full = list(param_set, first_of(full), TRUE), mbo_start_box = list(param_set, first_of(top), TRUE),
      mbo_start_kernel = list(param_set, first_of(k75), TRUE),
      mbo_warp = list(warped$space, w_top, TRUE), mbo_pi = list(param_set, first_of(k75), TRUE, prior)
    )
    rbindlist(lapply(way_names, function(way) {
      started <- Sys.time()
      w <- ways[[way]]
      out <- run_way(objective, w[[1]], w[[2]], w[[3]], seed, if (length(w) > 3) w[[4]])
      if (way == "mbo_warp") for (id in ids) stopifnot(abs(out$x[[id]][seq_len(n_start)] - original_start[[id]]) < 1e-4 * (1 + abs(original_start[[id]])))
      # what reaches the objective: on the original scale and, where it must be, inside
      # the region
      for (id in ids) {
        limit <- c(domain$lower[[id]], domain$upper[[id]])
        stopifnot(out$x[[id]] >= limit[1] - 1e-8 * abs(limit[1]),
          out$x[[id]] <= limit[2] + 1e-8 * abs(limit[2]))
      }
      outside <- sum(!box$predict(out$x)$inside)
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
  results[, volume := unname(box$volume)]
  cbind(info, left_out = FALSE, results)
}

# at most 15 data sets per algorithm
jobs <- unlist(lapply(names(spaces), function(name) {
  past <- past_runs(name)
  real <- all_runs(name, spaces[[name]]$ids())
  tasks <- sort(past$task_names, method = "radix")
  set.seed(1)
  chosen <- tasks[sample.int(length(tasks), length(tasks))]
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
if (pilot == 0) fwrite(result, "data-raw/weighted_study.csv.gz")
