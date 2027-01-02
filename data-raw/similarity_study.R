# Which past tasks resemble a new one (ROADMAP section 6, "Weighted draws and similar
# tasks")? 20 draws per data set, 25% even over the whole space, the rest close to top runs of
# past tasks. The ways differ in the weights of the past tasks:
#
# full, box_top  for comparison: even draws in the whole space, top_runs in a box
# equal          all tasks count the same
# size_1, _05    close in size, number of features and class balance (table 2 of Kuehn
#                et al. 2018, arXiv:1806.10961); two kernel widths
# first_exp      after every 5 draws, by how well a task predicts the order of the results
#                so far: exp(n * (C - max(C))); chosen, see task_similarity()
# first_pow, first_boot  other formulas: (C - 0.5)^2; how often a task is best in
#                bootstrap samples of the results
# oracle         upper limit: uses the true values of the new data set
#
# Choices were made on the 78 pairs of data-raw/transfer_benchmark.csv.gz only. The other
# 62 pairs (`confirm`) were opened once, after the choice. Run from the package root like
# data-raw/transfer_benchmark.R; 10 minutes on two cores. Writes similarity_study.csv.gz.
lines <- readLines("data-raw/weighted_study.R")
eval(parse(text = lines[seq_len(grep("^message\\(length\\(chosen_jobs", lines) - 1)]))
features <- fread("data-raw/similarity_features.csv")
size <- scale(cbind(log(features$n), log(features$p), features$maj))
rownames(size) <- features$task
n_draws <- 20L
n_rep <- 10L
at <- c(5L, 10L, 20L)

# share of pairs in the right order, ties count half
agreement <- function(predicted, y) {
  pairs <- utils::combn(length(y), 2)
  a <- sign(predicted[pairs[1, ]] - predicted[pairs[2, ]])
  b <- sign(y[pairs[1, ]] - y[pairs[2, ]])
  if (all(b == 0)) 0.5 else mean((a * b)[b != 0]) / 2 + 0.5
}

one_pair <- function(job) {
  param_set <- spaces[[job$algorithm]]
  ids <- param_set$ids()
  p <- length(ids)
  x <- internal_scale(job$real, param_set)
  forest <- ranger::ranger(x = x, y = job$real$auc, num.threads = 1, seed = 1)
  if (forest$r.squared < 0.5) {
    return(NULL)
  }
  at_forest <- function(x) predict(forest, data = as.data.frame(x), num.threads = 1)$predictions

  train <- as_task_subspace(job$others[, c("task", ids, "auc"), with = FALSE],
    target = "auc", direction = "maximize", param_set = param_set, task_col = "task")
  box <- LearnerSubspaceBox$new(density = "top_runs")$train(train)
  # a box as large as the whole space
  whole <- LearnerSubspaceBox$new(density = "top_runs", min_width = 1, max_outlier_frac = 0)
  model <- whole$train(train)$.__enclos_env__$private$.model
  spec <- model$spec
  region <- model$regions[[1]]
  to_unit <- function(data) internal("to_unit")(as.data.frame(data)[, ids, drop = FALSE], spec)
  value <- function(u) at_forest(internal("unit_to_internal")(u, spec, round = TRUE))

  top <- train$top(0.1)
  top_u <- to_unit(top)
  top_weight <- internal("rank_weight")(top$auc, top$task, top$.weight)
  top_weight <- top_weight / ave(top_weight, top$task, FUN = sum)
  tasks <- unique(top$task)
  past <- lapply(setNames(tasks, tasks), function(name) {
    runs <- job$others[task == name]
    list(u = to_unit(runs), y = rank(runs$auc) / nrow(runs))
  })
  # what each past task predicts at `u`: a Gaussian smooth of the ranks of its runs
  predicted <- function(u) {
    sapply(past, function(task) {
      distance <- outer(rowSums(u^2), rowSums(task$u^2), "+") - 2 * tcrossprod(u, task$u)
      width <- 0.3 * nrow(task$u)^(-1 / (p + 4))
      weight <- exp(-pmax(distance, 0) / (2 * width^2)) + 1e-12
      drop(weight %*% task$y) / rowSums(weight)
    })
  }
  draw <- function(weight, n) {
    weight <- weight[top$task]
    used <- weight > 1e-6
    kernel <- internal("fit_kernel")(region, top_u[used, , drop = FALSE],
      (top_weight * weight)[used])
    u <- internal("kernel_sample")(region, kernel, n)
    even_draw <- runif(n) < even
    u[even_draw, ] <- runif(sum(even_draw) * p)
    u
  }
  even_u <- function(n) matrix(runif(n * p), ncol = p, dimnames = list(NULL, ids))

  equal <- setNames(rep(1, length(tasks)), tasks)
  by_size <- function(width) {
    if (!job$task %in% rownames(size)) {
      return(NULL)
    }
    known <- intersect(tasks, rownames(size))
    distance <- colSums((t(size[known, ]) - size[job$task, ])^2)
    weight <- equal * NA
    weight[known] <- exp(-distance / (2 * width^2))
    weight[is.na(weight)] <- mean(weight, na.rm = TRUE)
    weight / max(weight)
  }
  # oracle: where are the 10% best of 400 points for the past task?
  set.seed(99)
  probe <- even_u(400)
  best_points <- order(-value(probe))[1:40]
  place <- apply(predicted(probe), 2, function(y) mean(rank(y)[best_points]) / 400)
  fixed <- list(equal = equal, size_1 = by_size(1), size_05 = by_size(0.5),
    oracle = exp(10 * (place - max(place))))

  from_first <- list(
    first_exp = function(predicted, y) {
      share <- apply(predicted, 2, agreement, y = y)
      exp(length(y) * (share - max(share)))
    },
    first_pow = function(predicted, y) {
      pmax(apply(predicted, 2, agreement, y = y) - 0.5, 0)^2 + 1e-4
    },
    first_boot = function(predicted, y) {
      wins <- sapply(1:50, function(b) {
        i <- sample(length(y), replace = TRUE)
        if (length(unique(y[i])) < 2) {
          return(rep(1 / length(tasks), length(tasks)))
        }
        share <- apply(predicted[i, ], 2, agreement, y = y[i])
        (share == max(share)) / sum(share == max(share))
      })
      rowMeans(wins) + 0.1 / length(tasks)
    }
  )

  set.seed(5)
  at_runs <- at_forest(x)
  best <- max(value(even_u(2e4)), at_runs)
  results <- rbindlist(lapply(seq_len(n_rep), function(r) {
    restart <- function() set.seed(1000 * job$index + r)
    y <- list()
    restart()
    y$full <- value(even_u(n_draws))
    restart()
    y$box_top <- at_forest(box$as_design(n_draws)$data)
    for (way in names(Filter(Negate(is.null), fixed))) {
      restart()
      y[[way]] <- value(draw(fixed[[way]], n_draws))
    }
    for (way in names(from_first)) {
      restart()
      u <- draw(equal, 5)
      found <- value(u)
      while (length(found) < n_draws) {
        weight <- setNames(as.numeric(from_first[[way]](predicted(u), found)), tasks)
        u <- rbind(u, draw(weight / max(weight), 5))
        found <- value(u)
      }
      y[[way]] <- found
    }
    rbindlist(lapply(names(y), function(way) {
      data.table(way = way, n_evals = at, y = cummax(y[[way]])[at])
    }))
  }))
  best <- max(best, results$y)
  results <- results[, .(regret = mean((best - y) / (best - median(at_runs)))), by = .(way, n_evals)]
  cbind(algorithm = job$algorithm, task = job$task, results)
}

chosen <- as.integer(strsplit(Sys.getenv("SIMILARITY_JOBS", ""), ",")[[1]])
if (length(chosen) == 0) chosen <- seq_along(jobs)
parts <- parallel::mclapply(jobs[chosen], one_pair, mc.cores = 2, mc.preschedule = FALSE)
failed <- vapply(parts, inherits, logical(1), "try-error")
if (any(failed)) stop(parts[failed][[1]])
result <- rbindlist(parts)
used <- unique(as.data.table(read.csv(gzfile("data-raw/transfer_benchmark.csv.gz")))[
  left_out == FALSE, .(algorithm, task)])
result[, confirm := TRUE]
result[used, confirm := FALSE, on = c("algorithm", "task")]
result[, regret := signif(regret, 5)]
if (length(chosen) == length(jobs)) fwrite(result, "data-raw/similarity_study.csv.gz")
print(dcast(result, confirm + way ~ n_evals, value.var = "regret", fun.aggregate = mean), digits = 3)
