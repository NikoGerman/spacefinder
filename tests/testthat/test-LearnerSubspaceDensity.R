# runs of several past tasks in a space with a log scale and two kinds of integers; the
# best ones are at cost = 1, k = 2 and n = 9
mixed_space <- function() {
  paradox::ps(
    cost = paradox::p_dbl(1e-3, 1e3, logscale = TRUE), k = paradox::p_int(1, 50, logscale = TRUE),
    n = paradox::p_int(1, 9)
  )
}

mixed_runs <- function(n = 80, n_tasks = 3) {
  withr::with_seed(1, {
    size <- n * n_tasks
    data <- data.frame(
      cost = 10^runif(size, -3, 3), k = as.integer(floor(exp(runif(size, 0, log(51))))),
      n = sample(1:9, size, TRUE), task = rep(paste0("t", seq_len(n_tasks)), each = n)
    )
    data$k <- pmin(data$k, 50L)
    data$score <- -abs(log10(data$cost)) - abs(log(data$k / 2)) - abs(data$n - 9) / 4 +
      rnorm(size, sd = 0.1)
    data
  })
}

as_task <- function(data, param_set = mixed_space(), direction = "maximize", ...) {
  as_task_subspace(data, "score", direction, param_set, task_col = "task", ...)
}

flat_space <- function(ids = c("a", "b")) {
  do.call(paradox::ps, stats::setNames(rep(list(paradox::p_dbl(0, 1)), length(ids)), ids))
}

flat_runs <- function(p = 2, n = 60, n_tasks = 3) {
  withr::with_seed(2, {
    data <- as.data.frame(matrix(runif(n * n_tasks * p), ncol = p))
    names(data) <- letters[seq_len(p)]
    data$task <- rep(paste0("t", seq_len(n_tasks)), each = n)
    data$score <- -rowSums((data[seq_len(p)] - 0.3)^2)
    data
  })
}

trained <- function(data = mixed_runs(), ..., param_set = mixed_space(), by = NULL) {
  LearnerSubspaceDensity$new(...)$train(as_task(data, param_set, by = by))
}

quietly <- function(x) suppressMessages(x)

# like `data.table::rbindlist(design$transpose())`, which is slow for large designs
original <- function(design) {
  data <- as.data.frame(design$data)
  data$cost <- exp(data$cost)
  data$k <- as.integer(exp(data$k))
  data
}

# all values that a mixed configuration can have, in cells of `u`: the log of the cost in
# 30 parts, each k and each n
mixed_grid <- function() {
  grid <- expand.grid(cost = 10^((seq_len(30) - 0.5) / 5 - 3), k = 1:50, n = 1:9)
  # the share of even draws that falls into each
  grid$even <- 1 / 30 * (log((grid$k + 1) / grid$k) / log(51)) * 1 / 9
  grid
}

test_that("the density is the one of the formula", {
  data <- flat_runs()
  learner <- trained(data, param_set = flat_space())
  # by hand, with the best 6 of 60 runs of each of 3 tasks
  top <- do.call(rbind, lapply(split(data, data$task), function(runs) {
    runs <- runs[order(-runs$score)[1:6], ]
    runs$weight <- (log(6.5) - log(1:6)) / sum(log(6.5) - log(1:6)) / 3
    runs
  }))
  centre <- as.matrix(top[c("a", "b")])
  average <- colSums(top$weight * centre)
  # the width on [0, 1] is half of the one on [-1, 1]
  width <- sqrt(colSums(top$weight * sweep(centre, 2, average)^2)) * sum(top$weight^2)^(1 / 6)
  new <- withr::with_seed(3, data.frame(a = c(0, 1, runif(20)), b = c(1, 0.3, runif(20))))
  f <- apply(new, 1, function(at) {
    sum(top$weight * vapply(seq_len(nrow(top)), function(i) {
      prod(dnorm(at, centre[i, ], width) /
        (pnorm(1, centre[i, ], width) - pnorm(0, centre[i, ], width)))
    }, numeric(1)))
  })
  expect_equal(learner$predict(new)$density, unname(0.25 + 0.75 * f))

  # the kernels are those of `density = "top_runs"` for a box that covers everything
  box <- LearnerSubspaceBox$new(max_outlier_frac = 0, min_width = 1, density = "top_runs")
  box$train(as_task(data, flat_space()))
  expect_equal(learner_model(learner)$kernels, learner_model(box)$kernels)
})

test_that("the density integrates to 1", {
  x <- (seq_len(400) - 0.5) / 400
  for (explore in c(0, 0.25, 1)) {
    one <- trained(flat_runs(1), explore = explore, param_set = flat_space("a"))
    expect_equal(mean(one$predict(data.frame(a = x))$density), 1, tolerance = 1e-5)
    two <- trained(flat_runs(2), explore = explore, param_set = flat_space())
    grid <- expand.grid(a = x[c(TRUE, FALSE)] + 1 / 800, b = x[c(TRUE, FALSE)] + 1 / 800)
    density <- two$predict(grid)$density
    expect_equal(mean(density), 1, tolerance = 1e-5)
    expect_true(all(density >= explore))
  }
  # with integers, the sum over all of their values
  grid <- mixed_grid()
  density <- trained()$predict(grid)$density
  expect_equal(sum(grid$even * density), 1, tolerance = 1e-3)
  # few values: the kernels are narrower than the cells
  set <- paradox::ps(a = paradox::p_int(0, 2), b = paradox::p_int(0, 3, logscale = TRUE))
  data <- expand.grid(a = 0:2, b = 0:3, task = c("t1", "t2"), stringsAsFactors = FALSE)
  data$score <- -(data$a - 2)^2 - (data$b - 1)^2
  learner <- trained(data, param_set = set)
  all <- unique(data[c("a", "b")])
  even <- 1 / 3 * (log(all$b + 1) - log(pmax(all$b, 0.5))) / log(8)
  density <- learner$predict(all)$density
  expect_equal(sum(even * density), 1, tolerance = 1e-10)
  expect_gt(density[all$a == 2 & all$b == 1], 5)
})

test_that("draws follow the density, also for integers and log scales", {
  grid <- mixed_grid()
  n <- 20000
  for (explore in c(0, 0.25)) {
    learner <- trained(explore = explore)
    design <- withr::with_seed(4, learner$as_design(n))
    expect_s3_class(design, "Design")
    drawn <- original(design)
    small <- paradox::Design$new(design$param_set, design$data[1:50, ], remove_dupl = FALSE)
    expect_equal(drawn[1:50, ], as.data.frame(data.table::rbindlist(small$transpose())))
    expect_true(all(learner$predict(drawn)$inside))
    expected <- grid$even * learner$predict(grid)$density
    # integers: exact. cost: in 30 parts
    for (id in c("cost", "k", "n")) {
      cell <- function(x) if (id == "cost") pmin(floor((log10(x) + 3) * 5), 29) else x
      share <- tapply(expected, cell(grid[[id]]), sum)
      seen <- table(factor(cell(drawn[[id]]), names(share)))
      keep <- share * n >= 5
      expect_lt(sum(seen[!keep]), 40)
      test <- suppressWarnings(stats::chisq.test(seen[keep], p = share[keep], rescale.p = TRUE))
      expect_gt(test$p.value, 0.001)
    }
    # two together
    share <- tapply(expected, list(grid$n, grid$k), sum)
    seen <- table(factor(drawn$n, 1:9), factor(drawn$k, 1:50))
    keep <- share * n >= 5
    test <- suppressWarnings(stats::chisq.test(seen[keep], p = share[keep], rescale.p = TRUE))
    expect_gt(test$p.value, 0.001)
  }
})

test_that("`explore = 1` draws evenly and `explore = 0` still reaches everything", {
  even <- trained(explore = 1)
  grid <- mixed_grid()
  expect_equal(even$predict(grid)$density, rep(1, nrow(grid)))
  drawn <- original(withr::with_seed(5, even$as_design(9000)))
  expect_gt(stats::ks.test((log10(drawn$cost) + 3) / 6, "punif")$p.value, 0.001)
  expect_gt(stats::chisq.test(table(factor(drawn$n, 1:9)))$p.value, 0.001)
  share <- log(2:51 / 1:50) / log(51)
  expect_gt(stats::chisq.test(table(factor(drawn$k, 1:50)), p = share)$p.value, 0.001)
  only <- trained(explore = 0)
  expect_true(all(only$predict(grid)$density >= 0))
  expect_gt(min(only$predict(data.frame(cost = 1, k = 2, n = 1:9))$density), 0)
  expect_error(LearnerSubspaceDensity$new(explore = 1.1), "between 0 and 1")
  expect_error(LearnerSubspaceDensity$new(top_frac = 0), "top_frac")
})

test_that("units, direction and the order of the rows do not matter", {
  data <- mixed_runs()
  grid <- mixed_grid()[seq(1, 13500, by = 37), ]
  learner <- trained(data)
  expected <- learner$predict(grid)$density
  scaled <- data
  scaled$cost <- 1000 * data$cost
  milli <- paradox::ps(
    cost = paradox::p_dbl(1, 1e6, logscale = TRUE), k = paradox::p_int(1, 50, logscale = TRUE),
    n = paradox::p_int(1, 9)
  )
  other <- grid
  other$cost <- 1000 * grid$cost
  expect_equal(trained(scaled, param_set = milli)$predict(other)$density, expected)
  flipped <- data
  flipped$score <- 1 - data$score
  flipped <- LearnerSubspaceDensity$new()$train(as_task(flipped, direction = "minimize"))
  expect_equal(flipped$predict(grid)$density, expected)
  shuffled <- trained(data[withr::with_seed(6, sample(nrow(data))), ])
  expect_equal(shuffled$predict(grid)$density, expected, tolerance = 1e-12)
  # exactly, because the draws depend on the last bits
  expect_identical(learner_model(shuffled)$kernels, learner_model(learner)$kernels)
  draw <- function(learner) withr::with_seed(7, learner$as_design(50))$data
  expect_equal(draw(shuffled), draw(learner))
  expect_equal(coef(shuffled), coef(learner))
})

test_that("the good area is found and drawn from more often", {
  learner <- trained()
  expect_gt(learner$predict(data.frame(cost = 1, k = 2, n = 9))$density, 5)
  expect_lt(learner$predict(data.frame(cost = 900, k = 45, n = 1))$density, 0.3)
  # the good area of an unusual task is not lost, unlike in a region with outliers
  data <- flat_runs(n = 40, n_tasks = 12)
  data$score <- ifelse(data$task == "t3", -(data$a - 0.9)^2, -(data$a - 0.1)^2)
  new <- data.frame(a = c(0.1, 0.9), b = 0.5)
  box <- LearnerSubspaceBox$new()$train(as_task(data, flat_space()))
  expect_identical(box$predict(new)$inside, c(TRUE, FALSE))
  density <- trained(data, param_set = flat_space())$predict(new)$density
  expect_gt(density[1], density[2])
  expect_gt(density[2], 0.3)
})

test_that("with `by`, every level has its own density", {
  data <- mixed_runs(120)
  data$kind <- rep(c("low", "high"), 180)
  data$score <- ifelse(data$kind == "low", -data$n, data$n) + data$score / 100
  learner <- trained(data, by = "kind")
  expect_identical(learner$volume, c(high = 1, low = 1))
  drawn <- withr::with_seed(8, learner$as_design(4000))$data
  expect_named(drawn, c("kind", "cost", "k", "n"))
  expect_equal(mean(drawn$kind == "low"), 0.5, tolerance = 0.1)
  means <- tapply(drawn$n, drawn$kind, mean)
  grid <- mixed_grid()
  for (level in c("high", "low")) {
    grid$kind <- level
    density <- learner$predict(grid)$density
    expect_equal(sum(grid$even * density), 1, tolerance = 1e-3)
    expect_equal(means[[level]], sum(grid$n * grid$even * density), tolerance = 0.03)
    # the same as training on this level only
    own <- trained(data[data$kind == level, ])
    expect_equal(own$predict(grid)$density, density)
    expect_named(learner$as_sampler(level)$sample(2)$data, c("cost", "k", "n"))
  }
  expect_error(learner$as_design(2, level = "x"), "occurred in training")
  # also for logical values
  data$kind <- data$kind == "low"
  learner <- trained(data, by = "kind")
  expect_type(learner$as_design(3)$data$kind, "logical")
  expect_identical(quietly(learner$as_search_space())$class[["kind"]], "ParamLgl")
})

test_that("the search space is the original one, with a message", {
  learner <- trained()
  for (get in c("as_search_space", "as_param_set")) {
    expect_message(space <- learner[[get]](), "only used by `$as_design()` and `$as_sampler()`", fixed = TRUE)
    expect_length(capture_messages(learner[[get]]()), 1)
    expect_equal(data.table::as.data.table(space), data.table::as.data.table(mixed_space()))
    # so the next region can be learned in it
    expect_false("learned_region" %in% unlist(space$tags))
    expect_equal(space$trafo(list(cost = log(10), k = log(3.5), n = 2L)), list(cost = 10, k = 3L, n = 2L))
  }
  expect_no_message(learner$as_design(2))
  expect_no_message(learner$as_sampler())

  data <- mixed_runs()
  data$kind <- rep(c("x", "y"), 120)
  learner <- trained(data, by = "kind")
  space <- quietly(learner$as_search_space())
  expect_identical(space$ids(), c("kind", "cost", "k", "n"))
  expect_identical(space$levels$kind, c("x", "y"))
  expect_identical(quietly(learner$as_search_space("x"))$ids(), c("cost", "k", "n"))
  expect_identical(quietly(learner$as_param_set("x"))$ids(), c("cost", "k", "n"))
  expect_identical(quietly(learner$as_param_set())$ids(), c("cost", "k", "n"))
  expect_error(quietly(learner$as_param_set("z")), "occurred in training")
  # the learner is not changed through its results
  space$subset("kind")
  expect_identical(learner$as_design(2)$param_set$ids(), c("kind", "cost", "k", "n"))
})

test_that("predict, volume, bounds and outliers have the common structure", {
  learner <- trained()
  box <- LearnerSubspaceBox$new()$train(as_task(mixed_runs()))
  new <- data.frame(cost = c(1, 1e3, 1e4, 0), k = c(7, 50, 3, 2), n = c(5, 9, 5, 5))
  result <- predict(learner, new)
  expect_named(result, c("inside", "margin", "density"))
  expect_identical(result$inside, c(TRUE, TRUE, FALSE, FALSE))
  # 1 at the centre of the space, 0 on its limits
  u <- c(0.5, log(7.5) / log(51), 0.5)
  expect_equal(result$margin[1:2], c(1 - max(abs(2 * u - 1)), 0))
  expect_true(all(result$margin[3:4] < 0))
  expect_true(all(result$density[1:2] >= 0.25))
  # never drawn
  expect_identical(result$density[3:4], c(0, 0))
  expect_named(box$predict(new), c("inside", "margin"))
  expect_identical(nrow(learner$predict(new[0, ])), 0L)
  expect_identical(learner$predict(as_task(mixed_runs())), learner$predict(mixed_runs()))
  expect_identical(learner$volume, 1)
  expect_equal(learner$bounds, data.table::data.table(
    parameter = c("cost", "k", "n"), lower = c(1e-3, 1, 1), upper = c(1e3, 50, 9)
  ))
  expect_identical(nrow(learner$outliers), 0L)
  expect_identical(
    lapply(learner$outliers, class), lapply(box$outliers, class)
  )
  expect_identical(sort(learner$param_set$ids()), c("explore", "top_frac"))
})

test_that("coef() lists the top runs with their weights", {
  data <- mixed_runs()
  learner <- trained(data)
  runs <- coef(learner)
  expect_named(runs, c(".task", "cost", "k", "n", ".weight"))
  top <- as_task(data)$top(0.1)
  expect_identical(nrow(runs), nrow(top))
  expect_equal(sum(runs$.weight), 1)
  # every task counts the same, the best run of each the most
  expect_equal(unname(c(tapply(runs$.weight, runs$.task, sum))), rep(1 / 3, 3))
  for (name in unique(data$task)) {
    own <- data[data$task == name, ]
    best <- own[which.max(own$score), ]
    heaviest <- runs[match(name, runs$.task), ]
    expect_identical(c(heaviest$cost, heaviest$k, heaviest$n), c(best$cost, best$k, best$n))
  }
  expect_type(runs$k, "integer")
  expect_error(coef(learner, x = 1), "Unused argument: `x`")
  flat <- trained(flat_runs(), param_set = flat_space())
  expect_named(coef(flat), c(".task", "a", "b", ".weight"))

  data$kind <- rep(c("x", "y"), 120)
  runs <- coef(trained(data, by = "kind"))
  expect_named(runs, c(".level", ".task", "cost", "k", "n", ".weight"))
  expect_identical(unique(runs$.level), c("x", "y"))
  expect_equal(unname(c(tapply(runs$.weight, runs$.level, sum))), c(1, 1))
  # no past tasks, and hyperparameters with similar names
  renamed <- flat_runs(3)
  names(renamed)[1:3] <- c("weight", "task_", "level")
  renamed$task <- NULL
  one <- LearnerSubspaceDensity$new()$train(
    as_task_subspace(renamed, "score", "maximize", flat_space(c("weight", "task_", "level")))
  )
  expect_named(coef(one), c("weight", "task_", "level", ".weight"))
})

test_that("summary() and print() name the area that the draws prefer", {
  learner <- trained()
  s <- summary(learner)
  expect_s3_class(s, "summary.LearnerSubspace")
  expect_identical(s$size$n_top, nrow(coef(learner)))
  expect_identical(s$size$n_tasks, 3L)
  expect_identical(s$size$volume, 1)
  # the limits, as for all learners
  expect_identical(s$bounds, learner$bounds)
  expect_named(s$draws, c("parameter", "lower", "upper"))
  expect_true(all(s$draws$lower > s$bounds$lower | s$draws$upper < s$bounds$upper))
  # the weighted quantiles agree with those of many draws without the even share
  only <- trained(explore = 0)
  expect_equal(summary(only)$draws, s$draws)
  drawn <- original(withr::with_seed(9, only$as_design(20000)))
  for (side in 1:2) {
    limit <- s$draws[[c("lower", "upper")[side]]]
    q <- c(0.1, 0.9)[side]
    expect_equal(mean(drawn$cost <= limit[1]), q, tolerance = 0.05)
    for (j in 2:3) {
      value <- drawn[[c("cost", "k", "n")[j]]]
      expect_gte(mean(value <= limit[j]), q - 0.01)
      expect_lte(mean(value < limit[j]), q + 0.01)
    }
  }
  text <- paste(capture.output(print(learner), print(s)), collapse = "\n")
  expect_match(text, "explore = 0.25")
  expect_match(text, "24 top runs of 3 past tasks")
  expect_match(text, "Middle 80%")
  expect_no_match(text, "save little")
  expect_output(print(LearnerSubspaceDensity$new()), "Not trained yet")
  learner$param_set$values$explore <- 0.5
  expect_output(print(learner), "Train again")
  expect_message(learner$as_design(1), "Train again")

  data <- mixed_runs()
  data$kind <- rep(c("x", "y"), 120)
  by <- trained(data, by = "kind")
  expect_named(summary(by)$size, c("level", "n_top", "n_tasks", "n_outliers", "outlier_weight", "volume"))
  expect_identical(summary(by)$bounds, by$bounds)
  expect_identical(summary(by)$draws$level, rep(c("x", "y"), each = 3))
  # without draws close to top runs there is nothing to show
  even <- trained(explore = 1)
  expect_null(summary(even)$draws)
  expect_no_match(capture.output(print(even), print(summary(even))), "80%")
  expect_null(summary(LearnerSubspaceBox$new()$train(as_task(mixed_runs())))$draws)
  expect_output(print(by), "level")
  expect_output(print(summary(by)), "level")
})

test_that("special data: constant columns, one parameter, one run, all equal", {
  data <- flat_runs()
  data$b <- 0.5
  learner <- trained(data, param_set = flat_space())
  density <- learner$predict(data.frame(a = 0.3, b = c(0.5, 0.9)))$density
  expect_gt(density[1], 10)
  expect_gte(density[2], 0.25)
  drawn <- withr::with_seed(10, learner$as_design(500))$data
  expect_true(all(is.finite(drawn$b)))

  one <- trained(data[1, ], param_set = flat_space())
  expect_identical(nrow(coef(one)), 1L)
  expect_equal(nrow(one$as_design(10)$data), 10)
  same <- data
  same$score <- 1
  expect_identical(nrow(coef(trained(same, param_set = flat_space()))), 180L)
  # at the corners of the space
  corner <- data.frame(a = c(0, 1), b = c(1, 1), task = "t", score = 1)
  drawn <- withr::with_seed(11, trained(corner, explore = 0, param_set = flat_space())$as_design(200))$data
  expect_true(all(drawn$a >= 0 & drawn$a <= 1 & drawn$b <= 1))
})

test_that("a clone and a saved learner work like the original", {
  learner <- trained()
  copy <- learner$clone(deep = TRUE)
  file <- withr::local_tempfile()
  saveRDS(learner, file)
  new <- mixed_grid()[c(1, 500, 7000), ]
  for (other in list(copy, readRDS(file))) {
    expect_identical(other$predict(new), learner$predict(new))
    expect_identical(
      withr::with_seed(12, other$as_design(5)$data), withr::with_seed(12, learner$as_design(5)$data)
    )
  }
  copy$param_set$values$explore <- 1
  expect_identical(learner$param_set$values$explore, 0.25)
  copy$.__enclos_env__$private$.version <- "0.0.1"
  expect_warning(copy$predict(new), "created with spacefinder 0.0.1")
})

test_that("held-out tasks are drawn with the density", {
  data <- flat_runs()
  task <- as_task(data, flat_space())
  res <- resample_subspace(task, LearnerSubspaceDensity$new(), n_evals = c(1, 5))
  rows <- res$results[res$results$n_evals == 1, ]
  expect_identical(rows$coverage, rep(1, 3))
  expect_identical(rows$volume, rep(1, 3))
  expect_identical(rows$n_inside, rep(60L, 3))
  held <- data[data$task == "t2", ]
  # the density of the draws close to top runs, without the even share
  close <- trained(data[data$task != "t2", ], explore = 0, param_set = flat_space())$predict(held)$density
  weight <- 0.25 / 60 + 0.75 * close / sum(close)
  expect_equal(sum(weight), 1)
  best <- max(held$score)
  expect_equal(rows$regret[2],
    (best - sum(weight * held$score)) / (best - stats::median(held$score)))
  expect_true(all(rows$gain > 0))
  # even draws are the whole search space
  even <- resample_subspace(task, LearnerSubspaceDensity$new(explore = 1))$results
  expect_equal(even$gain, rep(0, 3))
  expect_output(print(res), "LearnerSubspaceDensity")
  # with one half, it is the same as `top_runs` in a box that is the whole search space
  box <- LearnerSubspaceBox$new(max_outlier_frac = 0, min_width = 1, density = "top_runs")
  expect_equal(
    resample_subspace(task, LearnerSubspaceDensity$new(explore = 0.5), n_evals = c(1, 5))$results,
    resample_subspace(task, box, n_evals = c(1, 5))$results
  )
  # no run of the held-out task is close to a top run: all count the same
  expect_identical(mix_weight(rep(0, 4), 0), rep(0.25, 4))
})

test_that("tune_subspace() compares the density with regions", {
  skip_on_cran()
  task <- as_task(flat_runs(), flat_space())
  learners <- list(LearnerSubspaceBox$new(), LearnerSubspaceDensity$new())
  tuned <- tune_subspace(task, learners, top_frac = c(0.1, 0.2), max_outlier_frac = c(0, 0.1, 0.2),
    density = c("uniform", "top_runs"))
  results <- tuned$results
  # no value of max_outlier_frac or density applies to the second learner
  expect_identical(c(table(results$learner)), c(Box = 12L, Density = 2L))
  own <- results[results$learner == "Density", ]
  expect_true(all(is.na(own$max_outlier_frac)) && all(is.na(own$density)))
  expect_identical(own$shape, rep("density", 2))
  expect_identical(own$volume, c(1, 1))
  for (i in 1:2) {
    alone <- summary(resample_subspace(task, LearnerSubspaceDensity$new(own$top_frac[i])))
    expect_equal(own$mean_regret[i], alone$mean_regret)
  }
  expect_output(print(tuned), "Best: ")
  # only the density: the settings it does not have are not named
  alone <- tune_subspace(task, LearnerSubspaceDensity$new(), max_outlier_frac = c(0, 0.1))
  expect_identical(nrow(alone$results), 1L)
  expect_output(print(alone), "Best: Density with top_frac = 0.1 and explore = 0.25 \\(mean")
  expect_s3_class(alone$learner, "LearnerSubspaceDensity")
  expect_true(alone$learner$is_trained)
  expect_error(tune_subspace(task, LearnerSubspaceDensity$new(), top_frac = 2), "top_frac")
  # wrong values are an error, although this learner does not use them
  expect_error(tune_subspace(task, LearnerSubspaceDensity$new(), density = "even"), "top_runs")
  expect_error(tune_subspace(task, LearnerSubspaceDensity$new(), max_outlier_frac = 0.9), "between 0 and 0.5")
  # the share of even draws is part of the results
  expect_identical(own$explore, c(0.25, 0.25))
  expect_true(all(is.na(results$explore[results$learner == "Box"])))
  several <- tune_subspace(task, list(LearnerSubspaceDensity$new(), LearnerSubspaceDensity$new(explore = 0.5)))
  expect_setequal(several$results$explore, c(0.25, 0.5))
  expect_output(print(several), "explore +mean_regret")
  regions <- tune_subspace(task, LearnerSubspaceBox$new())
  expect_identical(regions$results$explore, NA_real_)
  expect_no_match(capture.output(print(regions)), "explore")
  skip_if_not_installed("ggplot2")
  for (type in c("gain", "coverage")) {
    expect_no_warning(ggplot2::ggplot_build(ggplot2::autoplot(tuned, type = type)))
  }
  labels <- levels(ggplot2::autoplot(tuned)$data$label)
  expect_false(any(grepl("NA", labels)))
  expect_true("Density, top_frac 0.1" %in% labels)
})

test_that("the draws work with design_points and hyperband", {
  skip_if_not_installed("mlr3tuning")
  skip_if_not_installed("rpart")
  space <- paradox::ps(
    cp = paradox::p_dbl(1e-4, 0.1, logscale = TRUE), minsplit = paradox::p_int(2, 60, logscale = TRUE)
  )
  runs <- withr::with_seed(1, data.frame(
    cp = 10^runif(40, -4, -1), minsplit = sample(2:60, 40, TRUE), task = "s"
  ))
  runs$score <- -abs(log10(runs$cp) + 2)
  learner <- LearnerSubspaceDensity$new()$train(as_task(runs, space))
  tune <- function(tuner, search_space) {
    instance <- mlr3tuning::ti(
      task = mlr3::tsk("sonar"), learner = mlr3::lrn("classif.rpart"),
      resampling = mlr3::rsmp("holdout"), measures = mlr3::msr("classif.ce"),
      search_space = search_space, terminator = bbotk::trm("none")
    )
    invisible(utils::capture.output(withr::with_seed(1, tuner$optimize(instance))))
    instance$archive$data
  }
  design <- learner$as_design(3)$data
  data <- tune(mlr3tuning::tnr("design_points", design = design, batch_size = 3),
    quietly(learner$as_search_space()))
  expect_equal(data[, names(design), with = FALSE], design)

  skip_on_cran()
  skip_if_not_installed("mlr3hyperband")
  budget <- paradox::ps(xval = paradox::p_int(1, 4, tags = "budget"))
  data <- tune(mlr3tuning::tnr("hyperband", eta = 2, sampler = learner$as_sampler()), c(space, budget))
  expect_setequal(data$xval, c(1, 2, 4))
})

test_that("plots show the density", {
  skip_if_not_installed("ggplot2")
  # the values behind the shading, as drawn
  shading <- function(plot) {
    index <- which(vapply(plot$layers, function(l) inherits(l$geom, "GeomRaster"), logical(1)))
    lapply(index, function(i) plot$layers[[i]]$data)
  }
  learner <- trained(flat_runs(), param_set = flat_space())
  plot <- ggplot2::autoplot(learner, task = as_task(flat_runs(), flat_space()))
  expect_no_warning(ggplot2::ggplot_build(plot))
  data <- shading(plot)[[1]]
  expect_equal(data$density, learner$predict(data.frame(a = data$x, b = data$y))$density)

  skip_on_cran()
  # three: every pair shows the mean over the hidden hyperparameter
  learner <- trained(mixed_runs())
  plot <- ggplot2::autoplot(learner)
  expect_no_warning(ggplot2::ggplot_build(plot))
  expect_length(shading(plot), 3)
  pair <- ggplot2::autoplot(learner, parameters = c("cost", "n"), task = as_task(mixed_runs()))
  expect_no_warning(ggplot2::ggplot_build(pair))
  data <- shading(pair)[[1]]
  some <- withr::with_seed(13, sample(nrow(data), 5))
  for (i in some) {
    new <- data.frame(cost = data$x[i], k = 1:50, n = floor(data$y[i] + 0.5))
    expect_equal(data$density[i], sum(log(2:51 / 1:50) / log(51) * learner$predict(new)$density))
  }
  # one: a curve
  strip <- ggplot2::autoplot(learner, parameters = "cost", task = as_task(mixed_runs()))
  expect_no_warning(ggplot2::ggplot_build(strip))
  grid <- mixed_grid()
  curve <- strip$layers[[which(vapply(strip$layers, function(l) inherits(l$geom, "GeomLine"), logical(1)))]]$data
  grid$at <- grid$even * learner$predict(grid)$density * 30
  mean_density <- tapply(grid$at, grid$cost, sum)
  expect_equal(stats::approx(log(curve$x), curve$density, log(as.numeric(names(mean_density))))$y,
    as.numeric(mean_density), tolerance = 1e-3)

  data <- mixed_runs()
  data$kind <- rep(c("x", "y"), 120)
  by <- trained(data, by = "kind")
  for (plot in list(
    ggplot2::autoplot(by, level = "x"), ggplot2::autoplot(by, parameters = c("k", "n")),
    ggplot2::autoplot(by, parameters = "n")
  )) {
    expect_no_warning(ggplot2::ggplot_build(plot))
  }
  expect_error(ggplot2::autoplot(by), "choose one `level`")
  expect_error(ggplot2::autoplot(by, x = 1), "Unused argument")
  grDevices::pdf(NULL)
  withr::defer(grDevices::dev.off())
  expect_no_warning(plot(by, level = "y"))
})
