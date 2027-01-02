# Two groups of past tasks: "low" is best at a = 0.2, "high" at a = 0.8
group_runs <- function(n = 50, each = 3, size = NULL) {
  withr::with_seed(1, {
    names <- c(paste0("low", seq_len(each)), paste0("high", seq_len(each)))
    runs <- lapply(names, function(name) {
      m <- if (is.null(size)) n else size[[name]]
      a <- runif(m)
      b <- runif(m)
      best <- if (startsWith(name, "low")) 0.2 else 0.8
      data.frame(a = a, b = b, task = name, score = -(a - best)^2 + rnorm(m, sd = 0.02))
    })
    do.call(rbind, runs)
  })
}

unit_space <- function() paradox::ps(a = paradox::p_dbl(0, 1), b = paradox::p_dbl(0, 1))

as_task <- function(data, param_set = unit_space(), direction = "maximize", ...) {
  as_task_subspace(data, "score", direction, param_set, task_col = "task", ...)
}

first_tries <- function(n = 10, best = 0.2, seed = 2) {
  withr::with_seed(seed, {
    a <- runif(n)
    data.frame(a = a, b = runif(n), score = -(a - best)^2)
  })
}

# the definition, written out one pair and one run at a time. `past` and `new` hold the
# positions in [0, 1]
slow_agreement <- function(past, past_y, new, new_y, past_level = NULL, new_level = NULL) {
  p <- ncol(past)
  predict_rank <- function(i) {
    rows <- seq_len(nrow(past))
    if (!is.null(new_level)) rows <- which(past_level == new_level[i])
    if (length(rows) == 0) return(0)
    h <- 0.3 * length(rows)^(-1 / (p + 4))
    w <- vapply(rows, function(r) exp(-sum((past[r, ] - new[i, ])^2) / (2 * h^2)) + 1e-12, 0)
    sum(w * rank(past_y[rows]) / length(rows)) / sum(w)
  }
  predicted <- vapply(seq_along(new_y), predict_rank, 0)
  right <- numeric()
  for (i in seq_along(new_y)) {
    for (j in seq_len(i - 1)) {
      if (new_y[i] == new_y[j] || (!is.null(new_level) && new_level[i] != new_level[j])) next
      gap <- (predicted[i] - predicted[j]) * (new_y[i] - new_y[j])
      right <- c(right, if (abs(gap) < 1e-15) 0.5 else as.numeric(gap > 0))
    }
  }
  mean(right)
}

test_that("the agreement and the weight are those of the definition", {
  # tasks with different numbers of runs, and equal results
  data <- group_runs(size = list(low1 = 12, low2 = 50, low3 = 1, high1 = 30, high2 = 7, high3 = 80))
  data$score <- round(data$score, 2)
  new <- first_tries(9)
  new$score <- round(new$score, 1)
  new <- rbind(new, new[3, ])
  result <- task_similarity(as_task(data), new)
  expect_s3_class(result, "data.table")
  expect_named(result, c("task", "agreement", "weight"))
  expect_identical(result$task, c("high1", "high2", "high3", "low1", "low2", "low3"))
  expected <- vapply(result$task, function(name) {
    runs <- data[data$task == name, ]
    slow_agreement(as.matrix(runs[c("a", "b")]), runs$score, as.matrix(new[c("a", "b")]), new$score)
  }, 0)
  expect_equal(result$agreement, unname(expected))
  # a single run says nothing
  expect_identical(result$agreement[6], 0.5)
  # the number of tries that give as many pairs with different results
  i <- utils::combn(10, 2)
  n_pairs <- sum(new$score[i[1, ]] != new$score[i[2, ]])
  expect_lt(n_pairs, 45)
  n <- (1 + sqrt(1 + 8 * n_pairs)) / 2
  expect_equal(result$weight, unname(exp(n * (expected - max(expected)))))
  # all pairs usable: the number of tries
  result <- task_similarity(as_task(data), first_tries(9))
  expect_equal(result$weight, exp(9 * (result$agreement - max(result$agreement))))
})

test_that("tries with equal results do not count as information", {
  task <- as_task(group_runs())
  new <- first_tries(10)
  new$score <- 1
  # only one pair: one try of the level `y` is better than the other
  data <- group_runs()
  data$kind <- rep(c("x", "y"), 150)
  new$kind <- c(rep("x", 8), "y", "y")
  new$score[10] <- 2
  expect_message(result <- task_similarity(as_task(data, by = "kind"), new), "only 1 pair")
  expect_true(all(result$agreement %in% c(0, 1)))
  expect_equal(result$weight, exp(2 * (result$agreement - 1)))
  # one try differs from nine equal ones: 9 pairs, like between 4 and 5 tries
  new$score <- c(rep(1, 9), 2)
  expect_message(result <- task_similarity(task, new), "contain the same try")
  expect_equal(result$weight, exp((1 + sqrt(73)) / 2 * (result$agreement - max(result$agreement))))
})

test_that("task names that are numbers fit to numeric names in a table of weights", {
  data <- group_runs()
  names <- c(1.5, 2, 0.25, 100000, 3, 4)
  data$task <- c("1.5", "2", "0.25", "100000", "3", "4")[match(data$task, unique(data$task))]
  task <- as_task(data)
  given <- LearnerSubspaceBox$new()$train(task, weights = data.frame(task = names, weight = 1:6))
  named <- LearnerSubspaceBox$new()$train(task, weights = stats::setNames(1:6, unique(data$task)))
  expect_identical(given$bounds, named$bounds)
})

test_that("extreme results do not hide the order of the others", {
  data <- group_runs()
  data$score <- -data$score
  new <- first_tries(12)
  new$score <- -new$score
  minimize <- function(data, new) task_similarity(as_task(data, direction = "minimize"), new)
  expected <- minimize(data, new)
  # failed runs with a huge error, which are the worst runs anyway
  worst <- function(data) {
    data$score[which.max(data$score)] <- 1e13
    data
  }
  past <- do.call(rbind, lapply(split(data, data$task), worst))
  expect_equal(minimize(past, new), expected)
  expect_equal(minimize(data, worst(new)), expected)
  expect_equal(tied_rank(c(3, 1e13, 1, 1 + 1e-15, 2)), c(4, 5, 1.5, 1.5, 3))
  expect_equal(tied_rank(-c(3, 1e13, 1, 1 + 1e-15, 2)), c(2, 1, 4.5, 4.5, 3))
  expect_equal(tied_rank(c(0, -1e-20, 1e-20)), c(2, 1, 3))
})

test_that("differences in the last bits are ties", {
  # 0.1 + 0.2 is not 0.3
  pairs <- cbind(c(1, 2), c(1, 3), c(3, 1))
  expect_identical(pair_order(c(0.1 + 0.2, 0.3, 0.2), pairs, 1e-12), c(0, 1, -1))
  # results
  task <- as_task(group_runs())
  new <- rbind(first_tries(8), first_tries(8))
  exact <- task_similarity(task, new)
  new$score[9:16] <- new$score[9:16] * (1 + 4e-16)
  expect_false(identical(new$score[1:8], new$score[9:16]))
  expect_equal(task_similarity(task, new), exact)
  # predictions: by symmetry, they are equal for tries on both sides of the middle
  a <- c(0.1, 0.23, 0.37)
  past <- data.frame(a = c(a, 1 - a), b = 0.5, score = c(3, 1, 2), task = "t")
  for (d in c(0.03, 0.11, 0.17, 0.29, 0.41)) {
    tries <- data.frame(a = c(0.5 - d, 0.5 + d), b = 0.5, score = c(1, 2))
    expect_identical(suppressMessages(task_similarity(as_task(past), tries))$agreement, 0.5)
  }
})

test_that("positions are those of the search space, also for integers and log scales", {
  space <- paradox::ps(
    cost = paradox::p_dbl(1e-3, 1e3, logscale = TRUE), n = paradox::p_int(1, 9)
  )
  data <- withr::with_seed(3, data.frame(
    cost = 10^runif(90, -3, 3), n = sample(1:9, 90, TRUE), task = rep(c("x", "y", "z"), 30),
    score = runif(90)
  ))
  new <- withr::with_seed(4, data.frame(cost = 10^runif(8, -3, 3), n = sample(1:9, 8), score = runif(8)))
  u <- function(data) cbind((log10(data$cost) + 3) / 6, (data$n - 0.5) / 9)
  result <- task_similarity(as_task(data, space), new)
  expected <- vapply(c("x", "y", "z"), function(name) {
    runs <- data[data$task == name, ]
    slow_agreement(u(runs), runs$score, u(new), new$score)
  }, 0)
  expect_equal(result$agreement, unname(expected))
})

test_that("the similar group gets almost all the weight", {
  task <- as_task(group_runs())
  for (best in c(0.2, 0.8)) {
    result <- task_similarity(task, first_tries(20, best))
    right <- startsWith(result$task, if (best == 0.2) "low" else "high")
    expect_gt(sum(result$weight[right]) / sum(result$weight), 0.99)
    expect_true(all(result$agreement[right] > 0.8 & result$agreement[!right] < 0.5))
    expect_identical(max(result$weight), 1)
  }
})

test_that("units, direction and the order of the rows do not matter", {
  data <- group_runs()
  new <- first_tries()
  expected <- task_similarity(as_task(data), new)
  shuffled <- data[withr::with_seed(5, sample(nrow(data))), ]
  expect_equal(task_similarity(as_task(shuffled), new[10:1, ]), expected)
  # only the order of the results counts, in the past and now
  other <- data
  other$score <- exp(5 * data$score)
  scaled <- new
  scaled$score <- 7 + 1000 * new$score
  expect_equal(task_similarity(as_task(other), scaled), expected)
  flipped <- data
  flipped$score <- 1 - data$score
  tries <- new
  tries$score <- 1 - new$score
  expect_equal(task_similarity(as_task(flipped, direction = "minimize"), tries), expected)
})

test_that("with `by`, only runs of the same level are compared", {
  data <- group_runs(80)
  data$kind <- rep(c("x", "y"), 240)
  # low1 has no runs of the level y
  data <- data[!(data$task == "low1" & data$kind == "y"), ]
  new <- first_tries(12)
  new$kind <- rep(c("x", "y", "y"), 4)
  result <- task_similarity(as_task(data, by = "kind"), new)
  expected <- vapply(result$task, function(name) {
    runs <- data[data$task == name, ]
    slow_agreement(as.matrix(runs[c("a", "b")]), runs$score, as.matrix(new[c("a", "b")]), new$score,
      runs$kind, new$kind)
  }, 0)
  expect_equal(result$agreement, unname(expected))
  # a level without past runs contributes ties
  new$kind <- "z"
  expect_identical(task_similarity(as_task(data, by = "kind"), new)$agreement, rep(0.5, 6))
  # no pair within a level
  new <- new[1:2, ]
  new$kind <- c("x", "y")
  expect_error(task_similarity(as_task(data, by = "kind"), new), "at least 2 .*same value of 'kind'")
})

test_that("`level` names the value of `by` that was tuned", {
  data <- group_runs(80)
  data$kind <- rep(c("x", "y"), 240)
  data$score <- ifelse(data$kind == "y", -data$score, data$score)
  task <- as_task(data, by = "kind")
  new <- first_tries(12)
  expect_error(task_similarity(task, new), "Set `level`.*'x', 'y'")
  for (name in c("x", "y")) {
    with_column <- cbind(new, kind = name)
    expect_equal(task_similarity(task, new, level = name), task_similarity(task, with_column))
    expect_error(task_similarity(task, with_column, level = name), "Leave `level` out")
  }
  for (bad in list("z", c("x", "y"), NA, character())) {
    expect_error(task_similarity(task, new, level = bad), "one value of 'kind'.*'x', 'y'")
  }
  expect_error(task_similarity(as_task(group_runs()), new, level = "x"), "no `by` column")
  data$kind <- data$kind == "x"
  logical <- as_task(data, by = "kind")
  expect_equal(task_similarity(logical, new, level = TRUE), task_similarity(task, new, level = "x"))
  expect_equal(task_similarity(logical, new, level = FALSE), task_similarity(task, new, level = "y"))
})

test_that("too few tries are an error or a message", {
  task <- as_task(group_runs())
  new <- first_tries(10)
  expect_error(task_similarity(task, new[1, ]), "at least 2")
  new$score <- 1
  expect_error(task_similarity(task, new), "at least 2 .*different")
  expect_message(task_similarity(task, first_tries(4)), "Too few.*only 6 pairs")
  expect_no_message(task_similarity(task, first_tries(5)))
  new <- first_tries(10)
  new$score[2] <- NA
  expect_error(task_similarity(task, new), "missing")
  expect_error(task_similarity(task, new[c("a", "b")]), "score")
  expect_error(task_similarity(task, new[c("a", "score")]), "'b'|missing")
  expect_error(task_similarity(task, 1), "data.frame")
  expect_error(task_similarity(group_runs(), new), "as_task_subspace")
  alone <- as_task_subspace(group_runs(), "score", "maximize", unit_space())
  expect_error(task_similarity(alone, first_tries()), "task_col")
})

test_that("a tuning archive gives the same as a table", {
  skip_if_not_installed("bbotk")
  data <- group_runs()
  space <- unit_space()
  run <- function(codomain, fun, n = 8) {
    objective <- bbotk::ObjectiveRFun$new(fun, domain = space, codomain = codomain)
    instance <- bbotk::oi(objective, terminator = bbotk::trm("evals", n_evals = n))
    invisible(utils::capture.output(
      withr::with_seed(6, bbotk::opt("random_search", batch_size = n)$optimize(instance))
    ))
    instance
  }
  # a measure with another name that is minimised
  instance <- run(paradox::ps(error = paradox::p_dbl(tags = "minimize")),
    function(xs) list(error = (xs$a - 0.2)^2))
  table <- data.table::copy(instance$archive$data)[, c("a", "b")]
  table$score <- -instance$archive$data$error
  expected <- task_similarity(as_task(data), table)
  expect_equal(task_similarity(as_task(data), instance), expected)
  expect_equal(task_similarity(as_task(data), instance$archive), expected)
  # failed runs are left out, as in the import
  failing <- instance$archive$clone(deep = TRUE)
  failing$data <- data.table::copy(failing$data)
  data.table::set(failing$data, c(2L, 5L), "error", NaN)
  expect_message(result <- task_similarity(as_task(data), failing), "Left out 2")
  expect_equal(result, task_similarity(as_task(data), table[-c(2, 5), ]))
  # several measures: the one with the name of the past runs
  two <- paradox::ps(score = paradox::p_dbl(tags = "maximize"), time = paradox::p_dbl(tags = "minimize"))
  objective <- bbotk::ObjectiveRFun$new(function(xs) list(score = xs$a, time = xs$b), space, two)
  several <- bbotk::oi(objective, terminator = bbotk::trm("evals", n_evals = 8))
  invisible(utils::capture.output(withr::with_seed(7, bbotk::opt("random_search")$optimize(several))))
  table <- data.table::copy(several$archive$data)[, c("a", "b", "score")]
  expect_equal(task_similarity(as_task(data), several), task_similarity(as_task(data), table))
  names(data)[4] <- "auc"
  other <- as_task_subspace(data, "auc", "maximize", space, task_col = "task")
  expect_error(task_similarity(other, several), "several measures")
})

test_that("tries from a learned search space and an AutoTuner can be used", {
  skip_on_cran()
  skip_if_not_installed("mlr3tuning")
  skip_if_not_installed("rpart")
  space <- paradox::ps(
    cp = paradox::p_dbl(1e-4, 0.1, logscale = TRUE), minsplit = paradox::p_int(2, 64, logscale = TRUE)
  )
  runs <- withr::with_seed(1, data.frame(
    cp = 10^runif(60, -4, -1), minsplit = sample(2:64, 60, TRUE), task = rep(c("x", "y", "z"), 20)
  ))
  runs$score <- -abs(log10(runs$cp) + c(2, 3, 4))
  task <- as_task(runs, space)
  learner <- LearnerSubspaceEllipsoid$new(top_frac = 0.5)$train(task)
  at <- mlr3tuning::auto_tuner(
    tuner = mlr3tuning::tnr("random_search", batch_size = 8),
    learner = mlr3::lrn("classif.rpart"), resampling = mlr3::rsmp("holdout"),
    measure = mlr3::msr("classif.ce"), search_space = learner$as_search_space(), term_evals = 8
  )
  invisible(utils::capture.output(withr::with_seed(1, at$train(mlr3::tsk("sonar")))))
  table <- data.table::rbindlist(at$archive$data$x_domain)
  table$score <- -at$archive$data$classif.ce
  expect_equal(task_similarity(task, at), task_similarity(task, table))
})

test_that("an instance that tuned one value of `by` needs `level`", {
  skip_if_not_installed("mlr3tuning")
  skip_if_not_installed("rpart")
  space <- paradox::ps(
    cp = paradox::p_dbl(1e-4, 0.1, logscale = TRUE), minsplit = paradox::p_int(2, 64, logscale = TRUE)
  )
  runs <- withr::with_seed(1, data.frame(
    cp = 10^runif(120, -4, -1), minsplit = sample(2:64, 120, TRUE), task = rep(c("x", "y", "z"), 40),
    split = rep(c("gini", "information"), each = 60)
  ))
  runs$score <- -abs(log10(runs$cp) + c(2, 3, 4))
  task <- as_task(runs, space, by = "split")
  learner <- LearnerSubspaceEllipsoid$new(top_frac = 0.5)$train(task)
  instance <- mlr3tuning::ti(
    task = mlr3::tsk("sonar"), learner = mlr3::lrn("classif.rpart"),
    resampling = mlr3::rsmp("holdout"), measures = mlr3::msr("classif.ce"),
    search_space = learner$as_search_space(level = "gini"),
    terminator = bbotk::trm("evals", n_evals = 8)
  )
  invisible(utils::capture.output(
    withr::with_seed(1, mlr3tuning::tnr("random_search", batch_size = 8)$optimize(instance))
  ))
  table <- data.table::rbindlist(instance$archive$data$x_domain)
  table$score <- -instance$archive$data$classif.ce
  quietly <- suppressMessages
  expect_equal(quietly(task_similarity(task, instance, level = "gini")),
    quietly(task_similarity(task, table, level = "gini")))
  expect_error(task_similarity(task, instance), "Set `level`")
  expect_error(task_similarity(task, instance, level = "other"), "'gini', 'information'")
})

# ---- weights in `$train()` ----

all_learners <- list(
  box = LearnerSubspaceBox, ellipsoid = LearnerSubspaceEllipsoid,
  parallelotope = LearnerSubspaceParallelotope, density = LearnerSubspaceDensity
)
model_of <- function(learner) learner_model(learner)

test_that("equal weights give exactly the same as none", {
  task <- as_task(group_runs())
  for (class in all_learners) {
    plain <- class$new()$train(task)
    for (weights in list(
      stats::setNames(rep(1 / 3, 6), rev(task$task_names)),
      data.frame(task = factor(task$task_names), agreement = 0.5, weight = 4)
    )) {
      expect_identical(model_of(class$new()$train(task, weights)), model_of(plain))
    }
    # the scale does not matter
    weights <- stats::setNames(1:6, task$task_names)
    expect_equal(model_of(class$new()$train(task, 10 * weights)), model_of(class$new()$train(task, weights)))
  }
})

test_that("tasks with weight 0 are not used at all", {
  data <- group_runs()
  task <- as_task(data)
  few <- as_task(data[startsWith(data$task, "low"), ])
  weights <- stats::setNames(c(1e-8, 0, 0, 1, 1, 1), task$task_names)
  for (class in all_learners) {
    weighted <- model_of(class$new()$train(task, weights))
    alone <- model_of(class$new()$train(few))
    # the row numbers of the low tasks are the same in both
    same <- setdiff(names(alone), c("outliers", "runs"))
    expect_identical(weighted[same], alone[same])
    expect_equal(weighted$outliers, alone$outliers)
  }
  # a value of `by` that occurs only in them has no region
  data$kind <- ifelse(data$task == "high1", "rare", rep(c("x", "y"), 150))
  expect_message(
    learner <- LearnerSubspaceBox$new()$train(as_task(data, by = "kind"), weights), "'rare'"
  )
  expect_named(learner$volume, c("x", "y"))
  expect_identical(learner$as_search_space()$levels$kind, c("x", "y"))
})

test_that("weights pull every learner towards the heavy tasks", {
  data <- group_runs()
  task <- as_task(data)
  low <- startsWith(task$task_names, "low")
  centre <- function(learner) mean(unlist(learner$bounds[1, c("lower", "upper")]))
  for (name in names(all_learners)) {
    train <- function(heavy) {
      weights <- stats::setNames(ifelse(low == heavy, 1, 0.02), task$task_names)
      all_learners[[name]]$new()$train(task, weights)
    }
    to_low <- train(TRUE)
    to_high <- train(FALSE)
    if (name == "density") {
      new <- data.frame(a = c(0.2, 0.8), b = 0.5)
      expect_gt(to_low$predict(new)$density[1], 5 * to_low$predict(new)$density[2])
      expect_gt(to_high$predict(new)$density[2], 5 * to_high$predict(new)$density[1])
      runs <- coef(to_low)
      expect_equal(sum(runs$.weight[startsWith(runs$.task, "high")]), 0.06 / 3.06)
    } else {
      # the light group has less weight than the outliers, so it can be left out
      expect_lt(centre(to_low), 0.35)
      expect_gt(centre(to_high), 0.65)
      expect_lt(to_low$volume, 0.8 * all_learners[[name]]$new()$train(task)$volume)
      out <- to_low$outliers
      expect_gt(mean(startsWith(out$task, "high")), 0.5)
      expect_lte(sum(out$.weight), 0.1 + 1e-9)
      # 0.02 / 3.06, shared by 5 top runs
      expect_equal(out$.weight[startsWith(out$task, "high")][1], 0.02 / 3.06 / 5)
    }
  }
})

test_that("each region of `by` uses the weights of the tasks it has", {
  data <- group_runs(80)
  data$kind <- rep(c("x", "y"), 240)
  task <- as_task(data, by = "kind")
  weights <- stats::setNames(c(1, 2, 3, 4, 5, 6), task$task_names)
  learner <- LearnerSubspaceDensity$new()$train(task, weights)
  runs <- coef(learner)
  for (name in c("x", "y")) {
    own <- runs[runs$.level == name, ]
    expect_equal(c(tapply(own$.weight, own$.task, sum)), weights / 21)
  }
  one <- LearnerSubspaceDensity$new()$train(as_task(data[data$kind == "x", ]), weights)
  expect_equal(coef(one)$.weight, runs$.weight[runs$.level == "x"])
})

test_that("unusable weights are an error", {
  task <- as_task(group_runs())
  good <- stats::setNames(1:6, task$task_names)
  train <- function(weights, on = task) LearnerSubspaceBox$new()$train(on, weights)
  expect_error(train(good[-1]), "No weight for .*'high1'")
  expect_error(train(c(good, other = 1)), "'other'")
  expect_error(train(c(good, high1 = 1)), "more than one weight.*'high1'")
  expect_error(train(replace(good, 2, -1)), "negative")
  expect_error(train(replace(good, 2, NA)), "missing")
  expect_error(train(replace(good, 2, Inf)), "infinite")
  expect_error(train(0 * good), "above 0")
  expect_error(train(unname(good)), "named")
  expect_error(train("a"), "`weights` must be")
  expect_error(train(data.frame(task = names(good))), "'weight'")
  expect_error(train(data.frame(task = names(good), weight = "1")), "numeric")
  alone <- as_task_subspace(group_runs(), "score", "maximize", unit_space())
  expect_error(train(good, alone), "task_col")
  # a failed call keeps the previous result
  learner <- LearnerSubspaceBox$new()$train(task, good)
  before <- model_of(learner)
  expect_error(learner$train(task, -good))
  expect_identical(model_of(learner), before)
})

test_that("large whole numbers as names of tasks work in every form", {
  data <- group_runs()
  ids <- c(100000L, 200000L, 123456L, 1000000L, 7L, 2147480000L)
  data$task <- ids[match(data$task, unique(data$task))]
  task <- as_task(data)
  expect_identical(task$task_names, as.character(c("7", "100000", "123456", "200000", "1000000", "2147480000")))
  value <- seq_along(ids)
  expected <- model_of(LearnerSubspaceDensity$new()$train(task, data.frame(task = ids, weight = value)))
  expect_setequal(expected$runs$.task, task$task_names)
  for (weights in list(
    data.frame(task = as.double(ids), weight = value),
    data.frame(task = format(ids, scientific = FALSE, trim = TRUE), weight = value),
    stats::setNames(value, sprintf("%d", ids)),
    data.frame(task = factor(sprintf("%d", ids)), weight = value)
  )) {
    expect_identical(model_of(LearnerSubspaceDensity$new()$train(task, weights)), expected)
  }
  expect_identical(task_similarity(task, first_tries())$task, task$task_names)
  expect_setequal(resample_subspace(task, LearnerSubspaceBox$new())$results$task, task$task_names)
})

test_that("the weights are named in the output, and forgotten when training again", {
  task <- as_task(group_runs())
  weights <- task_similarity(task, first_tries(12))
  effective <- sum(weights$weight)^2 / sum(weights$weight^2)
  for (class in all_learners) {
    learner <- class$new()$train(task, weights)
    text <- capture.output(print(learner), print(summary(learner)))
    expect_identical(sum(grepl("weighted: 6 past tasks count like", text)), 2L)
    expect_true(any(grepl(format(effective, digits = 2), text, fixed = TRUE)))
    expect_equal(summary(learner)$weights, weights[, c("task", "weight")])
    learner$train(task)
    expect_null(summary(learner)$weights)
    expect_false(any(grepl("weighted", capture.output(print(learner)))))
  }
  # checking a learner does not use the weights it was trained with
  learner <- LearnerSubspaceBox$new()$train(task, weights)
  expect_identical(
    resample_subspace(task, learner)$results, resample_subspace(task, LearnerSubspaceBox$new())$results
  )
})
