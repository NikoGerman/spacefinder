skip_if_not_installed("bbotk")
skip_if_not_installed("withr")

# hides the log of 'bbotk' and 'mlr3'
quiet <- function(expr) {
  invisible(utils::capture.output(expr))
}

space <- function() {
  paradox::ps(
    cost = paradox::p_dbl(1e-3, 1e3, logscale = TRUE),
    k = paradox::p_int(1, 500, logscale = TRUE),
    n = paradox::p_int(1, 9)
  )
}

# an instance that records what the objective received
run <- function(search_space = space(), seed = 1, n = 12, fun = NULL, codomain = NULL) {
  seen <- new.env()
  seen$xs <- list()
  seen$y <- numeric()
  if (is.null(fun)) fun <- function(xs) list(y = log(xs$cost)^2 + xs$n)
  if (is.null(codomain)) codomain <- paradox::ps(y = paradox::p_dbl(tags = "minimize"))
  objective <- bbotk::ObjectiveRFun$new(
    function(xs) {
      y <- fun(xs)
      seen$xs[[length(seen$xs) + 1]] <- xs
      seen$y <- c(seen$y, y[[1]])
      y
    },
    domain = paradox::ps_replicate(paradox::ps(x = paradox::p_uty()), 1),
    codomain = codomain, check_values = FALSE
  )
  objective$domain <- if (search_space$has_extra_trafo) {
    paradox::ps(
      cost = paradox::p_dbl(), k = paradox::p_int(), n = paradox::p_int(),
      epochs = paradox::p_int(), opt = paradox::p_uty()
    )
  } else {
    search_space$clone(deep = TRUE)
  }
  instance <- bbotk::oi(objective, search_space = search_space,
    terminator = bbotk::trm("evals", n_evals = n), check_values = FALSE)
  quiet(withr::with_seed(seed, bbotk::opt("random_search", batch_size = n)$optimize(instance)))
  list(instance = instance, seen = seen)
}

seen_table <- function(r, ids = c("cost", "k", "n")) {
  data.table::rbindlist(lapply(r$seen$xs, function(xs) data.table::as.data.table(xs[ids])))
}

test_that("values are the evaluated ones, also for log-scale parameters", {
  r <- run()
  task <- as_task_subspace(r$instance)
  expect_equal(as.data.frame(task$data[, c("cost", "k", "n")]), as.data.frame(seen_table(r)))
  expect_equal(task$data$y, r$seen$y)
  expect_identical(task$direction, "minimize")
  expect_identical(task$target, "y")
  expect_null(task$task_col)
  expect_identical(task$data, as_task_subspace(r$instance$archive)$data)
  expect_false(any(vapply(task$data, is.list, logical(1))))

  # without stored x_domain the search space's transformation gives the same
  archive <- r$instance$archive$clone(deep = TRUE)
  archive$data <- data.table::copy(archive$data)
  archive$data[, x_domain := NULL]
  expect_equal(as_task_subspace(archive)$data, task$data)
})

test_that("a named list gives tasks and the same region as a table built by hand", {
  a <- run(seed = 1)
  b <- run(seed = 2)
  task <- as_task_subspace(list(b = b$instance, a = a$instance$archive))
  hand <- rbind(
    cbind(seen_table(b), y = b$seen$y, task = "b"),
    cbind(seen_table(a), y = a$seen$y, task = "a")
  )
  manual <- as_task_subspace(hand, target = "y", direction = "minimize", param_set = space(),
    task_col = "task")
  expect_identical(task$task_names, c("a", "b"))
  learn <- function(t) LearnerSubspaceBox$new(top_frac = 0.3)$train(t)$bounds
  expect_equal(learn(task), learn(manual))

  expect_error(as_task_subspace(list(a$instance, b$instance)), "its own name")
  expect_error(as_task_subspace(list(a = a$instance, a = b$instance)), "its own name")
  expect_error(as_task_subspace(list(a = hand)), "must be an archive")
  expect_error(as_task_subspace(list()), "empty list")
  expect_error(as_task_subspace(a$instance, task_col = "n"), "Unused")
  expect_error(as_task_subspace(a$instance, direction = "maximize"), "to be minimized")
  expect_error(as_task_subspace(a$instance, target = "z"), "not a measure")
  expect_error(as_task_subspace(a$instance, by = "n"), "p_fct")

  other <- run(paradox::ps(
    cost = paradox::p_dbl(1e-2, 1e3, logscale = TRUE),
    k = paradox::p_int(1, 500, logscale = TRUE), n = paradox::p_int(1, 9)
  ))
  expect_error(as_task_subspace(list(a = a$instance, o = other$instance)), "different search spaces")
  expect_s3_class(
    as_task_subspace(list(a = a$instance, o = other$instance), param_set = space()), "TaskSubspace"
  )
  up <- run(codomain = paradox::ps(y = paradox::p_dbl(tags = "maximize")))
  expect_identical(as_task_subspace(up$instance, direction = "maximize")$direction, "maximize")
  expect_error(as_task_subspace(list(a = a$instance, u = up$instance)), "same target and direction")
})

test_that("several measures need `target`", {
  r <- run(
    fun = function(xs) list(y = xs$n, z = xs$cost),
    codomain = paradox::ps(
      y = paradox::p_dbl(tags = "minimize"), z = paradox::p_dbl(tags = "maximize")
    )
  )
  expect_error(as_task_subspace(r$instance), "'y', 'z'")
  task <- as_task_subspace(r$instance, target = "z")
  expect_identical(task$direction, "maximize")
  expect_equal(task$data$z, seen_table(r)$cost)
})

test_that("failed and empty runs", {
  r <- run(fun = function(xs) list(y = if (xs$n > 5) Inf else xs$n))
  bad <- sum(!is.finite(r$seen$y))
  expect_message(task <- as_task_subspace(r$instance), paste("Left out", bad))
  expect_equal(task$n_configs, 12 - bad)
  all_bad <- run(fun = function(xs) list(y = Inf))
  expect_error(suppressMessages(as_task_subspace(all_bad$instance)), "nothing to learn")
  archive <- r$instance$archive$clone(deep = TRUE)
  archive$clear()
  expect_error(as_task_subspace(archive), "no finished evaluations")
})

test_that("only the highest budget is used", {
  s <- c(space(), paradox::ps(epochs = paradox::p_int(1, 4, tags = "budget")))
  r <- run(s, n = 30)
  top <- vapply(r$seen$xs, function(xs) xs$epochs, numeric(1)) == 4
  expect_message(task <- as_task_subspace(r$instance), paste0("Using ", sum(top), " of 30.*epochs = 4"))
  expect_identical(task$param_names, c("cost", "k", "n"))
  expect_equal(task$data$cost, seen_table(r)$cost[top])
  expect_message(given <- as_task_subspace(r$instance, param_set = s), "Using")
  expect_identical(given$data, task$data)
  # also if `param_set` does not mark the budget
  plain <- c(space(), paradox::ps(epochs = paradox::p_int(1, 4)))
  expect_message(given <- as_task_subspace(r$instance, param_set = plain), "Using")
  expect_identical(given$param_names, c("cost", "k", "n"))
})

test_that("rows stay together with a budget, failed runs and `by`", {
  s <- c(space(), paradox::ps(
    epochs = paradox::p_int(1, 2, tags = "budget"), opt = paradox::p_fct(c("sgd", "adam"))
  ))
  r <- run(s, n = 40, fun = function(xs) list(y = if (xs$n > 6) Inf else xs$cost))
  task <- suppressMessages(as_task_subspace(r$instance, by = "opt"))
  used <- Filter(function(xs) xs$epochs == 2 && xs$n <= 6, r$seen$xs)
  expect_gt(length(used), 5)
  expect_identical(task$data$opt, vapply(used, function(xs) xs$opt, ""))
  expect_equal(task$data$cost, vapply(used, function(xs) xs$cost, numeric(1)))
  expect_equal(task$data$y, task$data$cost)
})

test_that("a dependent parameter is named in the error", {
  s <- c(space(), paradox::ps(
    opt = paradox::p_fct(c("sgd", "adam")),
    momentum = paradox::p_dbl(0, 1, depends = quote(opt == "sgd"))
  ))
  r <- run(s)
  expect_error(as_task_subspace(r$instance, by = "opt"), "dependencies")
  expect_error(as_task_subspace(r$instance, param_set = s$subset(c("cost", "momentum"),
    allow_dangling_dependencies = TRUE)), "'momentum' is not set in")
  expect_identical(as_task_subspace(r$instance, param_set = space())$n_configs, 12L)
})

test_that("the name 'task' is reserved for lists", {
  r <- run(c(space(), paradox::ps(task = paradox::p_dbl(0, 1))))
  expect_error(as_task_subspace(list(a = r$instance)), "Rename it")
  expect_true("task" %in% as_task_subspace(r$instance)$param_names)
})

test_that("`by` takes a factor or logical parameter", {
  s <- c(space(), paradox::ps(opt = paradox::p_fct(c("sgd", "adam"))))
  r <- run(s)
  expect_error(as_task_subspace(r$instance), "in `by`")
  task <- as_task_subspace(r$instance, by = "opt")
  expect_identical(task$by, "opt")
  expect_identical(task$data$opt, vapply(r$seen$xs, function(xs) xs$opt, ""))
  expect_identical(task$param_names, c("cost", "k", "n"))
})

test_that("tune, learn, tune again inside the region", {
  skip_on_cran()
  first <- run(n = 40)
  for (learner in list(
    LearnerSubspaceEllipsoid$new(top_frac = 0.3), LearnerSubspaceBox$new(top_frac = 0.3)
  )) {
    learner$train(as_task_subspace(first$instance))
    second <- run(learner$as_search_space(), seed = 3)
    if (inherits(learner, "LearnerSubspaceEllipsoid")) {
      expect_identical(second$instance$search_space$ids(), c("z1", "z2", "z3"))
    }
    expect_error(as_task_subspace(second$instance), "Pass `param_set`: the original")
    task <- as_task_subspace(list(one = first$instance, two = second$instance),
      param_set = space())
    expect_equal(task$data[task == "two", cost], seen_table(second)$cost)
    expect_equal(task$data[task == "two", k], seen_table(second)$k)
    expect_true(learner$train(task)$is_trained)
    expect_error(
      as_task_subspace(second$instance,
        param_set = paradox::ps(gamma = paradox::p_dbl(0, 1))),
      "'gamma'"
    )
  }
})

test_that("asynchronous archives use finished evaluations only", {
  # a real one needs a Redis server, so this has the fields that are read
  r <- run()
  real <- r$instance$archive$clone(deep = TRUE)
  # 'bbotk' does not store `x_domain` here
  real$data <- data.table::copy(real$data)[, x_domain := NULL]
  archive <- structure(
    list(
      finished_data = real$data[1:5], data = real$data, codomain = real$codomain,
      search_space = real$search_space
    ),
    class = c("ArchiveAsyncFrozen", "ArchiveAsync", "Archive", "R6")
  )
  expect_equal(as_task_subspace(archive)$data$cost, seen_table(r)$cost[1:5])
})

test_that("a learned space with a `by` column", {
  s <- c(space(), paradox::ps(opt = paradox::p_fct(c("sgd", "adam"))))
  first <- run(s, n = 40)
  learner <- LearnerSubspaceBox$new(top_frac = 0.3)
  learner$train(as_task_subspace(first$instance, by = "opt"))
  learned <- learner$as_search_space()
  objective <- bbotk::ObjectiveRFun$new(
    function(xs) list(y = xs$n), domain = paradox::ps(
      cost = paradox::p_dbl(), k = paradox::p_int(), n = paradox::p_int(), opt = paradox::p_uty()
    ),
    codomain = paradox::ps(y = paradox::p_dbl(tags = "minimize")), check_values = FALSE
  )
  second <- bbotk::oi(objective, search_space = learned,
    terminator = bbotk::trm("evals", n_evals = 6), check_values = FALSE)
  quiet(withr::with_seed(2, bbotk::opt("random_search", batch_size = 6)$optimize(second)))
  task <- as_task_subspace(second, param_set = s, by = "opt")
  evaluated <- second$archive$data$x_domain
  expect_identical(task$data$opt, vapply(evaluated, function(x) as.character(x$opt), ""))
  expect_equal(task$data$cost, vapply(evaluated, function(x) x$cost, numeric(1)))
})

test_that("mlr3tuning instances and AutoTuner", {
  skip_if_not_installed("mlr3tuning")
  skip_if_not_installed("rpart")
  s <- paradox::ps(
    cp = paradox::p_dbl(1e-4, 0.1, logscale = TRUE),
    minsplit = paradox::p_int(2, 64, logscale = TRUE)
  )
  at <- mlr3tuning::auto_tuner(
    tuner = mlr3tuning::tnr("random_search", batch_size = 4),
    learner = mlr3::lrn("classif.rpart"), resampling = mlr3::rsmp("holdout"),
    measure = mlr3::msr("classif.acc"), search_space = s, term_evals = 4,
    store_benchmark_result = TRUE
  )
  expect_error(as_task_subspace(at), "Train the AutoTuner")
  quiet(withr::with_seed(1, at$train(mlr3::tsk("sonar"))))
  task <- as_task_subspace(at)
  expect_identical(as_task_subspace(at$tuning_instance)$data, task$data)
  expect_identical(task$direction, "maximize")
  # the learners that were really fitted
  learners <- at$archive$benchmark_result$resample_results$resample_result
  used <- lapply(learners, function(rr) rr$learner$param_set$values)
  expect_equal(task$data$cp, vapply(used, function(v) v$cp, numeric(1)))
  expect_equal(task$data$minsplit, vapply(used, function(v) v$minsplit, numeric(1)))
  expect_identical(as_task_subspace(list(x = at))$task_names, "x")
})
