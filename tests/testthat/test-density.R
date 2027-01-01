plain_space <- function(p = 2) {
  ids <- letters[seq_len(p)]
  do.call(paradox::ps, stats::setNames(rep(list(paradox::p_dbl(0, 1)), p), ids))
}

# several past tasks with random configurations, the best ones lie on the diagonal
diagonal_runs <- function(p = 2, n = 60, n_tasks = 3, noise = 0.05) {
  withr::with_seed(1, {
    along <- runif(n * n_tasks)
    data <- as.data.frame(matrix(along + rnorm(n * n_tasks * p, sd = noise), ncol = p))
    data[] <- lapply(data, function(x) pmin(pmax(x, 0), 1))
    names(data) <- letters[seq_len(p)]
    data$task <- rep(paste0("t", seq_len(n_tasks)), each = n)
    data$score <- -abs(along - 0.6) + rnorm(nrow(data), sd = 0.02)
    data
  })
}

as_task <- function(data, param_set = plain_space(), direction = "maximize", ...) {
  as_task_subspace(data, "score", direction, param_set, task_col = "task", ...)
}

kernel_of <- function(learner, level = 1) learner_model(learner)$kernels[[level]]
region_of <- function(learner, level = 1) learner_model(learner)$regions[[level]]
all_learners <- list(LearnerSubspaceBox, LearnerSubspaceEllipsoid, LearnerSubspaceParallelotope)

# the formula written out, one point and one centre at a time
slow_density <- function(kernel, z) {
  apply(z, 1, function(at) {
    sum(vapply(seq_along(kernel$weight), function(i) {
      from <- kernel$centre[i, ]
      h <- kernel$width
      kernel$weight[i] * prod(stats::dnorm(at, from, h) /
        (stats::pnorm(1, from, h) - stats::pnorm(-1, from, h)))
    }, numeric(1)))
  })
}

# midpoints of n^2 squares in the cube [-1, 1]^2
midpoints <- function(n) {
  x <- (seq_len(n) - 0.5) / n * 2 - 1
  unname(as.matrix(expand.grid(x, x)))
}

# three centres, one of them close to a corner
small_kernel <- function(region) {
  z <- rbind(c(-0.5, -0.4), c(0.1, 0.2), c(0.6, 0.55))
  fit_kernel(region, canonical_to_unit(region, z), c(1, 2, 4))
}

test_regions <- function() {
  region <- function(shape, A, centre) new_region(shape, A, -drop(A %*% centre), c("a", "b"))
  tilted <- rbind(c(4, -2.5), c(-1, 3))
  round <- rbind(c(5, -2), c(-2, 4))
  list(
    box = region("box", diag(c(3, 5)), c(0.5, 0.4)),
    parallelotope = region("parallelotope", tilted, c(0.5, 0.5)),
    ellipsoid = region("ellipsoid", round, c(0.5, 0.5)),
    # these reach beyond the bounds
    parallelotope_out = region("parallelotope", tilted, c(0.7, 0.4)),
    ellipsoid_out = region("ellipsoid", round, c(0.75, 0.6))
  )
}

test_that("the density is the one of the formula and integrates to 1", {
  region <- test_regions()$box
  kernel <- small_kernel(region)
  # by hand: normalised weights 1/7, 2/7, 4/7, so n_eff = 49 / 21
  w <- c(1, 2, 4) / 7
  x <- c(-0.5, 0.1, 0.6)
  expect_equal(kernel$weight, w)
  sd <- sqrt(sum(w * x^2) - sum(w * x)^2)
  expect_equal(kernel$width[1], sd * (49 / 21)^(-1 / 6))
  z <- midpoints(200)
  density <- region_density(kernel, z)
  some <- seq(1, 40000, by = 997)
  expect_equal(density[some], slow_density(kernel, z[some, ]))
  expect_equal(mean(density) * 4, 1, tolerance = 1e-4)
  # with 5000 centres, the points are handled in blocks of 200
  many <- fit_kernel(region, withr::with_seed(1, matrix(runif(10000, 0.35, 0.5), ncol = 2)), rep(1, 5000))
  z <- z[seq(1, 40000, by = 80), ]
  some <- c(1, 200, 201, 333, 500)
  expect_equal(region_density(many, z)[some], slow_density(many, z[some, ]))
  # one dimension and a narrow kernel at the edge
  one <- list(centre = matrix(c(-1, 0.999)), weight = c(0.3, 0.7), width = 0.01)
  z <- matrix((seq_len(20000) - 0.5) / 1e4 - 1)
  expect_equal(mean(region_density(one, z)) * 2, 1, tolerance = 1e-4)
})

test_that("draws follow half the density and half the uniform distribution", {
  skip_on_cran()
  grid <- midpoints(250)
  # 6 x 6 cells of the cube
  cell <- function(z) {
    k <- pmin(floor((z + 1) * 3), 5)
    factor(k[, 1] * 6 + k[, 2], levels = 0:35)
  }
  for (region in test_regions()) {
    kernel <- small_kernel(region)
    u <- canonical_to_unit(region, grid)
    inside <- rowSums(u < 0 | u > 1) == 0
    if (region$shape == "ellipsoid") inside <- inside & rowSums(grid^2) <= 1
    # checked against the formula above
    f <- region_density(kernel, grid) * inside
    probability <- list(
      kernel = f / sum(f),
      mixture = 0.5 * f / sum(f) + 0.5 * inside / sum(inside)
    )
    draws <- withr::with_seed(2, list(
      kernel = kernel_sample(region, kernel, 20000),
      mixture = mixture_sample(region, kernel, 20000)
    ))
    for (part in names(draws)) {
      u <- draws[[part]]
      expect_identical(dimnames(u), list(NULL, region$ids))
      expect_true(all(u >= 0 & u <= 1))
      expect_true(all(region_contains(region, u, tolerance = 1e-9)))
      expected <- tapply(probability[[part]], cell(grid), sum)
      observed <- table(cell(unit_to_canonical(region, u)))
      # very rare cells together
      rare <- expected * 20000 < 5
      expected <- c(expected[!rare], sum(expected[rare]))
      observed <- c(observed[!rare], sum(observed[rare]))
      keep <- expected * 20000 >= 5
      expect_lt(sum(observed[!keep]), 20)
      test <- suppressWarnings(stats::chisq.test(observed[keep], p = expected[keep], rescale.p = TRUE))
      expect_gt(test$p.value, 0.001)
    }
  }
})

test_that("normal distributions are cut off correctly, also far in the tails", {
  for (centre in c(-1, -0.999, 0, 0.3, 1)) {
    for (width in c(0.005, 0.3, 3)) {
      z <- withr::with_seed(3, drop(draw_truncated(matrix(rep(centre, 5000)), width)))
      expect_true(all(z >= -1 & z <= 1))
      limits <- stats::pnorm(c(-1, 1), centre, width)
      cdf <- function(x) (stats::pnorm(x, centre, width) - limits[1]) / diff(limits)
      expect_gt(stats::ks.test(z, cdf)$p.value, 0.001)
    }
  }
})

test_that("half of the draws are even", {
  # one configuration at the centre of a large box: the kernel is narrow
  region <- region_box(c(a = 0, b = 0), c(1, 1))
  kernel <- fit_kernel(region, rbind(c(0.5, 0.5)), 1)
  expect_equal(kernel$width, c(0.02, 0.02))
  u <- withr::with_seed(4, mixture_sample(region, kernel, 10000))
  near <- rowSums(abs(u - 0.5) < 0.05) == 2
  expect_equal(mean(near), 0.5 + 0.5 * 0.01, tolerance = 0.04)
})

test_that("the best runs of each task weigh most, with ties and when minimising", {
  data <- data.frame(
    a = c(0.1, 0.2, 0.3, 0.4, 0.9), b = 0.5, task = c("s", "s", "s", "s", "t"),
    score = c(0.5, 0.3, 0.2, 0.3, 70)
  )
  learner <- LearnerSubspaceBox$new(top_frac = 1, max_outlier_frac = 0, density = "top_runs")
  # every task has half of the weight; ranks 4, 2.5, 1, 2.5 of 4 and 1 of 1
  by_rank <- function(rank) {
    weight <- log(4.5) - log(rank)
    c(weight / sum(weight), 1) / 2
  }
  expected <- by_rank(c(4, 2.5, 1, 2.5))
  kernel <- kernel_of(learner$train(as_task(data, direction = "minimize")))
  # sorted by a, like the data
  expect_equal(kernel$weight, expected / sum(expected))
  # minimising 1 - y equals maximising y, although ties then differ in the last bits
  flipped <- data
  flipped$score <- 1 - data$score
  expect_equal(kernel_of(learner$train(as_task(flipped))), kernel)
  # other ranks if the largest value is best: 1, 2.5, 4, 2.5
  other <- kernel_of(learner$train(as_task(data)))
  expected <- by_rank(c(1, 2.5, 4, 2.5))
  expect_equal(other$weight, expected / sum(expected))
  expect_identical(tied_rank(c(0.3, 0.1 + 0.2, 0.1)), c(2.5, 2.5, 1))
  expect_identical(tied_rank(c(0, 0)), c(1.5, 1.5))
})

test_that("configurations outside the region are no centres, but count for the ranks", {
  data <- data.frame(a = c(0.95, seq(0.3, 0.38, 0.01)), b = 0.5, task = "s", score = 10:1)
  learner <- LearnerSubspaceBox$new(top_frac = 1, max_outlier_frac = 0.1, density = "top_runs")
  learner$train(as_task(data))
  expect_identical(learner$outliers$a, 0.95)
  kernel <- kernel_of(learner)
  expected <- log(10.5) - log(2:10)
  expect_equal(kernel$weight, expected / sum(expected))
})

test_that("row order does not matter and a seed gives the same draws", {
  data <- diagonal_runs()
  shuffled <- data[withr::with_seed(5, sample(nrow(data))), ]
  for (class in all_learners) {
    learner <- class$new(density = "top_runs")
    one <- learner$train(as_task(data))
    kernel <- kernel_of(one)
    first <- withr::with_seed(6, one$as_design(50))$data
    expect_identical(withr::with_seed(6, one$as_sampler()$sample(50)$data), first)
    other <- class$new(density = "top_runs")$train(as_task(shuffled))
    expect_equal(kernel_of(other), kernel, tolerance = 1e-6)
    expect_equal(withr::with_seed(6, other$as_design(50))$data, first, tolerance = 1e-6)
  }
})

test_that("units do not matter", {
  data <- diagonal_runs()
  scaled <- data
  scaled$a <- 1000 * data$a
  learner <- LearnerSubspaceEllipsoid$new(density = "top_runs")
  one <- withr::with_seed(1, learner$train(as_task(data))$as_design(20))$data
  space <- paradox::ps(a = paradox::p_dbl(0, 1000), b = paradox::p_dbl(0, 1))
  two <- withr::with_seed(1, learner$train(as_task(scaled, space))$as_design(20))$data
  expect_equal(two$a, 1000 * one$a)
  expect_equal(two$b, one$b)
})

test_that("even draws are the default and have not changed", {
  skip_on_cran()
  task <- as_task(diagonal_runs())
  for (class in all_learners) {
    learner <- class$new()$train(task)
    expect_identical(learner$param_set$values$density, "uniform")
    expect_identical(names(formals(class$public_methods$initialize))[1:4],
      c("top_frac", "max_outlier_frac", "min_width", "density"))
    # nothing is stored
    expect_null(learner_model(learner)$kernels)
    reference <- withr::with_seed(7, region_sample(region_of(learner), 30))
    expect_equal(as.matrix(withr::with_seed(7, learner$as_design(30))$data), reference)
    expect_no_message(learner$as_search_space())
    expect_no_message(learner$as_param_set())
    # the setting changes the draws, not the region
    other <- class$new(density = "top_runs")$train(task)
    expect_identical(region_of(other), region_of(learner))
    expect_identical(other$volume, learner$volume)
  }
})

test_that("wrong values give a clear error", {
  for (class in all_learners) {
    for (value in list("beta", NA_character_, 1, NULL, c("uniform", "top_runs"))) {
      expect_error(class$new(density = value), "`density` must be \"uniform\".*\"top_runs\"")
    }
  }
  learner <- LearnerSubspaceBox$new()
  expect_error(learner$param_set$values$density <- "beta", "density")
  expect_error(tune_subspace(svm_task(), learner, density = "beta"), "`density` must be")
})

test_that("search spaces say that the density has no effect", {
  learner <- LearnerSubspaceEllipsoid$new(density = "top_runs")$train(as_task(diagonal_runs()))
  expect_message(space <- learner$as_search_space(), "only affects `\\$as_sampler\\(\\)`")
  expect_identical(space$ids(), c("z1", "z2"))
  expect_message(learner$as_param_set(), "only affects")
  expect_no_message(learner$as_design(3))
  expect_no_message(learner$bounds)
})

test_that("a learner without the setting draws evenly", {
  skip_on_cran()
  data <- diagonal_runs()
  learner <- LearnerSubspaceBox$new()$train(as_task(data))
  private <- learner$.__enclos_env__$private
  private$.param_set$values$density <- NULL
  private$.param_set <- private$.param_set$subset(c("top_frac", "max_outlier_frac", "min_width"))
  private$.model$settings$density <- NULL
  file <- withr::local_tempfile()
  saveRDS(learner, file)
  old <- readRDS(file)
  expect_identical(nrow(old$as_design(5)$data), 5L)
  expect_no_message(old$as_search_space())
  expect_output(print(old), "Settings: top_frac = 0.1, max_outlier_frac = 0.1, min_width = 0.01\n")
  res <- resample_subspace(as_task(data), old)
  expect_equal(res$results, resample_subspace(as_task(data), LearnerSubspaceBox$new())$results)
  expect_identical(tune_subspace(as_task(data), old)$results$density, "uniform")
  expect_null(learner_model(old$train(as_task(data)))$kernels)
})

test_that("special data work: one configuration, constant column, one parameter", {
  one <- data.frame(a = 0.3, b = 1, task = "s", score = 1)
  constant <- diagonal_runs()
  constant$b <- 0
  for (class in all_learners) {
    learner <- class$new(density = "top_runs")
    for (data in list(one, constant)) {
      learner$train(as_task(data))
      design <- withr::with_seed(8, learner$as_design(200))$data
      expect_true(all(learner$predict(design)$inside))
      expect_true(all(abs(design$b - data$b[1]) <= 0.0100001))
    }
    learner$train(as_task(constant[c("a", "task", "score")], plain_space(1)))
    design <- withr::with_seed(8, learner$as_design(200))$data
    expect_true(all(learner$predict(design)$inside))
  }
})

test_that("integers are decoded and levels of `by` have their own density", {
  learner <- LearnerSubspaceBox$new(density = "top_runs")$train(benchmark_task())
  model <- learner_model(learner)
  expect_named(model$kernels, model$levels)
  design <- withr::with_seed(9, learner$as_design(3000))$data
  expect_named(design, c("optimizer", "learning_rate", "max_depth"))
  expect_type(design$max_depth, "integer")
  values <- data.table::copy(design)
  values$learning_rate <- exp(values$learning_rate)
  expect_true(all(learner$predict(values)$inside))
  share <- table(design$optimizer) / 3000
  expect_equal(as.numeric(share), rep(1 / 3, 3), tolerance = 0.1)
  # the mean of each level lies between that of even draws and that of the kernel
  spec <- model$spec
  for (level in model$levels) {
    region <- model$regions[[level]]
    kernel <- model$kernels[[level]]
    z <- midpoints(200)
    expected <- 0.5 * colSums(z * region_density(kernel, z)) / 40000 * 4
    drawn <- withr::with_seed(10, learner$as_sampler(level)$sample(4000)$data)
    drawn <- to_unit(data.frame(learning_rate = exp(drawn$learning_rate), max_depth = drawn$max_depth), spec)
    expect_lt(max(abs(colMeans(unit_to_canonical(region, drawn)) - expected)), 0.04)
  }
})

test_that("sampling stays fast in a thin diagonal region and never hangs", {
  skip_on_cran()
  data <- diagonal_runs(p = 5, n = 70, noise = 0.005)
  for (class in all_learners[2:3]) {
    learner <- class$new(density = "top_runs")$train(as_task(data, plain_space(5)))
    expect_lt(learner$volume, 1e-3)
    time <- system.time(design <- withr::with_seed(11, learner$as_design(2000))$data)[["elapsed"]]
    expect_lt(time, 3)
    expect_true(all(learner$predict(design)$inside))
  }
  # wide kernels around a corner of a region of which hardly anything is in the bounds
  p <- 5
  region <- region_box(stats::setNames(rep(-5, p), letters[1:p]), rep(0.001, p))
  centres <- matrix(c(0, 0.001), 2, p)
  kernel <- fit_kernel(region, centres, c(1, 1))
  kernel$width[] <- 1
  u <- withr::with_seed(12, kernel_sample(region, kernel, 500))
  expect_identical(dim(u), c(500L, 5L))
  expect_true(all(u >= 0 & u <= 1))
  expect_true(all(region_contains(region, u)))
})

test_that("the weighted expected best matches a hand calculation and a simulation", {
  # two draws from 1 (80%) and 2 (20%): the best is 1 with probability 0.64
  expect_equal(expected_best(c(2, 1), 1:2, c(0.2, 0.8)), c(1.2, 1.36))
  y <- c(0.1, 0.5, 0.2, 0.9, 0.4)
  w <- c(5, 1, 2, 0.5, 1.5)
  draws <- withr::with_seed(1, matrix(sample(y, 9e4, replace = TRUE, prob = w), ncol = 3))
  expect_equal(expected_best(y, 3, w), mean(pmax(draws[, 1], draws[, 2], draws[, 3])),
    tolerance = 0.01)
  expect_equal(expected_best(y, 1:9, rep(0.2, 5)), expected_best(y, 1:9))
})

test_that("held-out runs are weighted by the density", {
  data <- diagonal_runs()
  task <- as_task(data)
  learner <- LearnerSubspaceBox$new(density = "top_runs")
  rows <- resample_subspace(task, learner, n_evals = c(1, 5))$results
  even <- resample_subspace(task, LearnerSubspaceBox$new(), n_evals = c(1, 5))$results
  same <- c("regret_full", "coverage", "volume", "n_inside")
  expect_identical(rows[, same, with = FALSE], even[, same, with = FALSE])

  held <- data[data$task == "t2", ]
  learner$train(as_task(data[data$task != "t2", ]))
  held <- held[learner$predict(held)$inside, ]
  region <- region_of(learner)
  f <- slow_density(kernel_of(learner), sweep(as.matrix(held[c("a", "b")]) %*% region$A, 2, region$b, "+"))
  w <- 0.5 / nrow(held) + 0.5 * f / sum(f)
  all <- data$score[data$task == "t2"]
  expect_equal(rows$regret[rows$task == "t2"][1],
    (max(all) - sum(w * held$score)) / (max(all) - stats::median(all)))
  # far from every centre the density is 0 and all runs count the same
  far <- list(centre = matrix(-1, 1, 2), weight = 1, width = c(1e-3, 1e-3))
  expect_identical(draw_weight(region_box(c(a = 0, b = 0), c(1, 1)), far, matrix(0.9, 4, 2)), rep(0.25, 4))
})

test_that("tune_subspace compares both values on the same regions", {
  skip_on_cran()
  task <- as_task(diagonal_runs(n = 30, n_tasks = 3))
  learner <- LearnerSubspaceBox$new()
  tuned <- tune_subspace(task, learner, top_frac = c(0.1, 0.3), density = c("uniform", "top_runs"))
  results <- tuned$results
  expect_identical(nrow(results), 4L)
  for (i in 1:4) {
    own <- LearnerSubspaceBox$new(results$top_frac[i], density = results$density[i])
    expect_equal(results$mean_regret[i], summary(resample_subspace(task, own))$mean_regret)
  }
  expect_identical(tuned$learner$param_set$values$density, tuned$best$density)
  expect_output(print(tuned), "density = \".*density +mean_regret +volume")
  expect_identical(learner$param_set$values$density, "uniform")
  # without the argument, the learner keeps its value
  own <- tune_subspace(task, LearnerSubspaceBox$new(density = "top_runs"))
  expect_identical(own$best$density, "top_runs")
  expect_equal(own$best$mean_regret, results$mean_regret[results$top_frac == 0.1 & results$density == "top_runs"])
  expect_false(any(grepl("density", utils::capture.output(print(tune_subspace(task, learner))))))
})

test_that("the draws work with mlr3 tuners as documented", {
  # test-as_search_space.R runs the same tuners on CRAN
  skip_on_cran()
  skip_if_not_installed("mlr3tuning")
  skip_if_not_installed("mlr3hyperband")
  skip_if_not_installed("rpart")
  space <- paradox::ps(
    cp = paradox::p_dbl(1e-4, 0.1, logscale = TRUE), minsplit = paradox::p_int(2, 60, logscale = TRUE)
  )
  runs <- withr::with_seed(1, data.frame(
    cp = 10^runif(40, -4, -1), minsplit = sample(2:60, 40), task = "s"
  ))
  runs$score <- -abs(log10(runs$cp) + 2)
  learner <- LearnerSubspaceEllipsoid$new(top_frac = 0.3, density = "top_runs")
  learner$train(as_task(runs, space))
  instance <- function(search_space, terminator) {
    mlr3tuning::ti(
      task = mlr3::tsk("sonar"), learner = mlr3::lrn("classif.rpart"),
      resampling = mlr3::rsmp("holdout"), measures = mlr3::msr("classif.ce"),
      search_space = search_space, terminator = terminator
    )
  }
  run <- function(code) invisible(utils::capture.output(withr::with_seed(1, code)))

  design <- learner$as_design(6)$data
  one <- instance(space, bbotk::trm("none"))
  run(mlr3tuning::tnr("design_points", design = design, batch_size = 6)$optimize(one))
  expect_equal(one$archive$data[, names(design), with = FALSE], design)

  budget <- paradox::ps(xval = paradox::p_int(1, 4, tags = "budget"))
  two <- instance(c(space, budget), bbotk::trm("none"))
  run(mlr3tuning::tnr("hyperband", eta = 2, sampler = learner$as_sampler())$optimize(two))
  expect_setequal(two$archive$data$xval, c(1, 2, 4))

  # first configurations, then another tuner goes on
  three <- instance(space, bbotk::trm("evals", n_evals = 8))
  run(three$eval_batch(design))
  run(mlr3tuning::tnr("random_search", batch_size = 2)$optimize(three))
  expect_identical(three$archive$n_evals, 8L)
  expect_equal(three$archive$data[1:6, names(design), with = FALSE], design)
})

test_that("each level of `by` uses its own density in all outputs", {
  # the good area is at the lower end for `low` and at the upper end for `high`, and
  # both regions are the whole search space
  n <- 60
  data <- withr::with_seed(21, data.frame(a = runif(6 * n), b = runif(6 * n)))
  data$task <- rep(c("t1", "t2", "t3"), each = 2 * n)
  data$kind <- rep(c("high", "low"), 3 * n)
  data$score <- ifelse(data$kind == "low", -data$a, data$a)
  learner <- LearnerSubspaceBox$new(top_frac = 1, max_outlier_frac = 0, density = "top_runs")
  learner$train(as_task(data, by = "kind"))
  drawn <- withr::with_seed(22, learner$as_design(4000))$data
  means <- tapply(drawn$a, drawn$kind, mean)
  expect_gt(means[["high"]], 0.55)
  expect_lt(means[["low"]], 0.45)
  # in both levels, the density prefers the good runs of the held-out task
  one <- resample_subspace(as_task(data, by = "kind"), learner, n_evals = 1)$results
  expect_true(all(one$gain > 0.02))
})

test_that("changing the density after training is pointed out", {
  learner <- LearnerSubspaceBox$new()$train(as_task(diagonal_runs()))
  expect_no_message(learner$as_design(2))
  learner$param_set$values$density <- "top_runs"
  expect_message(learner$as_design(2), "Train again")
  expect_message(learner$as_sampler(), "still drawn with \"uniform\"")
  expect_no_message(learner$train(as_task(diagonal_runs()))$as_design(2))
})
