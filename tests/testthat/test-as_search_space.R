# every kind of parameter
mixed_space <- function() {
  paradox::ps(
    rate = paradox::p_dbl(1e-5, 1, logscale = TRUE),
    share = paradox::p_dbl(0.1, 0.9),
    depth = paradox::p_int(1, 20),
    trees = paradox::p_int(0, 500, logscale = TRUE)
  )
}

# Hand-made regions for all shapes. The last one reaches beyond the bounds.
hand_made <- function(ids = mixed_space()$ids()) {
  p <- length(ids)
  turn <- withr::with_seed(1, qr.Q(qr(matrix(rnorm(p^2), p))))
  P <- withr::with_seed(2, crossprod(matrix(rnorm(p^2), p))) + 3 * diag(p)
  region <- function(shape, A, centre) new_region(shape, A, -drop(A %*% centre), ids)
  list(
    box = region("box", diag(seq(3, 8, length.out = p), p), rep(0.55, p)),
    parallelotope = region("parallelotope", P %*% t(turn), rep(0.5, p)),
    ellipsoid = region("ellipsoid", P, rep(0.45, p)),
    beyond = region("parallelotope", P %*% t(turn), rep(c(0.9, 0.15), length.out = p))
  )
}

# a learner that was "trained" to have the given regions
learner_with <- function(regions, param_set = mixed_space(), by = NULL) {
  learner <- LearnerSubspaceBox$new()
  outliers <- data.table::data.table()
  if (!is.null(by)) outliers[[by]] <- names(regions)[0]
  learner$.__enclos_env__$private$.model <- list(
    param_set = param_set, spec = scaling_spec(param_set), by = by,
    levels = if (!is.null(by)) names(regions),
    settings = learner$param_set$values, regions = regions, outliers = outliers,
    version = package_version_loaded(),
    volume = rep(NA_real_, length(regions)), n_top = 1L
  )
  learner
}

random_z <- function(n, p) {
  z <- withr::with_seed(3, matrix(runif(n * p, -1, 1), n))
  colnames(z) <- paste0("z", seq_len(p))
  # corners, centre and an edge
  rbind(z, 1, -1, 0, c(1, rep(0, p - 1)))
}

# reference for the transformation: clip, then move back towards the centre
within_bounds <- function(region, z) {
  u <- pmin(pmax(cube_to_unit(region, unname(z)), 0), 1)
  norm <- pmax(1 - region_margin(region, u), 1)
  centre <- rep(region$centre, each = nrow(u))
  centre + (u - centre) / norm
}

rows_of <- function(x) lapply(seq_len(nrow(x)), function(i) as.list(x[i, ]))

region_of <- function(learner, level = 1) learner_model(learner)$regions[[level]]

quiet <- function(code) invisible(utils::capture.output(code))

test_that("tilted shapes map the cube to hyperparameters like the reference functions", {
  spec <- scaling_spec(mixed_space())
  z <- random_z(40, 4)
  for (region in hand_made()[-1]) {
    space <- learner_with(list(region))$as_search_space()
    expect_identical(space$ids(), colnames(z))
    expect_identical(unname(c(space$lower, space$upper)), rep(c(-1, 1), each = 4))
    values <- lapply(rows_of(z), space$trafo)
    u <- within_bounds(region, z)
    expect_equal(data.table::rbindlist(values), unit_to_original(u, spec), tolerance = 1e-12)
    # before decoding, every point is in the region
    expect_true(all(region_contains(region, u)))
    # types and bounds as in the original space, checked by paradox
    expect_named(values[[1]], spec$ids)
    expect_type(values[[1]]$depth, "integer")
    expect_type(values[[1]]$trees, "integer")
    for (id in spec$ids) {
      value <- vapply(values, function(x) as.double(x[[id]]), numeric(1))
      expect_true(all(value >= spec$original_lower[[id]] & value <= spec$original_upper[[id]]))
    }
  }
})

test_that("the search space of a box is plain and has its bounds", {
  region <- hand_made()$box
  learner <- learner_with(list(region))
  space <- learner$as_search_space()
  expect_false(space$has_extra_trafo)
  expect_identical(space$ids(), mixed_space()$ids())
  expect_identical(space$class, mixed_space()$class)
  expect_identical(space$is_logscale, mixed_space()$is_logscale)
  expect_equal(space, learner$as_param_set())
  # 0.55 -+ 1/3 of the range from 1e-5 to 1 on the log scale
  expect_equal(unname(exp(space$lower[["rate"]])), 10^(-5 + 5 * (0.55 - 1 / 3)))
  expect_equal(space$upper[["share"]], 0.1 + 0.8 * (0.55 + 1 / diag(region$A)[2]))
})

test_that("the corners of a learned box belong to it, also for integers", {
  learner <- LearnerSubspaceBox$new()$train(benchmark_task(by = NULL))
  space <- learner$as_search_space()
  corners <- data.table::rbindlist(paradox::generate_design_grid(space, 2)$transpose())
  expect_identical(nrow(corners), 4L)
  expect_true(all(learner$predict(corners)$inside))
})

test_that("plain bounds agree with $bounds and never leave the original ones", {
  original <- mixed_space()
  for (region in hand_made()) {
    learner <- learner_with(list(region))
    space <- learner$as_param_set()
    ends <- lapply(list(space$lower, space$upper), function(x) unname(unlist(space$trafo(as.list(x)))))
    expect_equal(ends[[1]], learner$bounds$lower)
    expect_equal(ends[[2]], learner$bounds$upper)
  }
  # the whole space, with bounds for which exp(log(x)) differs from x
  withr::with_seed(4, for (i in 1:12) {
    range <- sort(10^runif(2, -8, 8))
    full <- paradox::ps(
      x = paradox::p_dbl(range[1], range[2], logscale = TRUE),
      k = paradox::p_int(0, 7, logscale = TRUE)
    )
    whole <- region_box(c(x = -0.1, k = 0), c(1.1, 1 - 1e-9))
    space <- learner_with(list(whole), full)$as_param_set()
    expect_gte(exp(space$lower[["x"]]), exp(full$lower[["x"]]))
    expect_lte(exp(space$upper[["x"]]), exp(full$upper[["x"]]))
    expect_equal(space$lower, full$lower)
    expect_equal(space$upper, full$upper)
  })
})

test_that("an integer box with a single value works", {
  # the cell of 5 is [0.4, 0.5]
  region <- region_box(c(k = 0.401), 0.499)
  learner <- learner_with(list(region), paradox::ps(k = paradox::p_int(1, 10)))
  space <- learner$as_search_space()
  expect_equal(unname(c(space$lower, space$upper)), c(5, 5))
  expect_identical(unique(paradox::generate_design_random(space, 5)$data$k), 5L)
})

test_that("the sampler is uniform in the region and on the internal scale", {
  skip_on_cran()
  for (region in hand_made(c("a", "k"))) {
    param_set <- paradox::ps(
      a = paradox::p_dbl(1e-3, 1, logscale = TRUE), k = paradox::p_int(1, 1e6)
    )
    learner <- learner_with(list(region), param_set)
    sampler <- learner$as_sampler()
    expect_s3_class(sampler, "Sampler")
    expect_equal(sampler$param_set, param_set)
    design <- withr::with_seed(5, sampler$sample(2000))
    expect_s3_class(design, "Design")
    values <- data.table::copy(design$data)
    values$a <- exp(values$a)
    # paradox accepts the values and transforms them in the same way, but slowly
    few <- paradox::Design$new(param_set, design$data[1:20, ], remove_dupl = FALSE)
    expect_true(param_set$check_dt(few$data))
    expect_equal(data.table::rbindlist(few$transpose()), values[1:20, ])
    expect_true(all(learner$predict(values)$inside))
    expect_type(values$k, "integer")
    # margin^2 is uniform in a two-dimensional region, if nothing is cut off
    if (region_volume(region) == region_volume(region, clip = FALSE)) {
      size <- (1 - learner$predict(values)$margin)^2
      expect_gt(suppressWarnings(stats::ks.test(size, "punif"))$p.value, 0.001)
    }
  }
})

test_that("a design is a paradox Design, as the sampler returns it", {
  learner <- learner_with(list(hand_made()$ellipsoid))
  design <- withr::with_seed(6, learner$as_design(7))
  expect_s3_class(design, "Design")
  expect_identical(dim(design$data), c(7L, 4L))
  expect_true(mixed_space()$check_dt(design$data))
  expect_identical(design$data, withr::with_seed(6, learner$as_sampler()$sample(7)$data))
  expect_error(learner$predict(design), "data.table::rbindlist(design$transpose())", fixed = TRUE)
  expect_error(predict(learner, design), "transpose")
  expect_error(learner$as_design(0), "'n'")
})

test_that("every row of a transposed design is inside the region", {
  # With integers, a tilted shape can lose a point by decoding (see "Integers" in
  # ?LearnerSubspace), so its spaces here have none
  spaces <- list(
    box = space(),
    tilted = paradox::ps(
      learning_rate = paradox::p_dbl(1e-5, 1, logscale = TRUE),
      max_depth = paradox::p_dbl(1, 20, logscale = TRUE)
    )
  )
  classes <- list(LearnerSubspaceBox, LearnerSubspaceEllipsoid, LearnerSubspaceParallelotope)
  for (Learner in classes) {
    for (by in list("optimizer", NULL)) {
      shape_space <- spaces[[if (identical(Learner, LearnerSubspaceBox)) "box" else "tilted"]]
      task <- as_task_subspace(benchmark_data, target = "auc", direction = "maximize",
        param_set = shape_space, task_col = "task", by = by)
      for (density in c("uniform", "top_runs")) {
        learner <- Learner$new(density = density)$train(task)
        design <- withr::with_seed(12, learner$as_design(200))
        values <- data.table::rbindlist(design$transpose())
        expect_identical(nrow(values), 200L)
        expect_true(all(learner$predict(values)$inside))
        expect_true(all(values$learning_rate <= 1))
      }
    }
  }
  # a box with log-scale integers
  param_set <- paradox::ps(
    learning_rate = paradox::p_dbl(1e-5, 1, logscale = TRUE),
    max_depth = paradox::p_int(1, 20, logscale = TRUE)
  )
  task <- as_task_subspace(benchmark_data, target = "auc", direction = "maximize",
    param_set = param_set, by = "optimizer")
  learner <- LearnerSubspaceBox$new()$train(task)
  values <- data.table::rbindlist(withr::with_seed(13, learner$as_design(200))$transpose())
  expect_type(values$max_depth, "integer")
  expect_true(all(learner$predict(values)$inside))
})

test_that("with `by`, the level chooses the region", {
  for (Learner in list(LearnerSubspaceBox, LearnerSubspaceEllipsoid)) {
    learner <- Learner$new()$train(benchmark_task())
    space <- learner$as_search_space()
    expect_identical(space$ids(), c("optimizer", "z1", "z2"))
    expect_identical(space$levels$optimizer, c("Adam", "RMSprop", "SGD"))
    grid <- paradox::generate_design_grid(space, 3)
    values <- data.table::rbindlist(grid$transpose())
    expect_named(values, c("optimizer", "learning_rate", "max_depth"))
    expect_identical(values$optimizer, grid$data$optimizer)
    for (level in space$levels$optimizer) {
      z <- as.matrix(grid$data[grid$data$optimizer == level, c("z1", "z2")])
      expect_equal(
        values[values$optimizer == level, c("learning_rate", "max_depth")],
        unit_to_original(within_bounds(region_of(learner, level), z), scaling_spec(space()))
      )
      # the space for one level does not contain the column
      alone <- learner$as_search_space(level)
      expect_false("optimizer" %in% alone$ids())
      expect_identical(alone$has_extra_trafo, region_of(learner)$shape != "box")
      rows <- which(learner$bounds$level == level)
      bounds <- learner$bounds[rows, ]
      expect_equal(learner$as_param_set(level)$upper[["max_depth"]], bounds$upper[2])
      expect_named(learner$as_design(2, level)$data, c("learning_rate", "max_depth"))
    }
    drawn <- withr::with_seed(7, learner$as_sampler()$sample(120))
    expect_true(all(table(drawn$data$optimizer) > 20))
    # decoding integers can move a point just outside a tilted shape
    inside <- learner$predict(data.table::rbindlist(drawn$transpose()))$inside
    expect_gte(mean(inside), if (region_of(learner)$shape == "box") 1 else 0.9)
  }
})

test_that("a logical `by` column stays logical", {
  data <- data.frame(x = c(1:5, 11:15) / 20, flag = rep(c(TRUE, FALSE), each = 5), score = 0)
  task <- as_task_subspace(data, target = "score", direction = "maximize", by = "flag",
    param_set = paradox::ps(x = paradox::p_dbl(0, 1)))
  learner <- LearnerSubspaceBox$new(top_frac = 1, max_outlier_frac = 0)$train(task)
  expect_equal(learner$as_search_space()$trafo(list(flag = "TRUE", z1 = -1)),
    list(flag = TRUE, x = 0.05))
  design <- withr::with_seed(8, learner$as_design(50))$data
  expect_type(design$flag, "logical")
  expect_identical(design$flag, design$x < 0.4)
  expect_identical(learner$as_param_set(TRUE)$upper[["x"]], 0.25)
})

test_that("the names of z avoid those of hyperparameters", {
  param_set <- paradox::ps(z1 = paradox::p_dbl(0, 1), b = paradox::p_dbl(0, 1))
  space <- learner_with(list(hand_made(c("z1", "b"))$ellipsoid), param_set)$as_search_space()
  expect_identical(space$ids(), c("z_1", "z_2"))
  expect_equal(space$trafo(list(z_1 = 0, z_2 = 0)), list(z1 = 0.45, b = 0.45))
})

test_that("the search space survives saving and does not need the package", {
  space <- learner_with(list(hand_made()$ellipsoid))$as_search_space()
  file <- withr::local_tempfile()
  saveRDS(space, file)
  x <- rows_of(random_z(5, 4))
  expect_identical(lapply(x, readRDS(file)$trafo), lapply(x, space$trafo))
  expect_identical(parent.env(environment(space$extra_trafo)), baseenv())
  # tiny values do not underflow
  centre <- space$trafo(list(z1 = 0, z2 = 0, z3 = 0, z4 = 0))
  expect_equal(space$trafo(list(z1 = 1e-200, z2 = 0, z3 = 0, z4 = 0)), centre)
})

test_that("a budget can be added, and a prefix for a box", {
  learner <- learner_with(list(hand_made()$ellipsoid))
  budget <- paradox::ps(epochs = paradox::p_int(1, 16, tags = "budget"))
  joint <- c(learner$as_search_space(), budget)
  z <- list(z1 = 0.1, z2 = -0.4, z3 = 1, z4 = 0)
  out <- joint$trafo(c(z, epochs = 4L))
  expect_identical(out[mixed_space()$ids()], learner$as_search_space()$trafo(z))
  expect_identical(out$epochs, 4L)

  box <- learner_with(list(hand_made()$box))$as_search_space()
  prefixed <- paradox::ps_union(list(svm = box))
  values <- paradox::generate_design_random(prefixed, 1)$transpose()[[1]]
  expect_named(values, paste0("svm.", mixed_space()$ids()))
  # for other shapes the names have the prefix from the start
  param_set <- paradox::ps(svm.cost = paradox::p_dbl(0, 1), svm.gamma = paradox::p_dbl(0, 1))
  space <- learner_with(list(hand_made(param_set$ids())$ellipsoid), param_set)$as_search_space()
  expect_named(space$trafo(list(z1 = 0, z2 = 0)), c("svm.cost", "svm.gamma"))
})

test_that("mistakes give clear errors", {
  expect_error(LearnerSubspaceBox$new()$as_search_space(), "not trained")
  expect_error(LearnerSubspaceBox$new()$as_design(5), "not trained")
  one <- learner_with(hand_made()["box"])
  for (method in c("as_search_space", "as_param_set", "as_sampler")) {
    expect_error(one[[method]](level = "a"), "without a `by` column")
  }
  several <- learner_with(list(a = hand_made()$box, b = hand_made()$box), by = "kind")
  expect_error(several$as_param_set(), "`level` is missing.*'a', 'b'")
  expect_error(several$as_search_space("c"), "must be one value of 'kind'.*'a', 'b'")
  expect_error(several$as_design(3, c("a", "b")), "must be one value")
})

# Runs `optimizer` and returns what the objective received. paradox checks every
# configuration against the original bounds and types.
run_bbotk <- function(optimizer, search_space, domain, n) {
  objective <- bbotk::ObjectiveRFun$new(
    fun = function(xs) list(y = (log10(xs$learning_rate) + 3)^2 + (xs$max_depth - 9)^2 / 20),
    domain = domain, codomain = paradox::ps(y = paradox::p_dbl(tags = "minimize"))
  )
  instance <- bbotk::OptimInstanceBatchSingleCrit$new(
    objective, search_space = search_space, check_values = TRUE,
    terminator = bbotk::trm("evals", n_evals = n)
  )
  quiet(optimizer$optimize(instance))
  instance$archive$data
}

test_that("random search, grid search and first configurations run in the region", {
  skip_on_cran()
  skip_if_not_installed("bbotk")
  optimizers <- paradox::ps(optimizer = paradox::p_fct(c("Adam", "RMSprop", "SGD")))
  # the bounds on the original scale
  plain <- paradox::ps(learning_rate = paradox::p_dbl(1e-5, 1), max_depth = paradox::p_int(1, 20))
  domain <- c(optimizers, plain)
  regions <- hand_made(space()$ids())[c("parallelotope", "beyond", "parallelotope")]
  names(regions) <- optimizers$levels$optimizer
  ellipsoids <- rep(hand_made(space()$ids())["ellipsoid"], 3)
  names(ellipsoids) <- names(regions)
  learners <- list(
    LearnerSubspaceBox$new()$train(benchmark_task()),
    learner_with(ellipsoids, space(), by = "optimizer"),
    learner_with(regions, space(), by = "optimizer")
  )
  for (learner in learners) {
    optimizer <- bbotk::opt("random_search", batch_size = 10)
    random <- run_bbotk(optimizer, learner$as_search_space(), domain, 10)
    expect_identical(nrow(random), 10L)
    optimizer <- bbotk::opt("grid_search", resolution = 3, batch_size = 9)
    grid <- run_bbotk(optimizer, learner$as_search_space("RMSprop"), plain, 100)
    expect_identical(nrow(grid), 9L)
    design <- learner$as_design(6)$data
    first <- bbotk::opt("design_points", design = design, batch_size = 6)
    tried <- run_bbotk(first, c(optimizers, space()), domain, 6)
    expect_equal(tried[, names(design), with = FALSE], design)
  }
})

test_that("a decision tree is tuned inside a region, also with hyperband", {
  skip_on_cran()
  skip_if_not_installed("mlr3tuning")
  skip_if_not_installed("mlr3hyperband")
  skip_if_not_installed("rpart")
  param_set <- paradox::ps(
    cp = paradox::p_dbl(1e-4, 0.1, logscale = TRUE),
    minsplit = paradox::p_int(2, 60, logscale = TRUE)
  )
  regions <- hand_made(param_set$ids())
  tune <- function(tuner, search_space, terminator = bbotk::trm("evals", n_evals = 4)) {
    instance <- mlr3tuning::ti(
      task = mlr3::tsk("sonar"), learner = mlr3::lrn("classif.rpart"),
      resampling = mlr3::rsmp("holdout"), measures = mlr3::msr("classif.ce"),
      search_space = search_space, terminator = terminator
    )
    quiet(withr::with_seed(1, tuner$optimize(instance)))
    instance
  }
  for (region in regions[c("box", "parallelotope", "ellipsoid")]) {
    learner <- learner_with(list(region), param_set)
    instance <- tune(mlr3tuning::tnr("random_search", batch_size = 4), learner$as_search_space())
    # the values can be found as documented
    archive <- data.table::as.data.table(instance$archive, unnest = "x_domain")
    expect_identical(nrow(archive), 4L)
    expect_true(all(c("x_domain_cp", "x_domain_minsplit") %in% names(archive)))
    expect_true(all(archive$x_domain_cp >= 1e-4 & archive$x_domain_cp <= 0.1))
    expect_named(instance$result_x_domain, param_set$ids())
  }

  # the number of cross-validations stands in for a budget
  budget <- paradox::ps(xval = paradox::p_int(1, 4, tags = "budget"))
  hyperband <- mlr3tuning::tnr("hyperband", eta = 2, sampler = learner$as_sampler())
  data <- tune(hyperband, c(param_set, budget), bbotk::trm("none"))$archive$data
  expect_setequal(data$xval, c(1, 2, 4))
  expect_true(all(learner$predict(data.table::rbindlist(data$x_domain))$inside))

  hyperband <- mlr3tuning::tnr("hyperband", eta = 2)
  data <- tune(hyperband, c(learner$as_search_space(), budget), bbotk::trm("none"))$archive$data
  expect_named(data$x_domain[[1]], c("xval", param_set$ids()), ignore.order = TRUE)
})

test_that("points that leave the bounds end up inside the bounds and the region", {
  spec <- scaling_spec(paradox::ps(a = paradox::p_dbl(0, 1), b = paradox::p_dbl(0, 1)))
  turn <- matrix(c(1, 1, -1, 1), 2) / sqrt(2)
  z <- withr::with_seed(1, matrix(runif(2000, -1, 1), ncol = 2))
  for (shape in c("ellipsoid", "parallelotope")) {
    # a narrow diagonal shape that reaches far beyond the bounds
    A <- turn %*% diag(1 / c(0.9, 0.05)) %*% t(turn)
    region <- new_region(shape, A, -drop(A %*% c(0.15, 0.4)), spec$ids)
    trafo <- cube_trafo(list(region), spec, c("z1", "z2"))
    u <- t(apply(z, 1, function(point) unlist(trafo(list(z1 = point[1], z2 = point[2])))))
    expect_true(all(u >= 0 & u <= 1))
    expect_true(all(region_contains(region, u, tolerance = 1e-9)))
    # clipping alone would not be enough here
    clipped <- pmin(pmax(cube_to_unit(region, z), 0), 1)
    expect_lt(mean(region_contains(region, clipped)), 0.95)
    # points that need no correction are unchanged
    fine <- rowSums(cube_to_unit(region, z) != clipped) == 0
    expect_equal(unname(u[fine, ]), unname(clipped[fine, ]))
  }
})

test_that("points stay in the region if its centre is outside the bounds", {
  spec <- scaling_spec(paradox::ps(
    a = paradox::p_dbl(0, 1), b = paradox::p_dbl(0, 1), c = paradox::p_dbl(0, 1)
  ))
  # found in the review
  A <- matrix(c(1.8947, 1.8947, 1.7678, 2.3205, -2.3205, 0, 1.3397, 1.3397, -2.5), 3)
  centre <- c(-0.1633, 0.5, 0.3845)
  ball <- new_region("ellipsoid", diag(1 / c(0.4, 0.3, 0.3)), -centre / c(0.4, 0.3, 0.3), spec$ids)
  regions <- list(new_region("parallelotope", A, -drop(A %*% centre), spec$ids), ball)
  z <- withr::with_seed(1, matrix(runif(3000, -1, 1), ncol = 3))
  for (region in regions) {
    trafo <- cube_trafo(list(region), spec, paste0("z", 1:3))
    u <- t(apply(z, 1, function(x) unlist(trafo(list(z1 = x[1], z2 = x[2], z3 = x[3])))))
    expect_true(all(u >= 0 & u <= 1))
    expect_true(all(region_contains(region, u, tolerance = 1e-9)))
  }
})

test_that("every learner leads from past runs to a finished search", {
  skip_if_not_installed("bbotk")
  space <- paradox::ps(
    learning_rate = paradox::p_dbl(1e-5, 1, logscale = TRUE), max_depth = paradox::p_int(1, 20)
  )
  runs <- benchmark_data[benchmark_data$optimizer == "SGD", ]
  task <- as_task_subspace(runs, "auc", "maximize", space, task_col = "task")
  objective <- bbotk::ObjectiveRFun$new(
    fun = function(xs) list(y = -(log10(xs$learning_rate) + 2.5)^2 - (xs$max_depth - 10)^2),
    domain = paradox::ps(learning_rate = paradox::p_dbl(1e-5, 1), max_depth = paradox::p_int(1, 20)),
    codomain = paradox::ps(y = paradox::p_dbl(tags = "maximize"))
  )
  for (class in list(LearnerSubspaceBox, LearnerSubspaceEllipsoid, LearnerSubspaceParallelotope)) {
    learner <- class$new(max_outlier_frac = 0.05)$train(task)
    instance <- bbotk::OptimInstanceBatchSingleCrit$new(
      objective, learner$as_search_space(), bbotk::trm("evals", n_evals = 10)
    )
    withr::with_seed(1, quiet(bbotk::opt("random_search", batch_size = 5)$optimize(instance)))
    expect_identical(instance$archive$n_evals, 10L)
    tried <- data.table::rbindlist(instance$archive$data$x_domain)
    # rounding max_depth can move a point next to a tilted region
    expect_true(all(learner$predict(tried)$margin > -0.4))
  }
})
