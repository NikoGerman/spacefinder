# data of the layer that draws points or polygons, after ggplot2 has computed it
layers <- function(plot, geom) {
  built <- ggplot2::ggplot_build(plot)
  index <- which(vapply(plot$layers, function(l) inherits(l$geom, geom), logical(1)))
  do.call(rbind, lapply(index, function(i) {
    data <- built$data[[i]]
    data[, intersect(c("x", "y", "colour", "PANEL"), names(data))]
  }))
}

# draw on a null device, which finds errors that only show then
draw <- function(plot) {
  grDevices::pdf(NULL)
  on.exit(grDevices::dev.off())
  print(plot)
}

small_benchmark <- function(by = "optimizer") {
  benchmark_task(benchmark_data[benchmark_data$task %in% c("task01", "task02"), ], by = by)
}

# the first tasks of svm_runs
small_svm <- function(extra = NULL) {
  data <- rbind(svm_runs[svm_runs$task %in% unique(svm_runs$task)[1:7], ], extra)
  as_task_subspace(data, target = "auc", direction = "maximize", task_col = "task",
    param_set = svm_task()$param_set)
}

three <- function(n = 60) {
  set <- paradox::ps(
    a = paradox::p_dbl(1e-3, 1, logscale = TRUE), b = paradox::p_int(1, 10), c = paradox::p_dbl(0, 1)
  )
  data <- withr::with_seed(1, data.frame(
    a = 10^runif(n, -3, 0), b = sample(1:10, n, TRUE), c = runif(n), y = runif(n)
  ))
  as_task_subspace(data, target = "y", direction = "maximize", param_set = set)
}

# an asymmetric region: a log and a linear axis, which differ in range and shape
asymmetric <- function(ids = c("cost", "depth")) {
  set <- paradox::ps(cost = paradox::p_dbl(1e-3, 10, logscale = TRUE), depth = paradox::p_int(1, 30))
  data <- withr::with_seed(5, {
    cost <- 10^runif(300, -3, 1)
    depth <- sample(1:30, 300, TRUE)
    data.frame(cost = cost, depth = depth,
      y = -(log10(cost) + 2)^2 - ((depth - 20) / 6 - (log10(cost) + 2))^2 + rnorm(300, 0, 0.3))
  })
  as_task_subspace(data, target = "y", direction = "maximize", param_set = set)
}

# the data of all layers of one geom, as ggplot2 draws them
drawn <- function(built, geom) {
  index <- which(vapply(built$plot$layers, function(l) inherits(l$geom, geom), logical(1)))
  do.call(rbind, lapply(index, function(i) {
    built$data[[i]][, intersect(c("x", "y", "xend", "colour", "PANEL"), names(built$data[[i]]))]
  }))
}

sorted <- function(x, y) {
  o <- order(x, y)
  cbind(x[o], y[o])
}

test_that("points and outline are drawn where the data and the region are", {
  skip_if_not_installed("ggplot2")
  task <- asymmetric()
  learner <- LearnerSubspaceEllipsoid$new(max_outlier_frac = 0.2)$train(task)
  built <- ggplot2::ggplot_build(ggplot2::autoplot(learner))
  top <- task$top(0.1)
  inside <- learner$predict(top)$inside
  expect_true(any(inside) && any(!inside))
  points <- drawn(built, "GeomPoint")
  for (kind in list(list("blue", inside), list("orange", !inside))) {
    here <- points$colour == plot_colours[[kind[[1]]]]
    expect_equal(sorted(points$x[here], points$y[here]),
      sorted(log10(top$cost[kind[[2]]]), top$depth[kind[[2]]]))
  }
  model <- learner_model(learner)
  outline <- clip_polygon(project_region(model$regions[[1]], 1, 2))
  polygon <- drawn(built, "GeomPolygon")
  # cost from 1e-3 to 10, depth as it is, with half a unit to both sides
  expect_equal(polygon$x, unname(-3 + 4 * outline[, 1]))
  expect_equal(polygon$y, unname(0.5 + 30 * outline[, 2]))
})

# breaks in the units of the panel, and what is written there
panel_axis <- function(built, panel, axis) {
  view <- built$layout$panel_params[[panel]][[axis]]
  breaks <- view$get_breaks()
  keep <- !is.na(breaks)
  labels <- view$get_labels()[keep]
  labels <- if (is.character(labels)) {
    as.numeric(labels)
  } else {
    vapply(as.expression(labels), eval, numeric(1))
  }
  list(at = as.numeric(breaks[keep]), labels = labels)
}

test_that("each label stands at its value, in one panel and in several", {
  skip_if_not_installed("ggplot2")
  built <- ggplot2::ggplot_build(ggplot2::autoplot(
    LearnerSubspaceBox$new()$train(asymmetric())))
  x <- panel_axis(built, 1, "x")
  y <- panel_axis(built, 1, "y")
  expect_gte(length(x$at), 3)
  expect_equal(x$labels, 10^x$at)
  expect_equal(y$labels, y$at)

  # panels: (a, b), (a, c), (b, c), and hyperparameter j is drawn at u + 2 j
  built <- ggplot2::ggplot_build(ggplot2::autoplot(LearnerSubspaceBox$new()$train(three())))
  value <- list(
    function(at) 10^(-3 + 3 * (at - 2)), function(at) 0.5 + 10 * (at - 4), function(at) at - 6
  )
  layout <- built$layout$layout
  # row, column, hyperparameter on x and on y
  for (panel in list(c(1, 1, 1, 2), c(2, 1, 1, 3), c(2, 2, 2, 3))) {
    k <- which(layout$ROW == panel[1] & layout$COL == panel[2])
    for (axis in list(list("x", panel[3]), list("y", panel[4]))) {
      shown <- panel_axis(built, k, axis[[1]])
      expect_gte(length(shown$at), 2)
      expect_equal(shown$labels, value[[axis[[2]]]](shown$at), tolerance = 0.01)
    }
  }
})

test_that("own points can be added to plots of one or two hyperparameters", {
  skip_if_not_installed("ggplot2")
  task <- asymmetric()
  learner <- LearnerSubspaceBox$new()$train(task)
  own <- data.frame(cost = 100, depth = 7)
  plot <- ggplot2::autoplot(learner) +
    ggplot2::annotate("point", x = 0.1, y = 40) +
    ggplot2::geom_point(ggplot2::aes(cost, depth), data = own, inherit.aes = FALSE)
  expect_no_warning(built <- ggplot2::ggplot_build(plot))
  n <- length(built$data)
  expect_equal(unname(unlist(built$data[[n - 1]][c("x", "y")])), c(-1, 40))
  expect_equal(unname(unlist(built$data[[n]][c("x", "y")])), c(2, 7))
  strip <- ggplot2::autoplot(learner, parameters = "cost") + ggplot2::annotate("point", x = 100, y = 2)
  expect_no_warning(ggplot2::ggplot_build(strip))
})

test_that("foreign values in panels of several pairs give no labels, and no error", {
  skip_if_not_installed("ggplot2")
  skip_on_cran()
  plot <- ggplot2::autoplot(LearnerSubspaceBox$new()$train(three()))
  for (x in c(0.5, 4.5)) {
    built <- ggplot2::ggplot_build(plot + ggplot2::annotate("point", x = x, y = x))
    for (k in seq_len(nrow(built$layout$layout))) {
      view <- built$layout$panel_params[[k]]$x
      # either no labels, or those of the panel's own hyperparameter
      labels <- view$get_labels()[!is.na(view$get_breaks())]
      column <- built$layout$layout$COL[k]
      if (length(labels) > 0) {
        expect_equal(as.numeric(view$get_breaks()[!is.na(view$get_breaks())]) %/% 2,
          rep(column, length(labels)))
      }
    }
  }
})

test_that("the legend says when only a shadow of the region is shown", {
  skip_if_not_installed("ggplot2")
  fill <- function(plot) plot$scales$get_scales("fill")$labels
  two <- LearnerSubspaceBox$new()$train(asymmetric())
  many <- LearnerSubspaceBox$new()$train(three())
  expect_identical(fill(ggplot2::autoplot(two)), "Region")
  expect_null(ggplot2::autoplot(two)$labels$subtitle)
  for (plot in list(
    ggplot2::autoplot(many), ggplot2::autoplot(many, parameters = c("a", "b")),
    ggplot2::autoplot(two, parameters = "depth")
  )) {
    expect_identical(fill(plot), "Shadow of the region")
    expect_match(plot$labels$subtitle, "can still be outside the region")
  }
})

test_that("shared starts of names are left out and long names are wrapped", {
  ids <- c("classif.xgboost.eta", "classif.xgboost.subsample")
  expect_identical(shared_prefix(ids), "classif.xgboost.")
  expect_identical(shared_prefix(c("a.b", "c.d")), "")
  expect_identical(shared_prefix(c("a.b", "a.b.c")), "a.")
  expect_identical(shared_prefix("a.b"), "")
  expect_identical(wrap_names("classif.xgboost.subsample"), "classif.xgboost.\nsubsample")
  expect_identical(wrap_names("min_child_weight"), "min_child_weight")
  expect_identical(wrap_names("a very long level name here"), "a very long\nlevel name here")
  expect_identical(wrap_names("unbreakablenameofalevel"), "unbreakablenameofalevel")
})

test_that("labels differ and are exact enough for narrow and very large ranges", {
  set <- paradox::ps(
    a = paradox::p_dbl(0.999, 0.9999), b = paradox::p_dbl(100, 102),
    c = paradox::p_dbl(1000, 1001, logscale = TRUE), d = paradox::p_dbl(1e8, 1e12),
    e = paradox::p_dbl(1e-14, 1e-13), f = paradox::p_int(100000, 100004)
  )
  spec <- scaling_spec(set)
  for (id in spec$ids) {
    ticks <- axis_ticks(id, spec)
    values <- if (is.expression(ticks$labels)) {
      vapply(ticks$labels, eval, numeric(1))
    } else {
      as.numeric(ticks$labels)
    }
    expect_false(anyDuplicated(ticks$labels) > 0)
    expect_true(all(abs(values - ticks$values) <= 0.01 * min(diff(ticks$values))))
    expect_true(all(ticks$values >= set$lower[[id]] * 0.999999 | spec$logscale[[id]]))
    expect_true(all(ticks$values > 0))
  }
  expect_true(all(nchar(axis_ticks("d", spec)$labels) <= 6))
})

test_that("a region plot shows every top and other run once", {
  skip_if_not_installed("ggplot2")
  task <- small_svm()
  learner <- LearnerSubspaceEllipsoid$new()$train(task)
  model <- learner_model(learner)
  points <- layers(ggplot2::autoplot(learner), "GeomPoint")
  expect_identical(nrow(points), model$n_top)
  expect_identical(sum(points$colour == plot_colours[["orange"]]), nrow(learner$outliers))
  plot <- ggplot2::autoplot(learner, task = task)
  # a run at exactly the same place as a top run is drawn once
  u <- to_unit(task$data, model$spec)
  covered <- paste(u[, 1], u[, 2]) %in% paste(model$top[[1]]$u[, 1], model$top[[1]]$u[, 2])
  expect_identical(nrow(layers(plot, "GeomPoint")), model$n_top + sum(!covered))
})

test_that("one panel per level, per pair, and a strip for one hyperparameter", {
  skip_if_not_installed("ggplot2")
  skip_on_cran()
  by <- LearnerSubspaceBox$new()$train(small_benchmark())
  plot <- ggplot2::autoplot(by, task = small_benchmark())
  expect_identical(nlevels(layers(plot, "GeomPoint")$PANEL), 3L)
  expect_identical(nlevels(layers(ggplot2::autoplot(by, level = "SGD"), "GeomPoint")$PANEL), 1L)

  learner <- LearnerSubspaceParallelotope$new()$train(three())
  n <- learner_model(learner)$n_top
  plot <- ggplot2::autoplot(learner)
  expect_identical(nrow(layers(plot, "GeomPoint")), 3L * n)
  two <- ggplot2::autoplot(learner, parameters = c("c", "a"))
  expect_identical(two$labels$x, "a (log scale)")
  expect_identical(nrow(layers(two, "GeomPoint")), n)

  for (id in c("a", "b")) {
    strip <- ggplot2::autoplot(learner, parameters = id)
    expect_identical(nrow(layers(strip, "GeomPoint")), n)
  }
  ggplot2::ggplot_build(ggplot2::autoplot(by, parameters = "max_depth"))
})

test_that("the random numbers of the user are not touched", {
  skip_if_not_installed("ggplot2")
  learner <- LearnerSubspaceBox$new()$train(three())
  set.seed(1)
  before <- .Random.seed
  draw(ggplot2::autoplot(learner, parameters = "a"))
  expect_identical(.Random.seed, before)
})

test_that("more than five hyperparameters, all constant columns and few points", {
  skip_if_not_installed("ggplot2")
  skip_on_cran()
  ids <- paste0("x", 1:6)
  set <- do.call(paradox::ps, stats::setNames(rep(list(paradox::p_dbl(0, 1)), 6), ids))
  data <- as.data.frame(matrix(0.5, 3, 6, dimnames = list(NULL, ids)))
  learner <- LearnerSubspaceBox$new()$train(plain_task(data, set))
  expect_message(plot <- ggplot2::autoplot(learner), "first 5")
  expect_identical(length(unique(layers(plot, "GeomPoint")$PANEL)), 10L)
})

test_that("`level` can be logical, and unused arguments are an error", {
  skip_if_not_installed("ggplot2")
  data <- data.frame(x = c(1:5, 11:15) / 20, flag = rep(c(TRUE, FALSE), each = 5), score = 0)
  task <- as_task_subspace(data, target = "score", direction = "maximize", by = "flag",
    param_set = paradox::ps(x = paradox::p_dbl(0, 1)))
  learner <- LearnerSubspaceBox$new(top_frac = 1, max_outlier_frac = 0)$train(task)
  plot <- ggplot2::autoplot(learner, level = TRUE)
  band <- ggplot2::ggplot_build(plot)$data[[which(vapply(plot$layers,
    function(l) inherits(l$geom, "GeomRect"), logical(1)))]]
  expect_equal(band$xmax, 0.25)
  expect_identical(nrow(layers(plot, "GeomPoint")), 5L)
  expect_error(ggplot2::autoplot(learner, levels = TRUE), "Unused argument: `levels`.", fixed = TRUE)
  expect_error(plot(learner, levels = TRUE), "Unused argument: `levels`.", fixed = TRUE)
  res <- resample_subspace(small_svm(NULL), LearnerSubspaceBox$new(), folds = 2)
  expect_error(plot(res, level = 1), "Unused argument: `level`")
  tuned <- tune_subspace(small_svm(NULL), LearnerSubspaceBox$new(), folds = 2)
  expect_error(ggplot2::autoplot(tuned, n_evals = 5), "Unused argument: `n_evals`")
})

test_that("wrong arguments give clear errors", {
  skip_if_not_installed("ggplot2")
  by <- LearnerSubspaceBox$new()$train(small_benchmark())
  learner <- LearnerSubspaceBox$new()$train(three())
  expect_error(ggplot2::autoplot(learner, parameters = "d"), "Available: 'a', 'b', 'c'")
  expect_error(ggplot2::autoplot(learner, parameters = c("a", "a")), "each once")
  expect_error(ggplot2::autoplot(learner, level = "x"), "without a `by` column")
  expect_error(ggplot2::autoplot(by, level = "x"), "'Adam', 'RMSprop', 'SGD'")
  expect_error(ggplot2::autoplot(by, task = svm_task()), "must have the hyperparameters")
  expect_error(ggplot2::autoplot(by, task = small_benchmark(by = NULL)), "same `by` column")
  expect_error(ggplot2::autoplot(by, task = benchmark_data), "TaskSubspace")
  set <- paradox::ps(a = paradox::p_dbl(0, 1), b = paradox::p_dbl(0, 1), c = paradox::p_dbl(0, 1))
  data <- data.frame(a = c(0.1, 0.2), b = c(0.1, 0.3), c = c(0.5, 0.4), g = c("u", "v"))
  data$y <- 1
  grouped <- LearnerSubspaceBox$new()$train(
    as_task_subspace(data, target = "y", direction = "maximize", param_set = set, by = "g")
  )
  expect_error(ggplot2::autoplot(grouped), "choose one `level` of 'g': 'u', 'v'")
})

test_that("plots of validation and tuning", {
  skip_if_not_installed("ggplot2")
  skip_on_cran()
  # a few tasks, among them one on which tuning hardly matters
  flat <- data.table::data.table(task = "flat", cost = c(0.5, 1, 2), gamma = 1, auc = 1, run_id = 1:3)
  task <- small_svm(flat)
  res <- withr::with_seed(1, resample_subspace(task, LearnerSubspaceBox$new(), folds = 2,
    n_evals = c(5, 20)))
  plot <- ggplot2::autoplot(res)
  known <- sum(!is.na(res$results$gain))
  expect_identical(nrow(layers(plot, "GeomPoint")), 2L * known)
  built <- ggplot2::ggplot_build(plot)
  points <- drawn(built, "GeomPoint")
  tasks <- built$layout$panel_params[[1]]$y$get_limits()
  for (k in 1:2) {
    rows <- res$results[res$results$n_evals == c(5, 20)[k] & !is.na(res$results$gain), ]
    for (kind in list(list("grey", "regret_full"), list("blue", "regret"))) {
      here <- points$PANEL == k & points$colour == plot_colours[[kind[[1]]]]
      expect_equal(points$x[here][match(rows$task, tasks[points$y[here]])], rows[[kind[[2]]]])
    }
  }
  none <- length(unique(res$results$task[is.na(res$results$gain)]))
  expect_match(plot$labels$caption, paste(none, "tasks? without an estimate"))
  draw(plot)
  expect_identical(nrow(layers(ggplot2::autoplot(res, n_evals = 5), "GeomPoint")), known)
  expect_error(ggplot2::autoplot(res, n_evals = 7), "5, 20")

  tuned <- withr::with_seed(1, tune_subspace(task,
    list(LearnerSubspaceBox$new(), mine = LearnerSubspaceEllipsoid$new()), folds = 2,
    max_outlier_frac = c(0.1, 0.2)))
  gain <- ggplot2::autoplot(tuned)
  expect_identical(nrow(layers(gain, "GeomPoint")), 4L)
  expect_true(all(grepl("^(Box|mine), outliers 0\\.[12]$", gain$data$label)))
  coverage <- ggplot2::autoplot(tuned, type = "coverage")
  points <- layers(coverage, "GeomPoint")
  expect_identical(nrow(points), 5L)
  expect_true(all(c(plot_colours[["blue"]], plot_colours[["orange"]]) %in% points$colour))
  expect_error(ggplot2::autoplot(tuned, type = "x"), "gain")
})

test_that("plot() shows the plot and returns it", {
  skip_if_not_installed("ggplot2")
  skip_on_cran()
  learner <- LearnerSubspaceBox$new()$train(three())
  grDevices::pdf(NULL)
  on.exit(grDevices::dev.off())
  out <- withVisible(plot(learner, parameters = "a"))
  expect_false(out$visible)
  expect_s3_class(out$value, "ggplot")
})

test_that("without ggplot2 the error says how to install it", {
  local_mocked_bindings(has_ggplot2 = function() FALSE)
  learner <- LearnerSubspaceBox$new()$train(three())
  expect_error(plot(learner), "Install it with install.packages(\"ggplot2\")", fixed = TRUE)
  expect_error(autoplot.LearnerSubspace(learner), "need the package 'ggplot2'")
})
