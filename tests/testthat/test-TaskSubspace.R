space <- function() {
  paradox::ps(
    learning_rate = paradox::p_dbl(1e-5, 1, logscale = TRUE),
    max_depth = paradox::p_int(1, 20)
  )
}

# many ties, unbalanced tasks, level "b" missing in task "t3"
runs <- function() {
  n <- c(30, 12, 7, 20, 5)
  data <- data.frame(
    task = rep(c("t1", "t2", "t3", "t1", "t2"), n),
    opt = rep(c("a", "a", "a", "b", "b"), n)
  )
  i <- seq_len(nrow(data))
  data$learning_rate <- 10^(-(i %% 5))
  data$max_depth <- 1 + i %% 20
  data$auc <- 0.5 + ((i * 7) %% 11) / 22
  data
}

make <- function(data = runs(), target = "auc", direction = "maximize", param_set = space(),
                 task_col = "task", by = "opt") {
  TaskSubspace$new(data, target, direction, param_set, task_col = task_col, by = by)
}

test_that("minimising 1 - auc selects the same rows as maximising auc", {
  data <- runs()
  data$error <- 1 - data$auc
  for (top_frac in c(0.01, 0.1, 0.33, 0.5, 1)) {
    max_top <- make(data)$top(top_frac)
    min_top <- make(data, target = "error", direction = "minimize")$top(top_frac)
    expect_identical(max_top, min_top)
  }
  data <- data.table::copy(benchmark_data)
  data$error <- 1 - data$auc
  expect_identical(
    make(data, by = "optimizer")$top(),
    make(data, target = "error", direction = "minimize", by = "optimizer")$top()
  )
})

test_that("top rows are the best of their group, and ties stay together", {
  data <- runs()
  data$row <- seq_len(nrow(data))
  top <- make(data)$top(0.2)
  expect_false(is.unsorted(top$row, strictly = TRUE))
  for (group in split(data, list(data$task, data$opt), drop = TRUE)) {
    kept <- group$row %in% top$row
    if (!all(kept)) {
      expect_gt(min(group$auc[kept]), max(group$auc[!kept]))
    }
    # no other cut between different results comes closer to the wanted number
    k <- ceiling(0.2 * nrow(group) - 1e-9)
    possible <- cumsum(rev(table(group$auc)))
    expect_equal(abs(sum(kept) - k), min(abs(possible - k)))
  }
  # all tied: everything is kept
  data$auc <- 0.7
  expect_identical(make(data)$top(0.01)$row, data$row)
})

test_that("many equal results at the cut-off are left out, equal best results stay", {
  kept <- function(auc, top_frac = 0.1) {
    data <- data.frame(learning_rate = 0.1, max_depth = 1:100, auc = auc)
    wide <- paradox::ps(learning_rate = paradox::p_dbl(0, 1), max_depth = paradox::p_int(1, 100))
    make(data, param_set = wide, task_col = NULL, by = NULL)$top(top_frac)$max_depth
  }
  # 8 clear winners, then 60 equal results: 10 are wanted, 8 is closer than 68
  expect_identical(kept(rep(c(0.9, 0.8, 0.5), c(8, 60, 32))), 1:8)
  # 4 winners, then 8 equal results: 12 is closer to 10 than 4
  expect_identical(kept(rep(c(0.9, 0.8, 0.5), c(4, 8, 88))), 1:12)
  # equally close: the larger set
  expect_identical(kept(rep(c(0.9, 0.8, 0.5), c(8, 4, 88))), 1:12)
  # results that differ only by rounding are one tie
  expect_identical(kept(rep(c(0.9, 0.1 + 0.2, 0.3, 0.1), c(4, 3, 23, 70))), 1:4)
  # the best result is never cut
  expect_identical(kept(rep(c(0.9, 0.5), c(70, 30))), 1:70)
})

test_that("the selection does not depend on the row order", {
  data <- runs()
  data$row <- seq_len(nrow(data))
  shuffled <- data[withr::with_seed(1, sample(nrow(data))), ]
  a <- make(data)$top(0.25)
  b <- make(shuffled)$top(0.25)
  expect_identical(b$row, shuffled$row[shuffled$row %in% a$row])
  expect_equal(as.data.frame(b)[order(b$row), ], as.data.frame(a), ignore_attr = TRUE)
})

test_that("weights sum to 1 per level and are equal between tasks", {
  top <- make()$top(0.3)
  totals <- tapply(top$.weight, list(top$opt, top$task), sum)
  expect_equal(unname(totals["a", ]), rep(1 / 3, 3))
  expect_equal(unname(totals["b", c("t1", "t2")]), rep(1 / 2, 2))
  expect_true(is.na(totals["b", "t3"]))
  # equal within a task and level
  expect_true(all(tapply(top$.weight, list(top$opt, top$task), function(w) length(unique(w))) == 1,
    na.rm = TRUE))

  one_region <- make(by = NULL)$top(0.3)
  expect_equal(sum(one_region$.weight), 1)
  expect_equal(unname(c(tapply(one_region$.weight, one_region$task, sum))), rep(1 / 3, 3))

  one_task <- make(task_col = NULL, by = NULL)$top(0.3)
  expect_equal(one_task$.weight, rep(1 / nrow(one_task), nrow(one_task)))
})

test_that("the ceiling is not affected by floating point error", {
  skip_on_cran()
  keep <- function(n, top_frac) {
    data <- data.frame(learning_rate = 0.1, max_depth = 5, y = seq_len(n))
    nrow(make(data, target = "y", task_col = NULL, by = NULL)$top(top_frac))
  }
  expect_identical(keep(30, 0.1), 3L)
  expect_identical(keep(100, 0.07), 7L)
  expect_identical(keep(100, 0.29), 29L)
  expect_identical(keep(31, 0.1), 4L)
  expect_identical(keep(10, 1e-15), 1L)
  expect_identical(keep(10, 1), 10L)
  for (n in 1:200) {
    expect_identical(keep(n, 0.05), as.integer(max(1, (n + 19) %/% 20)))
  }
})

test_that("a single row is selected with weight 1", {
  data <- data.frame(learning_rate = 0.1, max_depth = 5, auc = 0.9)
  task <- make(data, task_col = NULL, by = NULL)
  expect_identical(task$n_configs, 1L)
  expect_identical(task$top()$.weight, 1)
})

test_that("input data and returned tables cannot change the task", {
  for (input in list(runs(), data.table::as.data.table(runs()))) {
    before <- data.table::copy(input)
    task <- make(input)
    top <- task$top()
    expect_identical(input, before)
    if (data.table::is.data.table(input)) {
      data.table::set(input, j = "auc", value = 0)
    }
    out <- task$data
    data.table::set(out, j = "auc", value = 0)
    data.table::set(top, j = "auc", value = 0)
    expect_equal(task$data$auc, runs()$auc)
    expect_equal(task$top()$auc, make()$top()$auc)
  }
})

test_that("the param_set is copied in and out", {
  param_set <- space()
  task <- make(param_set = param_set)
  param_set$values <- list(max_depth = 3L)
  expect_length(task$param_set$values, 0)
  out <- task$param_set
  out$values <- list(max_depth = 3L)
  expect_length(task$param_set$values, 0)
})

test_that("fields describe the task", {
  task <- make()
  expect_identical(task$target, "auc")
  expect_identical(task$direction, "maximize")
  expect_identical(task$task_col, "task")
  expect_identical(task$by, "opt")
  expect_identical(task$param_names, c("learning_rate", "max_depth"))
  expect_identical(task$task_names, c("t1", "t2", "t3"))
  expect_identical(task$levels, c("a", "b"))
  expect_identical(task$n_configs, 74L)
  plain <- make(task_col = NULL, by = NULL)
  expect_null(plain$task_col)
  expect_null(plain$by)
  expect_null(plain$task_names)
  expect_null(plain$levels)
})

test_that("fields are read-only", {
  task <- make()
  fields <- c("data", "param_set", "target", "direction", "task_col", "by", "param_names",
    "task_names", "levels", "n_configs")
  for (field in fields) {
    expect_error(task[[field]] <- 1, paste0("`", field, "` is read-only"))
  }
  expect_error(task$data$auc <- 0, "read-only")
})

test_that("factor, integer and logical groups work and unused levels are ignored", {
  data <- runs()
  data$task <- factor(data$task, levels = c("unused", "t3", "t2", "t1"))
  data$opt <- factor(data$opt, levels = c("b", "a", "unused"))
  task <- make(data)
  expect_identical(task$task_names, c("t3", "t2", "t1"))
  expect_identical(task$levels, c("b", "a"))
  expect_identical(names(top_unit(task)), c("b", "a"))
  expect_identical(task$top()$.weight, make()$top()$.weight)

  data$task <- as.integer(data$task) * 5L
  data$opt <- data$opt == "a"
  task <- make(data)
  expect_identical(task$task_names, c("10", "15", "20"))
  expect_identical(task$levels, c("FALSE", "TRUE"))
  expect_identical(task$top()$.weight, make()$top()$.weight)
})

test_that("top_unit() returns the top rows of each level in the unit cube", {
  task <- make()
  top <- task$top(0.2)
  result <- top_unit(task, 0.2)
  expect_named(result, c("a", "b"))
  spec <- scaling_spec(space())
  for (level in names(result)) {
    part <- result[[level]]
    expect_identical(task$data$opt[part$rows], rep(level, length(part$rows)))
    expect_identical(part$u, to_unit(task$data[part$rows, ], spec))
    expect_identical(part$weight, top$.weight[top$opt == level])
    expect_equal(sum(part$weight), 1)
  }
  single <- top_unit(make(by = NULL), 0.2)
  expect_length(single, 1)
  expect_null(names(single))
  expect_identical(colnames(single[[1]]$u), c("learning_rate", "max_depth"))
  one_row <- top_unit(make(runs()[1, ]))
  expect_identical(dim(one_row[[1]]$u), c(1L, 2L))
})

test_that("direction is required", {
  expect_error(TaskSubspace$new(runs(), "auc", param_set = space()), "no default")
  expect_error(as_task_subspace(runs(), "auc", param_set = space()), "no default")
  for (bad in list(NULL, "max", "Maximize", c("maximize", "minimize"), NA_character_)) {
    expect_error(make(direction = bad), "\"maximize\".*\"minimize\"")
  }
})

test_that("unusable data is an error", {
  expect_error(make(as.matrix(runs())), "data.frame")
  expect_error(make(runs()[0, ]), "no rows")
  expect_error(make(cbind(runs(), auc = 1)), "duplicated column names")
  expect_error(make(cbind(runs(), .weight = 1)), "'.weight'")
  expect_error(make(cbind(runs(), .task = 1, .level = 1)), "'.task', '.level'")
  expect_error(make(cbind(runs(), .row = 1)), "'.row'")
})

test_that("unusable targets are an error", {
  data <- runs()
  data$auc[c(2, 5)] <- c(NA, NaN)
  expect_error(make(data), "'auc' is missing in 2 of 74 rows.*Remove")
  data$auc <- NA
  expect_error(make(data), "missing in 74 of 74")
  data$auc <- "high"
  expect_error(make(data), "'auc' must be numeric, not character")
  data$auc <- c(Inf, rep(0.5, 73))
  expect_error(make(data), "1 infinite")
  expect_error(make(target = "f1"), "Missing column.*'f1'")
  expect_error(make(target = c("a", "b")), "length 1")
})

test_that("unusable task_col and by columns are an error", {
  expect_error(make(task_col = "nope"), "Missing column.*'nope'")
  expect_error(make(by = "nope"), "Missing column.*'nope'")
  expect_error(make(task_col = 1), "string")
  expect_error(make(by = c("opt", "task")), "length 1")
  data <- runs()
  data$number <- 1.5
  data$flag <- TRUE
  data$count <- 1L
  expect_error(make(data, task_col = "number"), "integer, not numeric")
  expect_error(make(data, task_col = "flag"), "integer, not logical")
  expect_error(make(data, by = "count"), "logical, not integer")
  data$task[1:3] <- NA
  expect_error(make(data), "'task' has 3 missing")
  data <- runs()
  data$opt <- addNA(factor(c(NA, data$opt[-1])))
  expect_error(make(data), "'opt' has 1 missing")
})

test_that("roles must not overlap", {
  expect_error(make(target = "max_depth"), "more than one role: 'max_depth'")
  expect_error(make(task_col = "opt"), "more than one role: 'opt'")
  expect_error(make(by = "auc"), "more than one role: 'auc'")
  expect_error(make(task_col = "learning_rate"), "more than one role")
})

test_that("param_set and hyperparameter values are checked at construction", {
  expect_error(make(param_set = list()), "param_set")
  expect_error(make(param_set = paradox::ps(x = paradox::p_fct("a"))), "Non-numeric")
  expect_error(make(param_set = paradox::ps(absent = paradox::p_dbl(0, 1))), "'absent'")
  data <- runs()
  data$max_depth[1] <- 99
  expect_error(make(data), "'max_depth'.*outside the bounds")
  data <- runs()
  data$learning_rate[1] <- NA
  expect_error(make(data), "'learning_rate'.*missing")
})

test_that("invalid top_frac is an error", {
  task <- make()
  for (bad in list(0, -0.1, 1.01, NA_real_, Inf, c(0.1, 0.2), "0.1", NULL)) {
    expect_error(task$top(bad), "\\(0, 1\\]")
  }
  expect_error(top_unit(task, 0), "top_frac")
})

test_that("as_task_subspace() converts data and passes tasks through", {
  expect_true(is.function(utils::getS3method("as_task_subspace", "data.frame")))
  for (input in list(runs(), data.table::as.data.table(runs()))) {
    task <- as_task_subspace(input, "auc", "maximize", space(), task_col = "task", by = "opt")
    expect_s3_class(task, "TaskSubspace")
    expect_identical(task$top(), make()$top())
  }
  expect_identical(as_task_subspace(task), task)
  expect_error(as_task_subspace(task, direction = "minimize"), "already a TaskSubspace")
  expect_error(
    as_task_subspace(runs(), "auc", "maximize", space(), tasks = "task"),
    "Unused argument"
  )
})

test_that("print gives a short summary", {
  expect_output(print(make()), "74.*3 \\(column 'task'\\).*learning_rate, max_depth")
  expect_output(print(make()), "auc \\(maximize\\).*opt \\(a, b\\)")
  out <- capture.output(print(make(task_col = NULL, by = NULL)))
  expect_match(out, "Tasks: 1", all = FALSE)
  expect_false(any(grepl("By:", out)))
})

test_that("benchmark_data works end to end", {
  task <- as_task_subspace(
    benchmark_data, target = "auc", direction = "maximize", param_set = space(),
    task_col = "task", by = "optimizer"
  )
  expect_identical(task$n_configs, 4200L)
  expect_identical(task$levels, c("Adam", "RMSprop", "SGD"))
  top <- task$top(0.1)
  expect_named(top, c(names(benchmark_data), ".weight"))
  expect_true(all(table(top$task, top$optimizer) >= 8))
  expect_equal(unname(c(tapply(top$.weight, top$optimizer, sum))), rep(1, 3))
  u <- top_unit(task)
  expect_true(all(vapply(u, function(x) all(x$u >= 0 & x$u <= 1), logical(1))))
})

test_that("review findings stay fixed", {
  space <- paradox::ps(lr = paradox::p_dbl(1e-5, 1, logscale = TRUE))
  build <- function(data, direction = "maximize", ...) {
    as_task_subspace(data, "y", direction, space, ...)
  }

  # column names that clash with variables in the implementation
  data <- data.frame(lr = 0.1, y = 1:4, selected = c(TRUE, FALSE), rows = 4:1)
  expect_identical(build(data)$top(0.5)$rows, 2:1)

  # levels keep their own rows when they do not appear in sorted order
  data <- data.frame(lr = c(0.1, 0.2, 0.3, 0.4), y = 1:4, opt = c("b", "b", "a", "a"))
  top <- top_unit(build(data, by = "opt"), 1)
  expect_identical(lapply(top, `[[`, "rows"), list(a = 3:4, b = 1:2))

  # ties up to floating point error
  data <- data.frame(lr = 0.1, y = c(0.3, 0.1 * 3))
  expect_identical(nrow(build(data)$top(0.5)), 2L)
  data$y <- 1 - data$y
  expect_identical(nrow(build(data, "minimize")$top(0.5)), 2L)

  # matrix columns
  data <- data.frame(lr = c(0.1, 0.2))
  data$y <- matrix(1:4, 2)
  expect_error(build(data), "Missing column")

  # empty text and integer64
  data <- data.frame(lr = 0.1, y = 1:2, opt = c("", "a"))
  expect_error(build(data, by = "opt"), "empty value")
  data$y <- structure(c(1.482197e-323, 2.470328e-323), class = "integer64")
  expect_error(build(data), "integer64")

  # result does not share nested tables with the task
  data <- data.table::data.table(lr = 0.1, y = 1, nest = list(data.table::data.table(a = 1)))
  task <- build(data)
  data.table::set(task$top(1)$nest[[1]], j = "a", value = 99)
  expect_identical(task$top(1)$nest[[1]]$a, 1)
})

test_that("top_frac has the documented default and rounds up", {
  space <- paradox::ps(lr = paradox::p_dbl(1e-5, 1, logscale = TRUE))
  task <- as_task_subspace(data.frame(lr = 0.1, y = 1:2001), "y", "maximize", space)
  expect_identical(nrow(task$top()), 201L)
  utils::capture.output(expect_invisible(shown <- print(task)))
  expect_identical(shown, task)
})
