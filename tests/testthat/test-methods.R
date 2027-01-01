learners <- function(...) {
  list(
    box = LearnerSubspaceBox$new(...), ellipsoid = LearnerSubspaceEllipsoid$new(...),
    parallelotope = LearnerSubspaceParallelotope$new(...)
  )
}

trained <- lapply(learners(), function(learner) learner$train(benchmark_task()))

test_that("coef has the same structure for all shapes", {
  tables <- lapply(trained, coef)
  for (shape in names(tables)) {
    co <- tables[[shape]]
    expect_identical(names(co), c("level", "shape", "A", "b", "centre"))
    expect_identical(vapply(co, class, ""), vapply(tables$box, class, ""))
    expect_identical(co$level, c("Adam", "RMSprop", "SGD"))
    expect_identical(co$shape, rep(shape, 3))
    expect_identical(dimnames(co$A[[1]]), list(c("z1", "z2"), c("learning_rate", "max_depth")))
    expect_identical(names(co$b[[1]]), c("z1", "z2"))
    expect_identical(names(co$centre[[1]]), c("learning_rate", "max_depth"))
  }
  one <- LearnerSubspaceBox$new()$train(svm_task())
  expect_identical(names(coef(one)), c("shape", "A", "b", "centre"))
})

test_that("membership computed by hand from coef equals predict()", {
  new <- withr::with_seed(1, data.frame(
    learning_rate = 10^runif(500, -5, 0), max_depth = sample(1:20, 500, TRUE),
    optimizer = sample(c("Adam", "RMSprop", "SGD"), 500, TRUE)
  ))
  u <- cbind((log10(new$learning_rate) + 5) / 5, (new$max_depth - 0.5) / 20)
  for (learner in trained) {
    co <- coef(learner)
    norm <- vapply(seq_len(nrow(new)), function(i) {
      row <- match(new$optimizer[i], co$level)
      z <- drop(co$A[[row]] %*% u[i, ] + co$b[[row]])
      if (co$shape[row] == "ellipsoid") sqrt(sum(z^2)) else max(abs(z))
    }, numeric(1))
    clear <- abs(norm - 1) > 1e-4
    expect_identical(learner$predict(new)$inside[clear], norm[clear] < 1)
  }
})

test_that("summary() correlations agree with an even sample of the region", {
  set <- paradox::ps(a = paradox::p_dbl(0, 1), b = paradox::p_dbl(0, 1), c = paradox::p_dbl(0, 1))
  data <- withr::with_seed(2, {
    a <- runif(300, 0.2, 0.8)
    data.frame(a = a, b = a + rnorm(300, 0, 0.05), c = 1 - a + rnorm(300, 0, 0.1))
  })
  data$b <- pmin(pmax(data$b, 0), 1)
  data$c <- pmin(pmax(data$c, 0), 1)
  for (learner in learners()[-1]) {
    learner$train(plain_task(data, set))
    region <- learner_model(learner)$regions[[1]]
    points <- withr::with_seed(3, canonical_to_unit(region, sample_canonical(1e5, 3, region$shape)))
    relations <- summary(learner)$relations
    expect_identical(paste(relations$parameter_1, relations$parameter_2), c("a b", "a c", "b c"))
    expect_equal(relations$correlation, cor(points)[t(utils::combn(3, 2))], tolerance = 0.01)
  }
})

test_that("summary() counts per level and has no relations for a box", {
  for (learner in trained) {
    s <- summary(learner)
    expect_identical(names(s$regions), c("level", "n_top", "n_outliers", "outlier_weight", "volume"))
    expect_identical(sum(s$regions$n_top), learner_model(learner)$n_top)
    expect_identical(sum(s$regions$n_outliers), nrow(learner$outliers))
    expect_identical(nrow(s$relations), if (s$learner == "LearnerSubspaceBox") 0L else 3L)
    expect_identical(names(s$relations), c("level", "parameter_1", "parameter_2", "correlation"))
  }
  expect_output(print(summary(trained$ellipsoid)), "if learning_rate is higher")
})

test_that("print() of a summary words weak relations, limits their number and warns", {
  expect_match(describe_relation("a", "b", -0.62), "a and b: -0.62 (if a is higher, good values of b are lower)",
    fixed = TRUE)
  expect_match(describe_relation("a", "b", 0.05), "hardly related")
  expect_match(describe_relation("a", "b", 0.3), "if a is higher, good values of b tend to be higher")
  expect_match(describe_relation("a", "b", 0.15), "hardly related")
  expect_match(describe_relation("a", "b", -0.45), "tend to be lower")
  expect_match(describe_relation("a", "b", 0.55), "are higher")
  s <- summary(trained$ellipsoid)
  s$relations <- s$relations[rep(1:3, 5), ]
  s$regions$volume <- c(0.9, 0.1, 0.1)
  text <- capture.output(print(s))
  expect_identical(sum(grepl("^  \\[", text)), 10L)
  expect_match(text, "resample_subspace", all = FALSE)
  expect_match(describe_relation("a", "b", -0.001), "a and b: 0.00 (hardly related)", fixed = TRUE)
})

test_that("summary() says when a region rests on few configurations", {
  set <- paradox::ps(a = paradox::p_dbl(0, 1), b = paradox::p_dbl(0, 1))
  learner <- LearnerSubspaceBox$new()$train(
    plain_task(data.frame(a = c(0.1, 0.5, 0.9), b = c(0.2, 0.4, 0.3)), set)
  )
  expect_output(print(summary(learner)), "Only 3 top configurations, so this is uncertain.",
    fixed = TRUE)
  expect_false(any(grepl("uncertain", capture.output(print(summary(trained$box))))))
})

test_that("learners saved by older versions still work", {
  old <- LearnerSubspaceBox$new()$train(benchmark_task())
  old$.__enclos_env__$private$.model[c("n_top_level", "top")] <- NULL
  expect_identical(summary(old)$regions$n_top, rep(NA_integer_, 3))
  expect_output(print(summary(old)), "NA")
  one <- LearnerSubspaceBox$new()$train(svm_task())
  total <- learner_model(one)$n_top
  one$.__enclos_env__$private$.model[c("n_top_level", "top")] <- NULL
  expect_identical(summary(one)$regions$n_top, total)
})

test_that("coef() and summary() need a trained learner", {
  expect_error(coef(LearnerSubspaceBox$new()), "not trained")
  expect_error(summary(LearnerSubspaceBox$new()), "not trained")
})
