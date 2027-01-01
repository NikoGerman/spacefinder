# Is it worth drawing more often where past runs were good, instead of evenly across the
# region (ROADMAP iteration 11)? Uses the same data sets as data-raw/validation.R, each
# left out once, and the default settings. Run from the package root with the installed
# package; takes a few minutes on two cores and writes data-raw/density_study.csv.gz.
#
# The past runs were drawn evenly over the search space. Runs in the region, drawn again
# with a probability proportional to a density, are therefore a sample of this density.
#
# Rule, fixed before the first run: densities are built only if, with 5 and with 20
# configurations, the mean gain over even sampling is clearly above 0 (95% interval) and
# no algorithm gets worse on average.
lines <- readLines("data-raw/validation.R")
eval(parse(text = lines[seq_len(grep("^settings <- expand.grid", lines) - 1)]))
internal <- function(name) getFromNamespace(name, "spacefinder")
prepare <- internal("prepare_resample")
top_unit <- internal("top_unit")
contains <- internal("region_contains")
n_evals <- c(5, 10, 20, 50)

# like normalised_regret(), but run i is drawn with probability w[i]
weighted_regret <- function(y, w, all) {
  o <- order(y)
  share <- pmin(cumsum(w[o]) / sum(w), 1)
  best <- vapply(n_evals, function(k) sum(y[o] * diff(c(0, share^k))), numeric(1))
  (max(all) - best) / (max(all) - median(all))
}

# Beta distribution with the weighted mean and variance of x in [0, 1]
fit_beta <- function(x, w) {
  w <- w / sum(w)
  m <- min(max(sum(w * x), 0.01), 0.99)
  v <- min(max(sum(w * (x - m)^2), 1e-4), 0.95 * m * (1 - m))
  (m * (1 - m) / v - 1) * c(m, 1 - m)
}
inner <- function(x) pmin(pmax(x, 1e-3), 1 - 1e-3)

# density at `at` (rows), fitted on `top`, both in the canonical shape: a Beta per axis,
# or for the ellipsoid a Beta on r^p with an even direction
beta_density <- function(top, w, at, shape) {
  if (shape == "ellipsoid") {
    r <- function(z) inner(matrix(rowSums(z^2)^(ncol(z) / 2)))
    top <- r(top)
    at <- r(at)
  } else {
    top <- inner((top + 1) / 2)
    at <- inner((at + 1) / 2)
  }
  density <- 1
  for (j in seq_len(ncol(top))) {
    ab <- fit_beta(top[, j], w)
    density <- density * dbeta(at[, j], ab[1], ab[2])
  }
  density
}

# a smooth density around the top configurations, in u
kernel_density <- function(top, w, at) {
  w <- w / sum(w)
  size <- 1 / sum(w^2)
  width <- apply(top, 2, function(x) max(sqrt(sum(w * (x - sum(w * x))^2)), 0.01)) *
    size^(-1 / (ncol(top) + 4))
  log_k <- matrix(log(w), nrow(at), nrow(top), byrow = TRUE)
  for (j in seq_len(ncol(top))) {
    # the kernel is cut off at the bounds
    mass <- pnorm(1, top[, j], width[j]) - pnorm(0, top[, j], width[j])
    log_k <- log_k - outer(at[, j], top[, j], "-")^2 / (2 * width[j]^2) -
      rep(log(mass), each = nrow(at))
  }
  rowSums(exp(log_k))
}

mix <- function(f) 0.5 / length(f) + 0.5 * f / sum(f)

held_out <- function(prep, k, class) {
  train <- prep$training[[k]]
  learner <- class$new()$train(train)
  region <- internal("learner_model")(learner)$regions[[1]]
  top <- top_unit(train, learner$param_set$values$top_frac)[[1]]
  kept <- contains(region, top$u)
  # the best run of each task counts most
  score <- train$data[[train$target]][top$rows]
  by_task <- train$data[["task"]][top$rows]
  position <- ave(-score, by_task, FUN = function(x) rank(x, ties.method = "average"))
  number <- ave(score, by_task, FUN = length)
  rank_weight <- top$weight * (log(number + 0.5) - log(position))

  rows <- prep$groups[[k]]$rows
  u <- prep$u[rows, , drop = FALSE]
  y <- prep$score[rows]
  inside <- contains(region, u)
  # the map u -> z of the region
  canonical <- function(u) sweep(u %*% t(region$A), 2, region$b, "+")
  z <- canonical(u[inside, , drop = FALSE])
  top_z <- canonical(top$u[kept, , drop = FALSE])
  ui <- u[inside, , drop = FALSE]
  beta <- beta_density(top_z, top$weight[kept], z, region$shape)
  ranked <- beta_density(top_z, rank_weight[kept], z, region$shape)
  kernel <- kernel_density(top$u, top$weight, ui)
  kernel_ranked <- kernel_density(top$u, rank_weight, ui)
  weights <- list(
    even = rep(1, sum(inside)), beta = beta, beta_rank = ranked, beta_half = mix(beta),
    beta_rank_half = mix(ranked), kernel = kernel, kernel_rank = kernel_ranked,
    kernel_half = mix(kernel), kernel_rank_half = mix(kernel_ranked)
  )
  out <- rbindlist(lapply(names(weights), function(name) {
    w <- weights[[name]]
    data.table(density = name, n_evals = n_evals, regret = weighted_regret(y[inside], w, y),
      size = sum(w)^2 / sum(w^2))
  }))
  everywhere <- kernel_density(top$u, top$weight, u)
  rbind(out,
    data.table(density = "kernel_no_region", n_evals = n_evals,
      regret = weighted_regret(y, everywhere, y), size = sum(everywhere)^2 / sum(everywhere^2)),
    data.table(density = "full_space", n_evals = n_evals,
      regret = weighted_regret(y, rep(1, length(y)), y), size = length(y))
  )[, task := prep$names[k]][]
}

study <- rbindlist(lapply(names(spaces), function(name) {
  prep <- prepare(past_runs(name), NULL)
  rbindlist(lapply(c("Box", "Ellipsoid", "Parallelotope"), function(shape) {
    class <- getExportedValue("spacefinder", paste0("LearnerSubspace", shape))
    parts <- parallel::mclapply(seq_along(prep$names), function(k) held_out(prep, k, class),
      mc.cores = 2)
    stopifnot(vapply(parts, is.data.table, logical(1)))
    rbindlist(parts)[, `:=`(algorithm = name, shape = shape)][]
  }))
}))
study[, `:=`(regret = signif(regret, 5), size = round(size, 1))]
fwrite(study, "data-raw/density_study.csv.gz")
