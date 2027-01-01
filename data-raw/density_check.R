# A second look at densities, on algorithms that data-raw/density_study.R did not use.
# The review of that study found, after trying about 60 variants, that one looked useful:
# a smaller region with a Beta density mixed half and half with even draws. Variants
# found like this need new data. Run like density_study.R; prints the result.
#
# Fixed before the first run, for a Box with top_frac = max_outlier_frac = 0.05:
# 1. `beta_rank_half` against even draws in the same region. Passes if the 95% interval of
#    the mean gain is above 0 with 5 and with 20 configurations, and if no algorithm
#    loses more than 0.002 on average.
# 2. Even draws in this region against even draws in the one with the defaults (0.1, 0.1).
lines <- readLines("data-raw/density_study.R")
eval(parse(text = lines[seq_len(grep("^study <- rbindlist", lines) - 1)]))

# Only the absolute `mtry` is known. The bot drew it as a share of the number of
# features, which is close to the largest `mtry` of each data set.
runs[algorithm == "ranger", mtry := as.character(
  as.numeric(mtry) / max(as.numeric(mtry))), by = task]
spaces <- list(
  rpart = paradox::ps(
    cp = paradox::p_dbl(0, 1), maxdepth = paradox::p_int(1, 30),
    minbucket = paradox::p_int(1, 60), minsplit = paradox::p_int(1, 60)
  ),
  ranger = paradox::ps(
    num.trees = paradox::p_int(1, 2000), sample.fraction = paradox::p_dbl(0.1, 1),
    mtry = paradox::p_dbl(0, 1)
  ),
  kknn = paradox::ps(k = paradox::p_int(1, 30)),
  svm_poly = paradox::ps(cost = p_log(-10, 10), degree = paradox::p_int(2, 5))
)
wanted <- list(
  rpart = quote(algorithm == "rpart"), ranger = quote(algorithm == "ranger"),
  kknn = quote(algorithm == "kknn"),
  svm_poly = quote(algorithm == "svm" & kernel == "polynomial")
)
strict <- list(new = function() {
  LearnerSubspaceBox$new(top_frac = 0.05, max_outlier_frac = 0.05)
})

check <- rbindlist(lapply(names(spaces), function(name) {
  prep <- prepare(past_runs(name), NULL)
  run <- function(class) {
    parts <- parallel::mclapply(seq_along(prep$names), function(k) held_out(prep, k, class),
      mc.cores = 2)
    stopifnot(vapply(parts, is.data.table, logical(1)))
    rbindlist(parts)
  }
  out <- run(strict)
  default <- run(LearnerSubspaceBox)[density == "even", ]
  out <- rbind(out, default[, density := "even_default"])
  out[, algorithm := name][]
}))
check[, `:=`(regret = signif(regret, 5), size = round(size, 1))]
fwrite(check, "data-raw/density_check.csv.gz")

compare <- function(new, old) {
  wide <- dcast(check[density %in% c(new, old), ], algorithm + task + n_evals ~ density,
    value.var = "regret")
  wide[, gain := get(old) - get(new)]
  set.seed(1)
  wide[, {
    boot <- replicate(4000, mean(tapply(gain, algorithm, function(x) {
      mean(x[sample.int(length(x), replace = TRUE)])
    })))
    each <- tapply(gain, algorithm, mean)
    c(list(gain = mean(each), lower = quantile(boot, 0.025), upper = quantile(boot, 0.975),
      better = mean(gain > 0), worse = mean(gain < 0)), as.list(each))
  }, by = n_evals]
}
options(width = 150)
print(check[n_evals == 5 & density == "even", .(data_sets = .N), by = algorithm])
print(dcast(check[density %in% c("full_space", "even_default", "even", "beta_rank_half"),
  .(regret = mean(regret)), by = .(algorithm, density, n_evals)],
  algorithm + n_evals ~ density, value.var = "regret"), digits = 2)
cat("\n1. density against even draws, small region\n")
print(compare("beta_rank_half", "even"), digits = 2)
cat("\n2. small region against the defaults, even draws\n")
print(compare("even", "even_default"), digits = 2)
