# Builds data/benchmark_data.rda: simulated tuning runs with known good areas.
# Run from the package root. Needs data.table.
#
# Positions are given on the unit scale: 0 to 1 is learning_rate 1e-5 to 1 (log
# scale), and max_depth k from 1 to 20 sits at (k - 0.5) / 20.
library(data.table)

rotate <- function(degrees) {
  a <- degrees * pi / 180
  matrix(c(cos(a), sin(a), -sin(a), cos(a)), 2)
}

# distance from the centre of an area, scaled to 1 on its boundary
distance <- list(
  # box: learning_rate from 1e-4 to 1e-2, max_depth from 5 to 12
  Adam = function(u) pmax(abs(u[, 1] - 0.4), abs(u[, 2] - 0.4)) / 0.2,
  # tilted ellipse with semi-axes 0.42 and 0.12
  SGD = function(u) {
    z <- (u - 0.5) %*% rotate(45)
    sqrt((z[, 1] / 0.42)^2 + (z[, 2] / 0.12)^2)
  },
  # two separate discs with radius 0.16
  RMSprop = function(u) {
    pmin(sqrt(rowSums((u - 0.25)^2)), sqrt(rowSums((u - 0.75)^2))) / 0.16
  }
)

set.seed(1)
tasks <- data.table(
  task = sprintf("task%02d", 1:10),
  best = seq(0.95, 0.72, length.out = 10)[sample(10)], # some tasks are harder
  runs = sample(seq(80, 200, length.out = 10))
)

benchmark_data <- rbindlist(lapply(seq_len(nrow(tasks)), function(i) {
  rbindlist(lapply(names(distance), function(optimizer) {
    n <- round(tasks$runs[i])
    depth <- sample(20, n, replace = TRUE)
    u <- cbind(runif(n), (depth - 0.5) / 20)
    d <- distance[[optimizer]](u)
    good <- d <= 1
    # constant inside the good area, falling towards 0.5 outside
    range <- tasks$best[i] - 0.5
    auc <- 0.5 + range * ifelse(good, 1, 0.85 * exp(-1.5 * (d - 1)))
    # a few runs far away look as good as the best by chance
    lucky <- !good & d > 1.5 & runif(n) < 0.008
    auc[lucky] <- tasks$best[i]
    data.table(
      task = tasks$task[i],
      optimizer = optimizer,
      learning_rate = signif(10^(-5 + 5 * u[, 1]), 5),
      max_depth = depth,
      auc = round(pmin(auc + rnorm(n, sd = 0.03 * range), 1), 4),
      good = good
    )
  }))
}))

save(benchmark_data, file = "data/benchmark_data.rda", compress = "xz", version = 3)
