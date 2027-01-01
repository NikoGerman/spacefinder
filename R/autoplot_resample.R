#' Plot the results of validation and tuning
#'
#' @description
#' For [resample_subspace()]: one row per held-out task, with the regret in the
#' whole search space (grey) and in the learned region (blue). Tasks are sorted by
#' the gain, the largest at the top.
#'
#' For [tune_subspace()]: `type = "gain"` shows the median gain of each
#' combination with its 95% interval, the best combination at the top (they are
#' ordered by mean regret, as in the results). `type = "coverage"` shows how large
#' the regions are and how many good configurations of held-out tasks they
#' contain.
#'
#' `plot()` draws and shows the plot, `ggplot2::autoplot()` returns it. Both need
#' the package ggplot2.
#'
#' @param object,x A result of `resample_subspace()` or `tune_subspace()`.
#' @param n_evals (`integer()` or `NULL`) Which numbers of evaluations to show,
#'   each in its own panel. With `NULL`, all of the results.
#' @param type (`character(1)`) `"gain"` or `"coverage"`.
#' @param ... For `plot()`, the arguments of `autoplot()`. Otherwise ignored.
#' @return A `ggplot` object. `plot()` returns it invisibly.
#' @seealso [resample_subspace()] and [tune_subspace()], which give the results.
#' @name autoplot.ResampleSubspace
#' @examples
#' task <- as_task_subspace(
#'   svm_runs,
#'   target = "auc",
#'   direction = "maximize",
#'   param_set = paradox::ps(
#'     cost = paradox::p_dbl(2^-10, 2^10, logscale = TRUE),
#'     gamma = paradox::p_dbl(2^-10, 2^10, logscale = TRUE)
#'   ),
#'   task_col = "task"
#' )
#' set.seed(1)
#' res <- resample_subspace(task, LearnerSubspaceBox$new(), folds = 4)
#' tuned <- tune_subspace(task, LearnerSubspaceBox$new(),
#'   max_outlier_frac = c(0.1, 0.2), folds = 4)
#' if (requireNamespace("ggplot2", quietly = TRUE)) {
#'   plot(res)
#'   plot(tuned)
#'   plot(tuned, type = "coverage")
#' }
NULL

#' @rdname autoplot.ResampleSubspace
#' @exportS3Method ggplot2::autoplot
autoplot.ResampleSubspace <- function(object, n_evals = NULL, ...) {
  need_ggplot2()
  results <- object$results
  available <- sort(unique(results$n_evals))
  if (is.null(n_evals)) {
    n_evals <- available
  } else if (!checkmate::test_subset(n_evals, available, empty.ok = FALSE)) {
    stop("`n_evals` must be among those of the results: ", toString(available), ".", call. = FALSE)
  }
  rows <- results$n_evals %in% n_evals
  results <- results[rows, ]
  # the column of `by` stands between `task` and `n_evals`
  by <- setdiff(names(results), c(result_columns, "task"))
  known <- !is.na(results$gain)
  missing_tasks <- length(unique(results$task[!known]))
  data <- data.frame(
    task = results$task, regret = results$regret, full = results$regret_full,
    gain = results$gain,
    evals = factor(results$n_evals, sort(unique(n_evals)),
      paste(sort(unique(n_evals)), ifelse(sort(unique(n_evals)) == 1, "evaluation", "evaluations")))
  )
  if (length(by) > 0) data$level <- results[[by]]
  data <- data[known, ]
  if (nrow(data) == 0) {
    stop("No task has an estimate, so there is nothing to plot.", call. = FALSE)
  }
  # the same order in all panels; the last level is drawn at the top
  gain <- vapply(split(data$gain, data$task), mean, numeric(1))
  data$task <- factor(data$task, names(sort(gain)))
  kinds <- c("Whole search space", "Region")
  points <- rbind(
    data.frame(data, value = data$full, where = kinds[1]),
    data.frame(data, value = data$regret, where = kinds[2])
  )
  plot <- ggplot2::ggplot(data, ggplot2::aes(y = .data$task)) +
    ggplot2::geom_segment(
      ggplot2::aes(x = .data$full, xend = .data$regret, yend = .data$task),
      colour = plot_colours[["grey"]], linewidth = 0.4
    ) +
    ggplot2::geom_point(
      ggplot2::aes(x = .data$value, colour = .data$where, shape = .data$where),
      data = points, size = 1.8
    ) +
    ggplot2::scale_colour_manual(
      name = NULL, breaks = kinds,
      values = stats::setNames(unname(plot_colours[c("grey", "blue")]), kinds)
    ) +
    ggplot2::scale_shape_manual(name = NULL, breaks = kinds, values = stats::setNames(c(16, 16), kinds)) +
    theme_subspace() +
    ggplot2::theme(
      axis.text.y = ggplot2::element_text(size = 7),
      panel.spacing = ggplot2::unit(12, "pt"),
      plot.title.position = "plot", plot.caption.position = "plot"
    ) +
    ggplot2::labs(
      x = "Regret (0 = best known result, 1 = median configuration)", y = NULL,
      caption = if (missing_tasks > 0) {
        paste0(
          missing_tasks, if (missing_tasks == 1) " task" else " tasks",
          " without an estimate", if (length(by) > 0) " (for some values)", " not shown."
        )
      }
    )
  if (length(by) > 0) {
    plot + ggplot2::facet_grid(rows = ggplot2::vars(.data$level), cols = ggplot2::vars(.data$evals),
      scales = "free_y", space = "free_y",
      labeller = ggplot2::labeller(level = wrap_names))
  } else {
    plot + ggplot2::facet_wrap(ggplot2::vars(.data$evals), nrow = 1)
  }
}

#' @rdname autoplot.ResampleSubspace
#' @export
plot.ResampleSubspace <- function(x, ...) {
  show_plot(x, ...)
}

#' @rdname autoplot.ResampleSubspace
#' @exportS3Method ggplot2::autoplot
autoplot.TuneSubspace <- function(object, type = c("gain", "coverage"), ...) {
  need_ggplot2()
  if (identical(type, c("gain", "coverage"))) type <- "gain"
  if (!checkmate::test_choice(type, c("gain", "coverage"))) {
    stop("`type` must be \"gain\" or \"coverage\".", call. = FALSE)
  }
  if (type == "gain") plot_gain(object$results) else plot_coverage(object)
}

#' @rdname autoplot.ResampleSubspace
#' @export
plot.TuneSubspace <- function(x, ...) {
  show_plot(x, ...)
}

# "Box, top_frac 0.1, outliers 0.2", with the settings that vary
combination_labels <- function(results) {
  labels <- results$shape
  words <- c(top_frac = "top_frac", max_outlier_frac = "outliers", density = "density")
  for (column in names(words)) {
    if (length(unique(results[[column]])) > 1) {
      labels <- paste0(labels, ", ", words[[column]], " ", results[[column]])
    }
  }
  labels
}

plot_gain <- function(results) {
  labels <- combination_labels(results)
  n <- nrow(results)
  if (n > 15) {
    message("Showing the best 15 of ", n, " combinations.")
    n <- 15
  }
  top <- seq_len(n)
  data <- data.frame(
    label = factor(labels[top], rev(labels[top])), gain = results$median_gain[top],
    lower = results$gain_lower[top], upper = results$gain_upper[top]
  )
  ggplot2::ggplot(data, ggplot2::aes(y = .data$label)) +
    ggplot2::geom_vline(xintercept = 0, linetype = "dashed", colour = plot_text, linewidth = 0.4) +
    ggplot2::geom_segment(
      ggplot2::aes(x = .data$lower, xend = .data$upper, yend = .data$label),
      data = data[!is.na(data$lower), ], colour = plot_colours[["blue"]], linewidth = 0.6
    ) +
    ggplot2::geom_point(ggplot2::aes(x = .data$gain), colour = plot_colours[["blue"]], size = 2.2) +
    # above the highest row
    ggplot2::annotate("text", x = 0, y = n + 0.7, label = "no gain", size = 3, colour = plot_text,
      hjust = -0.1) +
    ggplot2::scale_y_discrete(expand = ggplot2::expansion(add = c(0.6, 1.1))) +
    theme_subspace() +
    ggplot2::theme(plot.title.position = "plot") +
    ggplot2::labs(
      x = "Median gain in regret over the whole search space", y = NULL,
      subtitle = paste0(
        "Ordered by mean regret, best on top",
        if (any(!is.na(data$lower))) ". Lines: 95% intervals"
      )
    )
}

plot_coverage <- function(object) {
  results <- object$results
  # results of older versions have no `kinds`
  kind <- if (!is.null(object$kinds)) {
    unname(object$kinds[results$shape])
  } else {
    sub(" .*", "", results$shape)
  }
  known <- c(Box = "blue", Ellipsoid = "orange", Parallelotope = "aqua")
  other <- setdiff(unique(kind), names(known))
  kinds <- c(names(known), other)
  colours <- stats::setNames(
    c(unname(plot_colours[known]), rep(plot_colours[["grey"]], length(other))), kinds
  )
  shapes <- stats::setNames(c(16, 17, 15, rep(18, length(other))), kinds)
  data <- data.frame(
    volume = 100 * results$volume, coverage = 100 * results$coverage,
    kind = factor(kind, kinds)
  )
  best <- data[1, ]
  ggplot2::ggplot(data, ggplot2::aes(x = .data$volume, y = .data$coverage)) +
    ggplot2::geom_point(ggplot2::aes(colour = .data$kind, shape = .data$kind), size = 2.5) +
    ggplot2::geom_point(data = best, shape = 21, size = 6, colour = plot_text, stroke = 0.7) +
    ggplot2::geom_text(data = best, label = "best", vjust = -1.3, size = 3.2, colour = plot_text) +
    ggplot2::scale_colour_manual(name = NULL, values = colours) +
    ggplot2::scale_shape_manual(name = NULL, values = shapes) +
    ggplot2::scale_x_continuous(expand = ggplot2::expansion(mult = 0.1),
      labels = function(x) paste0(x, "%")) +
    ggplot2::scale_y_continuous(expand = ggplot2::expansion(mult = c(0.08, 0.15)),
      labels = function(x) paste0(x, "%")) +
    theme_subspace() +
    ggplot2::labs(
      x = "Volume (share of the search space)", y = "Coverage of held-out top configurations",
      subtitle = "A small volume with a high coverage is good. Ring: smallest mean regret"
    )
}
