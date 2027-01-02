#' Plot a learned region
#'
#' @description
#' Shows the region together with the top configurations it was learned from:
#' those inside, and those it leaves out. `plot()` draws and shows the plot,
#' `ggplot2::autoplot()` returns it, so that you can change it. Both need the
#' package ggplot2.
#'
#' @details
#' With one hyperparameter the region is a band, with two it is drawn exactly.
#' With three or more there is one panel per pair.
#'
#' If hyperparameters are hidden (the learner has three or more, or only one of two
#' is shown), outlines and bands are the **shadow** of the region: the values that
#' occur together somewhere in it. A configuration inside all outlines can still be
#' outside the region. Outlines are cut at the bounds of the search space. As with
#' `$bounds`, a shadow can be too large if the region reaches beyond the bounds of
#' a hidden hyperparameter, because it also covers what occurs only there.
#'
#' Axes show the original values, also on log scales.
#'
#' **Adding your own points.** With one or two hyperparameters the plot uses the
#' original values, so layers such as
#' `ggplot2::annotate("point", x = 10, y = 0.1)` work as usual. Integers on a log
#' scale are the exception: the integer `k` is drawn at `k + 0.5`. With three or
#' more hyperparameters the panels use internal positions, and own points cannot be
#' added.
#'
#' **Without region.** For [LearnerSubspaceDensity] the plot shows how often a configuration is
#' drawn, compared with even draws: as shading for two hyperparameters, as a curve for one.
#' Values above 1 are drawn more often. All top runs are shown, because none is left out. If
#' hyperparameters are hidden, the values are averages over them.
#'
#' In plots with several panels, a start of the names that all hyperparameters
#' share, such as `classif.xgboost.`, is named once below the plot.
#'
#' @param object,x A trained [LearnerSubspace].
#' @param task ([TaskSubspace] or `NULL`) If given, its other runs are shown in
#'   grey. It needs the same hyperparameters, `by` column and levels.
#' @param parameters (`character()` or `NULL`) Hyperparameters to show. With
#'   `NULL` all of them, but at most the first 5.
#' @param level (`character(1)`, `logical(1)` or `NULL`) A value of the `by` column. Required
#'   with three or more hyperparameters, otherwise `NULL` shows all values.
#' @param ... For `plot()`, the arguments of `autoplot()`. For `autoplot()`, must
#'   be empty.
#' @return A `ggplot` object. `plot()` returns it invisibly.
#' @seealso [summary.LearnerSubspace] for the region in words.
#' @name autoplot.LearnerSubspace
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
#' learner <- LearnerSubspaceEllipsoid$new()$train(task)
#' if (requireNamespace("ggplot2", quietly = TRUE)) {
#'   plot(learner)
#'   ggplot2::autoplot(learner, task = task) + ggplot2::labs(title = "SVM")
#'   # weighted draws instead of a region
#'   plot(LearnerSubspaceDensity$new()$train(task))
#' }
NULL

#' @rdname autoplot.LearnerSubspace
#' @exportS3Method ggplot2::autoplot
autoplot.LearnerSubspace <- function(object, task = NULL, parameters = NULL, level = NULL, ...) {
  check_unused(...)
  need_ggplot2()
  model <- learner_model(object)
  spec <- model$spec
  ids <- plot_parameters(parameters, spec$ids)
  shown <- plot_levels(level, model, length(ids))
  points <- plot_points(model, task, shown)
  if (length(ids) == 1 && !is.null(model$explore)) {
    plot_curve(model, points, ids, shown)
  } else if (length(ids) == 1) {
    plot_strip(model, points, ids, shown)
  } else {
    plot_pairs(model, points, ids, shown)
  }
}

#' @rdname autoplot.LearnerSubspace
#' @export
plot.LearnerSubspace <- function(x, ...) {
  show_plot(x, ...)
}

show_plot <- function(x, ...) {
  need_ggplot2()
  plot <- ggplot2::autoplot(x, ...)
  print(plot)
  invisible(plot)
}

plot_parameters <- function(parameters, ids) {
  if (is.null(parameters)) {
    if (length(ids) > 5) {
      message(
        "Showing the first 5 of ", length(ids), " hyperparameters. Choose others with `parameters`."
      )
    }
    return(ids[seq_len(min(5, length(ids)))])
  }
  if (!checkmate::test_subset(parameters, ids, empty.ok = FALSE) || anyDuplicated(parameters)) {
    stop(
      "`parameters` must name at least one hyperparameter, each once. Available: ",
      quote_names(ids), ".", call. = FALSE
    )
  }
  # in the order of the search space
  ids[ids %in% parameters]
}

# numbers of the regions to show
plot_levels <- function(level, model, n_parameters) {
  chosen <- chosen_level(model, level)
  if (!is.null(chosen)) {
    return(chosen)
  }
  if (is.null(model$by)) {
    return(1L)
  }
  if (n_parameters >= 3) {
    stop(
      "With three or more hyperparameters, choose one `level` of '", model$by, "': ",
      quote_names(model$levels), ".", call. = FALSE
    )
  }
  seq_along(model$levels)
}

point_kinds <- c("Top run in the region", "Top run left out", "Other run")
# without region
density_kinds <- c("Top run", "Other run")

# All points to draw: their positions `u`, the number of their region and their kind
plot_points <- function(model, task, shown) {
  spec <- model$spec
  top <- lapply(shown, function(i) {
    list(u = model$top[[i]]$u, level = i, kind = ifelse(model$top[[i]]$out, 2L, 1L))
  })
  u <- do.call(rbind, lapply(top, function(x) x$u))
  level <- unlist(lapply(top, function(x) rep(x$level, nrow(x$u))))
  kind <- unlist(lapply(top, function(x) x$kind))

  if (!is.null(task)) {
    check_plot_task(task, model)
    data <- task$data
    other <- to_unit(data, spec, extend = TRUE)
    of <- match_levels(data, model$by, model$levels)
    outside <- rowSums(other < 0 | other > 1) > 0
    if (any(outside & of %in% shown)) {
      message(
        sum(outside & of %in% shown), " run(s) of `task` outside the bounds of the ",
        "search space are not shown."
      )
    }
    # not those that are drawn as top runs already
    key <- function(u, level) do.call(paste, c(list(level), as.data.frame(u)))
    keep <- of %in% shown & !outside
    keep[keep] <- !key(other[keep, , drop = FALSE], of[keep]) %in% key(u, level)
    u <- rbind(other[keep, , drop = FALSE], u)
    level <- c(of[keep], level)
    kind <- c(rep(3L, sum(keep)), kind)
  }
  kind <- if (is.null(model$explore)) {
    factor(point_kinds[kind], point_kinds)
  } else {
    factor(density_kinds[ifelse(kind == 3, 2, 1)], density_kinds)
  }
  list(u = u, level = as.integer(level), kind = kind)
}

check_plot_task <- function(task, model) {
  fail <- function(...) stop("`task` ", ..., call. = FALSE)
  if (!inherits(task, "TaskSubspace")) {
    fail("must be a TaskSubspace or `NULL`. Create one with `as_task_subspace()`.")
  }
  if (!setequal(task$param_names, model$spec$ids)) {
    fail("must have the hyperparameters ", quote_names(model$spec$ids), ", as the learner.")
  }
  if (!identical(task$by, model$by)) {
    fail(
      "must have the same `by` column as the learner: ",
      if (is.null(model$by)) "none." else paste0("'", model$by, "'.")
    )
  }
  if (!all(task$levels %in% model$levels)) {
    fail("has levels without a region. The learner knows ", quote_names(model$levels), ".")
  }
}

# Layers shared by both kinds of region plot. The other runs are many, so they are small
# and faint and the region stays visible. With many panels all points shrink.
point_layer <- function(data, mapping, n_parameters = 2) {
  size <- c(1.6, 1.4, 1.2, 1)[min(max(n_parameters, 2), 5) - 1]
  other <- nrow(data) > 0 && data$kind[1] == "Other run"
  ggplot2::geom_point(
    mapping = mapping, data = data,
    size = if (other) min(0.8, size / 2) else size, alpha = if (other) 0.35 else 1
  )
}

region_scales <- function(shadow) {
  colours <- stats::setNames(
    unname(plot_colours[c("blue", "orange", "grey")]), point_kinds
  )
  # the legend stays readable although some points are small and faint
  points <- ggplot2::guide_legend(order = 2, override.aes = list(size = 1.8, alpha = 1))
  list(
    ggplot2::scale_colour_manual(name = NULL, values = colours, breaks = point_kinds),
    ggplot2::scale_shape_manual(
      name = NULL, values = stats::setNames(c(16, 17, 16), point_kinds), breaks = point_kinds
    ),
    ggplot2::scale_fill_manual(
      name = NULL, values = c(Region = plot_colours[["blue"]]),
      labels = if (shadow) "Shadow of the region" else "Region"
    ),
    ggplot2::guides(
      fill = ggplot2::guide_legend(order = 1), colour = points,
      shape = ggplot2::guide_legend(order = 2)
    )
  )
}

# Like region_scales(), for the shading of a density. `largest` is its highest value.
density_scales <- function(largest = NULL) {
  colours <- stats::setNames(c(plot_text, plot_colours[["grey"]]), density_kinds)
  points <- ggplot2::guide_legend(order = 2, override.aes = list(size = 1.8, alpha = 1))
  list(
    ggplot2::scale_colour_manual(name = NULL, values = colours, breaks = density_kinds),
    ggplot2::scale_shape_manual(
      name = NULL, values = stats::setNames(c(16, 16), density_kinds), breaks = density_kinds
    ),
    if (!is.null(largest)) {
      ggplot2::scale_fill_gradient(
        name = "Times as often\nas even draws", low = "white",
        high = plot_colours[["blue"]], limits = c(0, max(largest, 2)),
        breaks = function(limits) unique(c(1, pretty(limits, 4)[-1]))
      )
    },
    ggplot2::guides(
      fill = ggplot2::guide_colourbar(order = 1), colour = points,
      shape = ggplot2::guide_legend(order = 2)
    )
  )
}

level_factor <- function(i, model) {
  factor(model$levels[i], model$levels)
}

# position of hyperparameter `id` in plots of several pairs, see `shifted_scale()`
shifted <- function(u, id, ids) u + 2 * match(id, ids)

plot_pairs <- function(model, points, ids, shown) {
  spec <- model$spec
  all_ids <- spec$ids
  pairs <- utils::combn(length(ids), 2)
  grid <- length(ids) > 2
  shadow <- length(all_ids) > 2
  weighted <- !is.null(model$explore)
  # strips are as narrow as a panel
  prefix <- if (grid) shared_prefix(ids) else ""
  titles <- stats::setNames(wrap_names(substring(ids, nchar(prefix) + 1), 13), ids)
  logged <- spec$logscale[ids]
  titles[logged] <- paste0(titles[logged], "\n(log scale)")
  name <- function(id) factor(unname(titles[id]), unname(titles))
  # with one panel per level, draw in original values
  position <- function(u, id) if (grid) shifted(u, id, all_ids) else unit_to_axis(u, id, spec)
  panels <- expand.grid(pair = seq_len(ncol(pairs)), level = shown)
  data <- lapply(seq_len(nrow(panels)), function(k) {
    x <- ids[pairs[1, panels$pair[k]]]
    y <- ids[pairs[2, panels$pair[k]]]
    i <- panels$level[k]
    panel <- function(xx, yy, ...) {
      out <- data.frame(x = position(unname(xx), x), y = position(unname(yy), y), ...)
      n <- nrow(out)
      out$px <- rep(name(x), n)
      out$py <- rep(name(y), n)
      if (!is.null(model$by)) out$level <- rep(level_factor(i, model), n)
      out
    }
    outline <- matrix(0, 0, 2)
    if (!weighted) {
      region <- model$regions[[i]]
      outline <- clip_polygon(project_region(region, match(x, all_ids), match(y, all_ids)))
    }
    rows <- points$level == i
    # grid lines and frame of this panel, see below
    lines <- function(id) axis_ticks(id, spec, if (length(ids) > 3) 3 else 5)$at
    out <- list(
      region = panel(outline[, 1], outline[, 2], group = rep(k, nrow(outline))),
      points = panel(points$u[rows, x], points$u[rows, y], kind = points$kind[rows]),
      limits = panel(c(0, 1), c(0, 1))
    )
    if (grid) {
      out$vertical <- panel(lines(x), rep(0, length(lines(x))), yend = position(1, y))
      out$horizontal <- panel(rep(0, length(lines(y))), lines(y), xend = position(1, x))
    }
    if (weighted) {
      n <- if (grid) 60 else 120
      at <- (seq_len(n) - 0.5) / n
      density <- marginal_density(model, i, match(x, all_ids), at, match(y, all_ids), at)
      out$shading <- panel(rep(at, n), rep(at, each = n), density = as.vector(density))
    }
    out
  })
  bind <- function(what) do.call(rbind, lapply(data, function(d) d[[what]]))

  plot <- ggplot2::ggplot(mapping = ggplot2::aes(x = .data$x, y = .data$y)) +
    ggplot2::geom_blank(data = bind("limits"))
  # one layer per panel, because the panels of several pairs have different positions
  for (d in data[weighted]) {
    plot <- plot + ggplot2::geom_raster(ggplot2::aes(fill = .data$density), data = d$shading)
  }
  if (grid) {
    # the theme would also draw a grid in the empty panels above the diagonal
    plot <- plot +
      ggplot2::geom_segment(ggplot2::aes(xend = .data$x, yend = .data$yend),
        data = bind("vertical"), colour = plot_grid, linewidth = 0.3) +
      ggplot2::geom_segment(ggplot2::aes(xend = .data$xend, yend = .data$y),
        data = bind("horizontal"), colour = plot_grid, linewidth = 0.3)
  }
  other <- bind("points")
  plot <- plot +
    point_layer(other[other$kind == "Other run", ],
      ggplot2::aes(colour = .data$kind, shape = .data$kind), length(ids))
  if (!weighted) {
    plot <- plot + ggplot2::geom_polygon(ggplot2::aes(group = .data$group, fill = "Region"),
      data = bind("region"), colour = plot_colours[["blue"]], linewidth = 0.5, alpha = 0.15)
  }
  plot <- plot +
    point_layer(other[other$kind != "Other run", ],
      ggplot2::aes(colour = .data$kind, shape = .data$kind), length(ids)) +
    (if (weighted) density_scales(max(bind("shading")$density)) else region_scales(shadow)) +
    theme_subspace()

  hidden_text <- function(where) {
    if (weighted) {
      return("Shading: how often a pair of values is drawn,\nas an average over the hidden hyperparameters")
    }
    paste0(
      "Outline: shadow of the region on ", where, ".\n",
      "A point inside the outline can still be outside the region"
    )
  }
  if (grid) {
    n <- if (length(ids) > 3) 3 else 5
    plot +
      shifted_scale("x", all_ids, spec, n) +
      shifted_scale("y", all_ids, spec, n) +
      ggplot2::facet_grid(
        rows = ggplot2::vars(.data$py), cols = ggplot2::vars(.data$px),
        scales = "free", switch = "both"
      ) +
      ggplot2::labs(
        x = NULL, y = NULL,
        subtitle = paste0(
          if (!is.null(model$by)) paste0(model$by, ": ", model$levels[shown], ". "),
          hidden_text("each pair of hyperparameters")
        ),
        caption = if (prefix != "") paste0("All names start with \"", prefix, "\"")
      ) +
      ggplot2::theme(
        panel.grid.major = ggplot2::element_blank(), strip.placement = "outside",
        strip.text = ggplot2::element_text(size = 8.5),
        axis.text = ggplot2::element_text(size = 8), panel.spacing = ggplot2::unit(8, "pt")
      )
  } else {
    plot <- plot +
      # narrower panels side by side hold fewer labels
      value_scale("x", ids[1], spec, if (length(shown) > 1) 4 else 5) +
      value_scale("y", ids[2], spec) +
      ggplot2::labs(
        x = axis_title(ids[1], spec), y = axis_title(ids[2], spec),
        subtitle = if (shadow) hidden_text("these two hyperparameters")
      )
    if (!is.null(model$by)) {
      plot <- plot + ggplot2::facet_wrap(ggplot2::vars(.data$level),
        labeller = ggplot2::labeller(level = wrap_names))
    }
    plot
  }
}

# fixed pseudo-random heights, so the user's random numbers are not touched
jitter_height <- function(n) (sin(seq_len(n) * 12.9898) * 43758.5453) %% 1

# The density along one hyperparameter, with the runs below it
plot_curve <- function(model, points, id, shown) {
  spec <- model$spec
  j <- match(id, spec$ids)
  at <- seq(0, 1, length.out = 501)
  curve <- do.call(rbind, lapply(shown, function(i) {
    out <- data.frame(x = unit_to_axis(at, id, spec), density = marginal_density(model, i, j, at))
    if (!is.null(model$by)) out$level <- level_factor(i, model)
    out
  }))
  top <- max(curve$density)
  # a strip below 0
  data <- data.frame(
    x = unit_to_axis(unname(points$u[, j]), id, spec),
    y = -top * (0.04 + 0.16 * jitter_height(length(points$level))), kind = points$kind
  )
  if (!is.null(model$by)) data$level <- level_factor(points$level, model)
  mapping <- ggplot2::aes(x = .data$x, y = .data$y, colour = .data$kind, shape = .data$kind)
  plot <- ggplot2::ggplot() +
    ggplot2::geom_hline(yintercept = 1, linetype = "dashed", colour = plot_text, linewidth = 0.4) +
    ggplot2::geom_ribbon(ggplot2::aes(x = .data$x, ymin = 0, ymax = .data$density),
      data = curve, fill = plot_colours[["blue"]], alpha = 0.15) +
    ggplot2::geom_line(ggplot2::aes(x = .data$x, y = .data$density),
      data = curve, colour = plot_colours[["blue"]], linewidth = 0.7) +
    point_layer(data[data$kind == "Other run", ], mapping) +
    point_layer(data[data$kind != "Other run", ], mapping) +
    density_scales() +
    theme_subspace() +
    value_scale("x", id, spec) +
    ggplot2::scale_y_continuous(breaks = function(limits) {
      breaks <- pretty(c(0, limits[2]), 4)
      breaks[breaks <= limits[2]]
    }) +
    ggplot2::labs(
      x = axis_title(id, spec), y = "Times as often as even draws",
      subtitle = paste0(
        "Dashed line: as often as with even draws",
        if (length(spec$ids) > 1) ". The curve is an average\nover the hidden hyperparameters"
      )
    )
  if (!is.null(model$by)) {
    plot <- plot + ggplot2::facet_wrap(ggplot2::vars(.data$level), ncol = 1,
      labeller = ggplot2::labeller(level = wrap_names))
  }
  plot
}

plot_strip <- function(model, points, id, shown) {
  spec <- model$spec
  j <- match(id, spec$ids)
  shadow <- length(spec$ids) > 1
  band <- do.call(rbind, lapply(shown, function(i) {
    bounds <- region_bounds(model$regions[[i]], clip = TRUE)
    out <- data.frame(
      xmin = unit_to_axis(bounds$lower[[j]], id, spec),
      xmax = unit_to_axis(bounds$upper[[j]], id, spec)
    )
    if (!is.null(model$by)) out$level <- level_factor(i, model)
    out
  }))
  data <- data.frame(
    x = unit_to_axis(unname(points$u[, j]), id, spec),
    y = 0.1 + 0.8 * jitter_height(length(points$level)), kind = points$kind
  )
  if (!is.null(model$by)) data$level <- level_factor(points$level, model)
  mapping <- ggplot2::aes(x = .data$x, y = .data$y, colour = .data$kind, shape = .data$kind)
  plot <- ggplot2::ggplot() +
    ggplot2::geom_blank(ggplot2::aes(x = .data$x, y = .data$y),
      data = data.frame(x = unit_to_axis(c(0, 1), id, spec), y = c(0, 1))) +
    point_layer(data[data$kind == "Other run", ], mapping) +
    ggplot2::geom_rect(
      ggplot2::aes(xmin = .data$xmin, xmax = .data$xmax, ymin = 0, ymax = 1, fill = "Region"),
      data = band, colour = plot_colours[["blue"]], linewidth = 0.5, alpha = 0.15
    ) +
    point_layer(data[data$kind != "Other run", ], mapping) +
    region_scales(shadow) +
    theme_subspace() +
    value_scale("x", id, spec) +
    ggplot2::scale_y_continuous(breaks = NULL) +
    ggplot2::labs(
      x = axis_title(id, spec), y = NULL,
      subtitle = if (shadow) {
        paste0(
          "Band: shadow of the region on this hyperparameter.\n",
          "A value inside it can still be outside the region"
        )
      }
    )
  if (!is.null(model$by)) {
    plot <- plot + ggplot2::facet_wrap(ggplot2::vars(.data$level), ncol = 1,
      labeller = ggplot2::labeller(level = wrap_names))
  }
  plot
}
