# Axes of the plots. Everything is drawn in u and labelled with the original values.

#' Where to put the labels of one hyperparameter, and what to write
#'
#' @param id Name of the hyperparameter.
#' @param spec Result of `scaling_spec()`.
#' @param n Roughly the largest number of labels.
#' @return A list with the positions `at` in `u`, the `values` on the original
#'   scale, their `labels` (character, or an expression for powers) and the `base`
#'   of a log axis (`NULL` for a linear one).
#' @noRd
axis_ticks <- function(id, spec, n = 5) {
  lower <- spec$original_lower[[id]]
  upper <- spec$original_upper[[id]]
  # rounding errors are small compared with the range, not in absolute terms
  slack <- 1e-8 * (upper - lower)
  logarithmic <- spec$logscale[[id]]
  base <- NULL
  values <- NULL
  powers <- FALSE
  if (logarithmic) {
    # powers of 2 if the bounds are given as such or close together, otherwise of 10
    is_power <- function(x, base) x > 0 && abs(log(x, base) - round(log(x, base))) < 1e-8
    twos <- is_power(lower, 2) && is_power(upper, 2) && !(is_power(lower, 10) && is_power(upper, 10))
    # integers may start at 0, which has no logarithm
    from <- if (spec$integer[[id]]) max(lower, 0.5) else lower
    base <- if (twos || upper / from < 100) 2 else 10
    first <- ceiling(log(from, base) - 1e-8)
    last <- floor(log(upper, base) + 1e-8)
    if (spec$integer[[id]]) first <- max(first, 0)
    if (last > first) {
      step <- max(1, ceiling((last - first) / (n - 1)))
      exponent <- seq(first + ((last - first) %% step) %/% 2, last, by = step)
      values <- base^exponent
      powers <- !spec$integer[[id]] && any(values < 0.01 | values >= 1e4)
    }
  }
  if (is.null(values)) {
    values <- pretty(c(lower, upper), n = n - 1)
    if (spec$integer[[id]]) values <- unique(round(values))
    values <- values[values >= lower - slack & values <= upper + slack]
    values[abs(values) < slack] <- 0
    if (length(values) < 2) values <- c(lower, upper)
  }
  at <- column_to_unit(values, id, spec, extend = TRUE)
  labels <- if (powers) {
    parse(text = paste0(base, "^", round(log(values, base))))
  } else {
    number_labels(values)
  }
  list(at = at, values = values, labels = labels, base = base)
}

# As few digits as possible, but enough that each label is close to its value
# compared with the distance between the labels, and no two are alike
number_labels <- function(values) {
  largest <- max(abs(values))
  smallest <- min(abs(values[values != 0]), Inf)
  scientific <- largest >= 1e5 || smallest < 1e-4
  gap <- min(diff(sort(values)), Inf)
  for (digits in 3:17) {
    labels <- vapply(values, format, "", digits = digits, scientific = scientific, trim = TRUE)
    if (!anyDuplicated(labels) && all(abs(as.numeric(labels) - values) <= 0.01 * gap)) break
  }
  labels
}

# The value on the axis that belongs to a position in `u`. For integers on a log
# scale it is k + 0.5 for the integer k, where its cell is.
unit_to_axis <- function(u, id, spec) {
  x <- spec$lower[[id]] + u * (spec$upper[[id]] - spec$lower[[id]])
  unname(if (spec$logscale[[id]]) exp(x) else x)
}

# A scale in original values, for plots of one or two hyperparameters: own layers
# can be added in their own units
value_scale <- function(aesthetic, id, spec, n = 5) {
  ticks <- axis_ticks(id, spec, n)
  scale <- if (aesthetic == "x") ggplot2::scale_x_continuous else ggplot2::scale_y_continuous
  transform <- if (!spec$logscale[[id]]) {
    "identity"
  } else if (ticks$base == 2) {
    "log2"
  } else {
    "log10"
  }
  scale(
    transform = transform, breaks = unit_to_axis(ticks$at, id, spec), labels = ticks$labels,
    expand = ggplot2::expansion(mult = 0.04)
  )
}

# For panels of three or more hyperparameters. ggplot2 calls `breaks` and `labels`
# for each panel of a facet without saying which hyperparameter it shows. So
# hyperparameter number j is drawn at u + 2 j, and the limits of a panel tell which
# one it is. Limits widened by foreign values fit none and get no labels.
shifted_scale <- function(aesthetic, ids, spec, n, ...) {
  which_one <- function(limits) {
    j <- floor(mean(limits) / 2)
    if (all(is.finite(limits)) && j >= 1 && j <= length(ids) &&
      min(limits) >= 2 * j - 0.1 && max(limits) <= 2 * j + 1.1) j
  }
  scale <- if (aesthetic == "x") ggplot2::scale_x_continuous else ggplot2::scale_y_continuous
  scale(
    breaks = function(limits) {
      j <- which_one(limits)
      if (is.null(j)) numeric() else 2 * j + axis_ticks(ids[j], spec, n)$at
    },
    labels = function(breaks) {
      breaks <- breaks[!is.na(breaks)]
      j <- if (length(breaks) > 0) which_one(range(breaks))
      if (is.null(j)) character(length(breaks)) else axis_ticks(ids[j], spec, n)$labels
    },
    expand = ggplot2::expansion(mult = 0.04), ...
  )
}

# The longest start up to a "." that all names share, or ""
shared_prefix <- function(ids) {
  parts <- strsplit(ids, ".", fixed = TRUE)
  shared <- ""
  for (k in seq_len(min(lengths(parts)) - 1)) {
    start <- unique(vapply(parts, function(x) paste0(x[1:k], ".", collapse = ""), ""))
    if (length(start) > 1) break
    shared <- start
  }
  if (length(ids) < 2 || any(nchar(ids) == nchar(shared))) "" else shared
}

# Break names for the strips after ".", "_" or a space
wrap_names <- function(x, width = 16) {
  vapply(as.character(x), function(name) {
    parts <- regmatches(name, gregexpr("[^._ ]*[._ ]|[^._ ]+$", name))[[1]]
    lines <- character()
    for (part in parts) {
      last <- length(lines)
      if (last > 0 && nchar(lines[last]) + nchar(part) <= width) {
        lines[last] <- paste0(lines[last], part)
      } else {
        lines <- c(lines, part)
      }
    }
    paste(trimws(lines), collapse = "\n")
  }, character(1), USE.NAMES = FALSE)
}

axis_title <- function(id, spec) {
  paste0(id, if (spec$logscale[[id]]) " (log scale)")
}
