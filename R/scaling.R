# Scaling between hyperparameters and the unit cube.
#
# original: values a learner receives, e.g. learning_rate = 0.01
# internal: paradox's scale, on which log-scale parameters are logged
# u:        internal scale normalised to [0, 1]
#
# Every integer owns a cell of the internal scale, and data are encoded inside
# their cell, so uniform u gives the same distribution as paradox's samplers.
#
#                         range                                   k encoded as
# p_int()                 [lower - 0.5, upper + 0.5]              k
# p_int(logscale = TRUE)  [log(max(lower, 0.5)), log(upper + 1)]  log(k + 0.5)
#
# The first range is half a unit wider than the bounds in the ParamSet. The
# second is paradox's own: it stores these parameters as doubles and truncates
# exp(x). log(k) would not do, because exp(log(k)) can be just below k.
# 0 on a log scale is the one value on the edge of its cell, at u = 0.

quote_names <- function(x) paste0("'", x, "'", collapse = ", ")

#' Check that a ParamSet can be scaled to the unit cube
#'
#' @param param_set (`ParamSet`) Bounded `p_dbl()` and `p_int()` parameters,
#'   optionally with `logscale = TRUE`.
#' @return `param_set`, invisibly. Anything unsupported is an error.
#' @noRd
assert_scalable_space <- function(param_set) {
  paradox::assert_param_set(param_set)
  if (param_set$is_empty) {
    stop("`param_set` has no parameters. Add at least one `p_dbl()` or `p_int()`.", call. = FALSE)
  }
  ids <- param_set$ids()
  reject <- function(bad, what, hint) {
    if (any(bad)) {
      stop(what, " in `param_set`: ", quote_names(ids[bad]), ". ", hint, call. = FALSE)
    }
  }
  reject(
    ids %in% names(param_set$values),
    "Parameter(s) with a set value",
    paste(
      "A search space must leave all values open. Clear them with `param_set$values <- list()`,",
      "or pass `param_set$search_space()` if they are `to_tune()` tokens."
    )
  )
  reject(
    !param_set$class[ids] %in% c("ParamDbl", "ParamInt"),
    "Non-numeric parameter(s)", "Only `p_dbl()` and `p_int()` are supported; remove the others."
  )
  reject(
    !param_set$is_bounded[ids] | !is.finite(param_set$upper[ids] - param_set$lower[ids]),
    "Unbounded parameter(s)", "Set finite lower and upper bounds."
  )
  reject(
    param_set$has_trafo_param[ids] & !param_set$is_logscale[ids],
    "Custom `trafo`", "Only `logscale = TRUE` is supported; use it or remove the `trafo`."
  )
  if (param_set$has_extra_trafo) {
    stop("`param_set` has an `.extra_trafo`, which is not supported. Remove it.", call. = FALSE)
  }
  if (param_set$has_constraint) {
    stop("`param_set` has a `.constraint`, which is not supported. Remove it.", call. = FALSE)
  }
  reject(
    ids %in% param_set$deps$id,
    "Dependent parameter(s)", "Dependencies are not supported; remove `depends`."
  )
  # compared on the original scale: p_int(5, 5, logscale = TRUE) has two
  # different internal bounds
  reject(
    unlist(original_bound(param_set, "lower")) == unlist(original_bound(param_set, "upper")),
    "Parameter(s) with a single possible value", "Widen the bounds or remove them."
  )
  invisible(param_set)
}

original_bound <- function(param_set, side) {
  param_set$trafo(as.list(param_set[[side]]))[param_set$ids()]
}

#' Collect what the scaling functions need to know about a ParamSet
#'
#' @inheritParams assert_scalable_space
#' @return A list with the parameter `ids` and one named vector per property:
#'   `lower` and `upper` (the internal range that maps to \[0, 1\], see the top
#'   of this file), `original_lower` and `original_upper`, `logscale`, and
#'   `integer` (`TRUE` for every `p_int()`, with or without log scale).
#' @noRd
scaling_spec <- function(param_set) {
  assert_scalable_space(param_set)
  ids <- param_set$ids()
  original_lower <- original_bound(param_set, "lower")
  half_cell <- ifelse(param_set$class[ids] == "ParamInt", 0.5, 0)
  list(
    ids = ids,
    lower = param_set$lower[ids] - half_cell,
    upper = param_set$upper[ids] + half_cell,
    original_lower = unlist(original_lower),
    original_upper = unlist(original_bound(param_set, "upper")),
    logscale = param_set$is_logscale[ids],
    # paradox stores p_int(logscale = TRUE) as ParamDbl, but its
    # transformation returns integers
    integer = param_set$class[ids] == "ParamInt" | vapply(original_lower, is.integer, logical(1))
  )
}

#' Map hyperparameters from the original scale to the unit cube
#'
#' Values outside the bounds by no more than floating point error are moved
#' onto the bound.
#'
#' @param data (`data.frame`) One column per parameter, in any order. Other
#'   columns are ignored. Zero rows are allowed.
#' @param spec Result of `scaling_spec()`.
#' @param extend (`logical(1)`) What happens to values outside the bounds: an
#'   error, or with `TRUE` a result below 0 or above 1? It is -Inf where a log
#'   scale is not defined.
#' @return A numeric matrix with one row per row of `data` and one named column
#'   per parameter, in the order of the `ParamSet`.
#' @noRd
to_unit <- function(data, spec, extend = FALSE) {
  checkmate::assert_data_frame(data)
  checkmate::assert_flag(extend)
  absent <- setdiff(spec$ids, names(data))
  if (length(absent) > 0) {
    stop(
      "Missing column(s) in the data: ", quote_names(absent), ". ",
      "Every parameter in `param_set` needs a column.", call. = FALSE
    )
  }
  repeated <- spec$ids[vapply(spec$ids, function(id) sum(names(data) == id) > 1, logical(1))]
  if (length(repeated) > 0) {
    stop("Duplicated column(s) in the data: ", quote_names(repeated), ". Keep one of each.", call. = FALSE)
  }
  u <- matrix(NA_real_, nrow(data), length(spec$ids), dimnames = list(NULL, spec$ids))
  for (id in spec$ids) {
    u[, id] <- column_to_unit(data[[id]], id, spec, extend)
  }
  u
}

column_to_unit <- function(value, id, spec, extend) {
  fail <- function(...) stop("Column '", id, "' ", ..., call. = FALSE)
  tolerance <- sqrt(.Machine$double.eps)
  lower <- spec$lower[[id]]
  upper <- spec$upper[[id]]

  # is.numeric() accepts integer64, but its bits would be read as tiny doubles
  if (inherits(value, "integer64")) {
    fail("is an integer64 column. Convert it with `as.numeric()`.")
  }
  if (!is.numeric(value)) {
    fail("must be numeric, not ", class(value)[1], ".")
  }
  if (!all(is.finite(value))) {
    fail("has ", sum(!is.finite(value)), " missing or infinite value(s). Remove these rows.")
  }
  if (spec$integer[[id]]) {
    fractional <- abs(value - round(value)) > tolerance + 64 * .Machine$double.eps * abs(value)
    if (any(fractional)) {
      fail(
        "has ", sum(fractional), " non-integer value(s), but the parameter is a `p_int()`. ",
        "Round them or use `p_dbl()`."
      )
    }
    value <- round(value)
  }

  # pmax() turns values without a logarithm into log(0) = -Inf, which is out of
  # bounds
  x <- if (!spec$logscale[[id]]) {
    value
  } else if (spec$integer[[id]]) {
    log(pmax(value + 0.5, 0))
  } else {
    log(pmax(value, 0))
  }
  u <- (x - lower) / (upper - lower)

  outside <- if (spec$integer[[id]]) {
    value < spec$original_lower[[id]] | value > spec$original_upper[[id]]
  } else {
    # the second term matters for narrow ranges far from zero
    slack <- tolerance + 8 * .Machine$double.eps * max(abs(c(lower, upper))) / (upper - lower)
    u < -slack | u > 1 + slack
  }
  if (any(outside) && !extend) {
    show <- function(x) format(x, digits = 12, trim = TRUE)
    fail(
      "has ", sum(outside), " value(s) outside the bounds [",
      show(spec$original_lower[[id]]), ", ", show(spec$original_upper[[id]]),
      "]; the column ranges from ", show(min(value)), " to ", show(max(value)), ". ",
      if (spec$logscale[[id]]) "Values must be on the original scale, not logged. ",
      "Remove these rows or widen the bounds in `param_set`."
    )
  }
  u[!outside] <- pmin(pmax(u[!outside], 0), 1)
  u
}

#' Map points in the unit cube to paradox's internal scale
#'
#' @param u (`matrix`) One row per point, one column per parameter in the order
#'   of the `ParamSet`. Column names are optional but must match if present.
#' @param spec Result of `scaling_spec()`.
#' @param round (`logical(1)`) Decode integer parameters to the integer that
#'   owns the cell (samplers need this), or keep them continuous (for
#'   geometry)? Continuous values of a `p_int()` run from `lower - 0.5` to
#'   `upper + 0.5`, so paradox does not accept them. Log-scale integers stay
#'   doubles in both cases, as in paradox.
#' @param clip (`logical(1)`) Move points outside \[0, 1\] onto the boundary? If
#'   `FALSE`, they are an error unless they are within 1e-10 of it.
#' @return A `data.table` with one row per point.
#' @noRd
unit_to_internal <- function(u, spec, round = TRUE, clip = FALSE) {
  checkmate::assert_flag(round)
  u <- check_unit(u, spec, clip)
  x <- lapply(spec$ids, function(id) {
    lower <- spec$lower[[id]]
    upper <- spec$upper[[id]]
    position <- u[, match(id, spec$ids)]
    # this form is exact at both bounds
    x <- pmin(pmax(lower * (1 - position) + upper * position, lower), upper)
    if (!round || !spec$integer[[id]]) {
      x
    } else if (spec$logscale[[id]]) {
      log(clamp(floor(exp(x)), id, spec) + 0.5)
    } else {
      # not round(), which moves halves to the even neighbour
      as.integer(clamp(floor(x + 0.5), id, spec))
    }
  })
  names(x) <- spec$ids
  data.table::as.data.table(x)
}

#' Map points in the unit cube to the values a learner receives
#'
#' Gives the same values as `Design$transpose()`. The transformation is written
#' out here because paradox's own takes one integer at a time. Its clamping to
#' the bounds already happened in `unit_to_internal()`.
#'
#' @inheritParams unit_to_internal
#' @return A `data.table` with one row per point and integer columns for all
#'   integer parameters.
#' @noRd
unit_to_original <- function(u, spec, clip = FALSE) {
  x <- as.list(unit_to_internal(u, spec, round = TRUE, clip = clip))
  for (id in spec$ids[spec$logscale]) {
    value <- exp(x[[id]])
    x[[id]] <- if (spec$integer[[id]]) as.integer(value) else value
  }
  data.table::as.data.table(x)
}

# move values onto the original bounds of parameter `id`
clamp <- function(value, id, spec) {
  pmin(pmax(value, spec$original_lower[[id]]), spec$original_upper[[id]])
}

check_unit <- function(u, spec, clip) {
  checkmate::assert_matrix(u, mode = "numeric", any.missing = FALSE, ncols = length(spec$ids))
  checkmate::assert_flag(clip)
  if (!is.null(colnames(u)) && !identical(colnames(u), spec$ids)) {
    stop(
      "The column names of `u` must be ", quote_names(spec$ids), ", in this order.",
      call. = FALSE
    )
  }
  outside <- rowSums(u < -1e-10 | u > 1 + 1e-10) > 0
  if (!clip && any(outside)) {
    stop(
      sum(outside), " of ", nrow(u), " points in `u` lie outside [0, 1] (values from ",
      format(min(u), digits = 6), " to ", format(max(u), digits = 6),
      "). Use `clip = TRUE` to move them onto the boundary.", call. = FALSE
    )
  }
  dimnames(u) <- NULL
  pmin(pmax(u, 0), 1)
}
