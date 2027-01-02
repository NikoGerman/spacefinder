# Hand a learned region to mlr3 tuners.
#
# output             scale of the values          shape of the region
# as_search_space()  z, mapped by .extra_trafo    kept
#                    (a single box: internal)     kept
# as_param_set()     internal                     lost, bounding box only
# as_sampler()       internal                     kept, draws follow `density`
# as_design()        internal                     kept, draws follow `density`
#
# `LearnerSubspaceDensity` has no region: the first two return the original search space.
#
# "internal" is paradox's scale: log-scale parameters are logged. See the
# methods of `LearnerSubspace` for the arguments; `model` is the fitted model.

# Marks limits that were learned. Otherwise as_task_subspace() would take them for
# the whole search space, and the next region could never be wider.
learned_tag <- "learned_region"

region_search_space <- function(model, level = NULL) {
  chosen <- chosen_level(model, level)
  tell_density_unused(model)
  if (!is.null(model$explore)) {
    return(original_space(model, with_by = is.null(chosen)))
  }
  if (is.null(model$by) || !is.null(chosen)) {
    region <- model$regions[[if (is.null(chosen)) 1L else chosen]]
    if (region$shape == "box") {
      return(bounding_param_set(region, model$spec))
    }
    return(cube_space(list(region), model$spec))
  }
  cube_space(model$regions, model$spec, model$by, level_values(model))
}

region_param_set <- function(model, level = NULL) {
  chosen <- chosen_level(model, level)
  if (!is.null(model$explore)) {
    tell_density_unused(model)
    return(original_space(model, with_by = FALSE))
  }
  if (!is.null(model$by) && is.null(chosen)) {
    stop(
      "`level` is missing. There is one region for each value of '", model$by,
      "'; choose one of ", quote_names(model$levels), ".", call. = FALSE
    )
  }
  tell_density_unused(model)
  bounding_param_set(model$regions[[if (is.null(chosen)) 1L else chosen]], model$spec)
}

region_sampler <- function(model, level = NULL) {
  chosen <- chosen_level(model, level)
  if (is.null(model$by) || !is.null(chosen)) {
    i <- if (is.null(chosen)) 1L else chosen
    return(SamplerSubspace$new(model$param_set, model$regions[i], model$spec,
      kernels = model$kernels[i], explore = even_share(model)))
  }
  SamplerSubspace$new(original_space(model, with_by = TRUE), model$regions, model$spec, model$by,
    level_values(model), model$kernels, even_share(model))
}

# The search space of the past runs, with the `by` column as a parameter if there is one
original_space <- function(model, with_by) {
  space <- model$param_set$clone(deep = TRUE)
  if (is.null(model$by) || !with_by) {
    return(space)
  }
  values <- level_values(model)
  domain <- if (is.logical(values)) paradox::p_lgl() else paradox::p_fct(values)
  c(paradox::ParamSet$new(stats::setNames(list(domain), model$by)), space)
}

region_design <- function(model, n, level = NULL) {
  n <- checkmate::assert_count(n, positive = TRUE, coerce = TRUE)
  region_sampler(model, level)$sample(n)
}

# position of `level` among the regions, or NULL if none was given
chosen_level <- function(model, level) {
  if (is.null(level)) {
    return(NULL)
  }
  if (is.null(model$by)) {
    stop(
      "`level` cannot be used, because the learner was trained without a `by` column ",
      "and has a single region. Leave it out.", call. = FALSE
    )
  }
  chosen <- if (length(level) == 1) match(as.character(level), model$levels) else NA
  if (is.na(chosen)) {
    stop(
      "`level` must be one value of '", model$by, "' that occurred in training: ",
      quote_names(model$levels), ".", call. = FALSE
    )
  }
  chosen
}

# The values of the `by` column that belong to the regions: logical if the
# column was, otherwise text
level_values <- function(model) {
  if (is.logical(model$outliers[[model$by]])) as.logical(model$levels) else model$levels
}

# Plain ParamSet with the bounds of a region inside the search space
bounding_param_set <- function(region, spec) {
  limits <- unit_to_original(do.call(rbind, region_bounds(region, clip = TRUE)), spec)
  domains <- lapply(spec$ids, function(id) {
    limit <- limits[[id]]
    if (spec$integer[[id]]) {
      return(paradox::p_int(limit[1], limit[2], logscale = spec$logscale[[id]],
        tags = learned_tag))
    }
    paradox::p_dbl(limit[1], limit[2], logscale = spec$logscale[[id]], tags = learned_tag)
  })
  paradox::ParamSet$new(stats::setNames(domains, spec$ids))
}

# A point inside both the region and the bounds, the centre if possible. The centre
# of a parallelotope can lie outside the bounds. Both sets are convex, so the mean
# of some common points is one, too.
inner_point <- function(region) {
  if (all(region$centre >= 0 & region$centre <= 1)) {
    return(region$centre)
  }
  u <- canonical_to_unit(region, spread_points(2^14, length(region$ids), region$shape))
  inside <- rowSums(u < 0 | u > 1) == 0
  if (any(inside)) {
    colMeans(u[inside, , drop = FALSE])
  } else {
    pmin(pmax(region$centre, 0), 1)
  }
}

# ParamSet over the cube, mapped into the region of the chosen level
cube_space <- function(regions, spec, by = NULL, values = NULL) {
  prefix <- "z"
  while (any(paste0(prefix, seq_along(spec$ids)) %in% c(spec$ids, by))) {
    prefix <- paste0(prefix, "_")
  }
  z_ids <- paste0(prefix, seq_along(spec$ids))
  domains <- stats::setNames(rep(list(paradox::p_dbl(-1, 1)), length(z_ids)), z_ids)
  if (!is.null(by)) {
    # with a list, paradox replaces the text by the value itself
    levels <- if (is.logical(values)) stats::setNames(as.list(values), values) else values
    domains <- c(stats::setNames(list(paradox::p_fct(levels)), by), domains)
  }
  space <- paradox::ParamSet$new(domains)
  space$extra_trafo <- cube_trafo(regions, spec, z_ids, by)
  space
}

#' Function that maps one point of the cube to hyperparameters
#'
#' Gives the same values as `cube_to_unit()` followed by
#' `unit_to_original(clip = TRUE)`, except that points which clipping would take
#' out of the region are moved back into it. The steps are repeated here because the
#' function has to work without this package, in parallel workers and after
#' `saveRDS()`, and is called for one configuration at a time. It must therefore
#' use base R only.
#'
#' @param regions Named list of regions, all of the same shape.
#' @param spec Result of `scaling_spec()`.
#' @param z_ids (`character()`) Names of the coordinates of the cube.
#' @param by (`character(1)` or `NULL`) Name of the parameter that chooses the
#'   region.
#' @return A function from a named list to a named list.
#' @noRd
cube_trafo <- function(regions, spec, z_ids, by = NULL) {
  ids <- spec$ids
  data <- list(
    z_ids = z_ids, by = by, ids = ids, levels = names(regions),
    A = lapply(regions, function(region) unname(region$A)),
    inverse = lapply(regions, function(region) unname(region$inverse)),
    centre = lapply(regions, function(region) unname(region$centre)),
    inner = lapply(regions, function(region) unname(inner_point(region))),
    ball = regions[[1]]$shape == "ellipsoid",
    lower = unname(spec$lower), upper = unname(spec$upper),
    first = unname(spec$original_lower), last = unname(spec$original_upper),
    logscale = unname(spec$logscale), integer = unname(spec$integer)
  )
  trafo <- function(x) {
    with(data, {
      z <- unlist(x[z_ids], use.names = FALSE)
      largest <- max(abs(z))
      if (ball && largest > 0) {
        z <- z / sqrt(sum((z / largest)^2))
      }
      i <- if (is.null(by)) 1L else match(as.character(x[[by]]), levels)
      # Clip to the bounds. This can leave a tilted region; then move towards an
      # inner point, just far enough that the norm is 1.
      u <- pmin(pmax(drop(inverse[[i]] %*% z) + centre[[i]], 0), 1)
      z <- drop(A[[i]] %*% (u - centre[[i]]))
      if ((if (ball) sum(z^2) else max(abs(z))) > 1) {
        from <- drop(A[[i]] %*% (inner[[i]] - centre[[i]]))
        along <- z - from
        share <- if (ball) {
          half <- sum(from * along)
          (sqrt(half^2 + sum(along^2) * (1 - sum(from^2))) - half) / sum(along^2)
        } else {
          min((1 - sign(along) * from) / abs(along))
        }
        u <- pmin(pmax(inner[[i]] + share * (u - inner[[i]]), 0), 1)
      }
      value <- pmin(pmax(lower * (1 - u) + upper * u, lower), upper)
      value[logscale] <- exp(value[logscale])
      # the cells of integers start at k on a log scale and at k - 0.5 otherwise
      cell <- floor(value + ifelse(logscale, 0, 0.5))
      value[integer] <- pmin(pmax(cell, first), last)[integer]
      value <- as.list(value)
      value[integer] <- lapply(value[integer], as.integer)
      names(value) <- ids
      c(x[by], value)
    })
  }
  environment(trafo) <- list2env(list(data = data), parent = baseenv())
  trafo
}

# Sampler for one or several regions, uniform without `kernels` (see R/density.R). With
# them, the share `explore` is drawn evenly. With `by`, a region is drawn first, each
# equally often.
SamplerSubspace <- R6::R6Class("SamplerSubspace",
  inherit = paradox::Sampler,
  public = list(
    initialize = function(param_set, regions, spec, by = NULL, values = NULL,
                          kernels = NULL, explore = 0.5) {
      super$initialize(param_set)
      private$.regions <- regions
      private$.spec <- spec
      private$.by <- by
      private$.values <- values
      private$.kernels <- kernels
      private$.explore <- explore
    }
  ),
  private = list(
    .regions = NULL,
    .spec = NULL,
    .by = NULL,
    .values = NULL,
    .kernels = NULL,
    .explore = NULL,

    .sample = function(n) {
      drawn <- if (is.null(private$.by)) {
        rep(1L, n)
      } else {
        sample.int(length(private$.regions), n, replace = TRUE)
      }
      u <- matrix(0, n, length(private$.spec$ids), dimnames = list(NULL, private$.spec$ids))
      for (i in unique(drawn)) {
        region <- private$.regions[[i]]
        size <- sum(drawn == i)
        u[drawn == i, ] <- if (is.null(private$.kernels)) {
          region_sample(region, size)
        } else {
          mixture_sample(region, private$.kernels[[i]], size, private$.explore)
        }
      }
      out <- unit_to_internal(u, private$.spec)
      if (!is.null(private$.by)) {
        data.table::set(out, j = private$.by, value = private$.values[drawn])
        data.table::setcolorder(out, private$.by)
      }
      out
    }
  )
)
