# A small parallelotope that leaves out few points.
#
# Its general form z = A u + b allows any invertible A, but the smallest volume is
# then not a convex problem. With A symmetric and positive definite it is, see
# enclose_points(), but the result depends on how the axes lie: a tilted
# rectangle, for example, is out of reach. Therefore the convex problem is solved
# in several frames V, sets of perpendicular axes, and the smallest result is kept.
# With P symmetric and positive definite:
#
#   z = P (V'u) + b, so A = P V'
#
# Three frames are estimated from the points, see candidate_frames(). For shapes
# that are about equally long in all directions, such as a tilted square, they say
# little about the best axes. Therefore turn_frame() then turns the best one step
# by step. This is again a local search, so the result is not always the smallest
# of all parallelotopes.
#
# Which points to leave out is a combinatorial problem, solved by a local search:
#
# 1. Starts: the points that an ellipsoid search keeps (only a quick one if there
#    are many points), and those that trim_box() keeps in each frame.
# 2. Find the best frame of each start, and improve the start there with
#    concentrate() and exchange().
# 3. Keep the smallest result, or a start if that is smaller. The start that
#    ends best is sometimes not the one that is smallest at first.

#' Smallest parallelotope among several frames
#'
#' @inheritParams enclose_points
#' @param u (`matrix`) One row per point and one named column per parameter.
#' @param turn (`logical(1)`) Whether to search for better axes than the three
#'   estimated ones.
#' @return A list with `A`, `b`, `log_volume` (-log |det A|) and `frame`, the
#'   matrix V with one axis per column.
#' @noRd
enclose_in_frames <- function(u, min_width, gap = 1e-6, turn = TRUE) {
  # sorted, so that the order of the input does not decide about the axes
  columns <- order(colnames(u), method = "radix")
  u <- u[order(distinct_points(u)$group), columns, drop = FALSE]
  # it is the same in all frames
  distance <- spread_norm(u, rep(1, nrow(u)), min_width)
  fit_in <- function(frame, give_up = Inf) {
    fit <- enclose_points(u %*% frame, min_width, gap, give_up, distance, "parallelotope")
    if (!is.null(fit)) c(fit, list(frame = frame))
  }
  best <- NULL
  for (frame in candidate_frames(u, min_width)) {
    if (is.null(best)) {
      best <- fit_in(frame)
    } else {
      fit <- fit_in(frame, give_up = best$log_volume)
      # Equal within the accuracy: the first one, so that rounding does not decide
      if (!is.null(fit) && fit$log_volume < best$log_volume - 1e-5) best <- fit
    }
  }
  if (turn && ncol(u) > 1) {
    frame <- turn_frame(u, best, min_width)
    if (!identical(frame, best$frame)) best <- fit_in(frame)
  }
  frame <- best$frame[order(columns), , drop = FALSE]
  list(A = tcrossprod(best$A, frame), b = best$b, log_volume = best$log_volume, frame = frame)
}

# Turn two axes at a time, in smaller and smaller steps, as long as the volume
# falls by at least 0.2%. Turning by 90 degrees would give the same axes. With more
# than five parameters there are many pairs, so every step is tried only once.
turn_frame <- function(u, fit, min_width) {
  frame <- fit$frame
  log_volume <- fit$log_volume
  # what follows from the frame
  place <- function(fit) {
    z <- u %*% frame
    list(
      z = z, wide = apply(z, 2, max) - apply(z, 2, min) > min_width,
      # the points that matter change little when the axes are turned
      distance = fit_norm(fit, z, "parallelotope")
    )
  }
  now <- place(fit)
  pairs <- utils::combn(ncol(u), 2, simplify = FALSE)
  for (degrees in list(c(30, 60), c(-15, 15), c(-7.5, 7.5), c(-3.75, 3.75), c(-1.875, 1.875))) {
    repeat {
      better <- FALSE
      for (pair in pairs) {
        # Without an extent in one direction, a diamond around the line has half
        # the area of a narrow rectangle, but this is no useful finding.
        if (!all(now$wide[pair])) next
        for (angle in degrees * pi / 180) {
          turn <- matrix(c(cos(angle), sin(angle), -sin(angle), cos(angle)), 2)
          z <- now$z
          z[, pair] <- z[, pair] %*% turn
          target <- log_volume - 0.002
          # a rough fit is enough, and it stops early if the volume is larger
          new <- enclose_points(z, min_width, 0.01, target, now$distance, "parallelotope")
          if (!is.null(new) && new$log_volume < target) {
            frame[, pair] <- frame[, pair] %*% turn
            log_volume <- new$log_volume
            now <- place(new)
            better <- TRUE
          }
        }
      }
      if (!better || ncol(u) > 5) break
    }
  }
  frame
}

# The original axes, the principal axes of the distinct points, and the axes of
# their smallest ellipsoid
candidate_frames <- function(u, min_width) {
  p <- ncol(u)
  # sorted, so that the order of the input does not matter if axes are not unique
  points <- distinct_points(u)$u
  back <- order(order(colnames(u), method = "radix"))
  centred <- translate(points, -colMeans(points))
  frames <- list(diag(p))
  for (shape in list(crossprod(centred), enclose_points(points, min_width)$A)) {
    frame <- eigen(shape, symmetric = TRUE)$vectors[back, , drop = FALSE]
    # the same axes in another order or direction give the same result
    known <- vapply(frames, function(other) {
      min(apply(abs(crossprod(other, frame)), 2, max)) > 1 - trim_tolerance
    }, logical(1))
    if (!any(known)) frames <- c(frames, list(frame))
  }
  frames
}

#' Choose the points that a small parallelotope should keep
#'
#' @inheritParams trim_ellipsoid
#' @return A logical vector, `TRUE` for the points inside the parallelotope.
#' @noRd
trim_parallelotope <- function(u, weight, limit, min_width) {
  if (limit == 0) {
    return(rep(TRUE, nrow(u)))
  }
  # an interval, for which trim_box() is exact
  if (ncol(u) == 1) {
    return(trim_box(u, u, weight, limit, min_width))
  }
  points <- distinct_points(u)
  u <- points$u
  weight <- as.vector(rowsum(weight, points$group))
  problem <- list(
    shape = "ellipsoid", u = u, weight = weight, need = 1 - limit - trim_tolerance,
    min_width = min_width, min_gain = 0.0005 * ncol(u)
  )
  around <- function(kept, turn) {
    enclose_in_frames(u[kept, , drop = FALSE], min_width, gap = 1e-3, turn = turn)
  }

  box <- trim_box(u, u, weight, limit, min_width)
  quick <- quick_fits(problem, box)
  quick <- quick[[pick_best(-vapply(quick, `[[`, numeric(1), "log_volume"))]]
  kept <- list(quick$norm <= 1 + trim_tolerance)
  # With few points a single start is more often far off, and more starts cost little.
  few <- nrow(u) <= 100
  if (few) {
    kept <- c(list(trim_ellipsoid(u, weight, limit, min_width)), kept)
  }
  boxes <- lapply(kept, function(inside) {
    # the first frame is the original one
    frames <- candidate_frames(u[inside, , drop = FALSE], min_width)[-1]
    lapply(frames, function(frame) {
      turned <- round(u %*% frame, 10)
      colnames(turned) <- colnames(u)
      lapply(if (few) c(FALSE, TRUE) else FALSE, function(reopen) {
        trim_box(turned, turned, weight, limit, min_width, reopen = reopen)
      })
    })
  })
  boxes <- unlist(unlist(boxes, recursive = FALSE), recursive = FALSE)
  starts <- unique(c(kept, list(box), boxes))
  # Turning takes long with many parameters. Turning the improved ones again
  # gains little.
  fits <- lapply(starts, around, turn = ncol(u) <= 5)
  improved <- lapply(seq_along(starts), function(i) {
    problem$shape <- "parallelotope"
    problem$u <- u %*% fits[[i]]$frame
    fit <- fit_kept(problem, spread_norm(u, weight * starts[[i]], min_width), starts[[i]])
    exchange(concentrate(fit, problem), problem)$norm <= 1 + trim_tolerance
  })
  improved <- unique(improved)
  volume <- vapply(c(fits, lapply(improved, around, turn = FALSE)), `[[`, numeric(1), "log_volume")
  c(starts, improved)[[pick_best(-volume)]][points$group]
}
