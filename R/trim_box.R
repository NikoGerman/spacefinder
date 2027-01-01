# Search for a small box that leaves out few points.
#
# Finding the smallest box is a combinatorial problem, so this is a local
# search. Its basic move takes one parameter, looks at the points that all other
# parameters leave inside, and finds the shortest interval that keeps enough of
# them. That interval is optimal, so with a single parameter the result is too.
#
# 1. Two starts, because each fails on other data: the box around all points, and
#    the box that is left after cutting off ends with the best ratio of log
#    volume to weight lost.
# 2. Repeat the basic move until nothing improves. It also takes points back.
# 3. Open one or both ends of a parameter, spend the weight this frees on
#    another parameter, and return to 2. Keep the result if it is smaller.
#
# A point is an interval per parameter, the cell for an integer and a single
# value otherwise. The width of a box is measured from the first to the last
# edge and is at least `min_width`, so log volumes are finite.
#
# Parameters are sorted by name and points by position, so the order of the input
# does not matter. Ties are broken by the weight kept, then by the distance to the
# mean, which treats both ends alike.

trim_tolerance <- 1e-9

#' Choose the points that a small box should keep
#'
#' @param lower,upper (`matrix`) Edges of each point in `u`, one row per point
#'   and one named column per parameter. Equal for continuous parameters.
#' @param weight (`numeric()`) Weights of the points, which sum to 1.
#' @param limit (`numeric(1)`) Largest total weight outside the box, below 1.
#' @param min_width (`numeric(1)`) Smallest width that counts, above 0.
#' @param reopen (`logical(1)`) Whether to do step 3, which takes most of the time.
#' @return A logical vector, `TRUE` for the points inside the box.
#' @noRd
trim_box <- function(lower, upper, weight, limit, min_width, reopen = TRUE) {
  if (limit == 0) {
    return(rep(TRUE, nrow(lower)))
  }
  ids <- order(colnames(lower), method = "radix")
  points <- do.call(order, c(lapply(ids, function(j) lower[, j]), list(weight)))
  # the weight of one of ten tasks may add up to slightly more than 0.1
  need <- 1 - limit - trim_tolerance
  problem <- list(
    axes = lapply(ids, function(j) {
      new_axis(lower[points, j], upper[points, j], weight[points], need, min_width)
    }),
    weight = weight[points], need = need, min_width = min_width
  )
  p <- length(ids)
  whole <- list(first = rep(1L, p), last = integer(p), width = numeric(p),
    outside = matrix(FALSE, length(points), p))
  for (j in seq_len(p)) {
    whole <- set_interval(whole, problem, j, 1L, length(problem$axes[[j]]$lower))
  }

  starts <- list(cut_ends(whole, problem), whole)
  boxes <- lapply(starts, shrink, problem = problem)
  if (reopen) {
    boxes <- lapply(boxes, reopen_each, problem = problem)
  }
  best <- pick_best(
    -vapply(boxes, log_volume, numeric(1)),
    vapply(boxes, function(box) sum(problem$weight[rowSums(box$outside) == 0]), numeric(1))
  )
  kept <- logical(length(points))
  kept[points] <- rowSums(boxes[[best]]$outside) == 0
  kept
}

# One parameter:
# lower, upper: the edges of its distinct positions
# position: for each point the number of its position
# within: for each position the last one that is within the minimum width
# low, high: the positions near each end, see near_end()
new_axis <- function(lower, upper, weight, need, min_width) {
  sorted <- order(lower)
  first <- c(TRUE, diff(lower[sorted]) > 0)
  edge <- list(lower = lower[sorted[first]], upper = upper[sorted[first]])
  size <- diff(c(which(first), length(sorted) + 1L))
  spare <- sum(weight) - need
  c(edge, list(
    position = cumsum(first)[order(sorted)],
    within = findInterval(edge$lower + min_width, edge$upper),
    low = near_end(sorted, size, weight, spare),
    high = near_end(rev(sorted), rev(size), weight, spare),
    mean = sum(weight * (lower + upper)) / 2
  ))
}

# A box leaves out at most the weight `spare`, so its edges are near the ends, and
# the positions further inside can be ignored, which saves most of the time.
# Counted from the outside: `points` are the points at the positions that matter,
# and `end` is how many of them lie up to each position.
near_end <- function(sorted, size, weight, spare) {
  end <- cumsum(size)
  outside <- c(0, cumsum(weight[sorted])[end])
  end <- end[seq_len(sum(outside[-length(outside)] <= spare))]
  list(points = sorted[seq_len(end[length(end)])], end = end)
}

log_volume <- function(box) sum(log(box$width))

# index of the largest score; ties are broken by the further arguments, then by
# the order
pick_best <- function(...) {
  best <- seq_along(..1)
  for (score in list(...)) {
    score <- score[best]
    best <- best[score >= max(score) - trim_tolerance]
  }
  best[1]
}

interval_width <- function(axis, first, last, min_width) {
  pmax(axis$upper[last] - axis$lower[first], min_width)
}

off_centre <- function(axis, first, last) {
  abs(axis$lower[first] + axis$upper[last] - 2 * axis$mean)
}

set_interval <- function(box, problem, j, first, last) {
  axis <- problem$axes[[j]]
  box$first[j] <- first
  box$last[j] <- last
  box$width[j] <- interval_width(axis, first, last, problem$min_width)
  box$outside[, j] <- axis$position < first | axis$position > last
  box
}

# The weight outside of each position of near_end(), and the numbers of those that
# have weight themselves and lose at most `spare`
outside_of <- function(side, weight, spare) {
  up_to <- cumsum(weight[side$points])[side$end]
  lost <- c(0, up_to[-length(up_to)])
  list(lost = lost, used = which(up_to > lost & lost <= spare))
}

# The shortest interval that keeps enough weight, or NULL if there is none
shortest_interval <- function(axis, weight, problem) {
  spare <- sum(weight) - problem$need
  if (spare < 0) {
    return(NULL)
  }
  n <- length(axis$lower)
  low <- outside_of(axis$low, weight, spare)
  high <- outside_of(axis$high, weight, spare)
  first <- low$used
  lost <- low$lost[first]
  # the most that can be left out at the upper end
  last <- n + 1L - high$used[findInterval(spare - lost, high$lost[high$used])]
  # points within the minimum width are free
  last <- pmax(last, axis$within[first])
  width <- interval_width(axis, first, last, problem$min_width)
  lost <- lost + high$lost[n + 1L - last]
  best <- pick_best(-width, -lost, -off_centre(axis, first, last))
  list(first = first[best], last = last[best], width = width[best])
}

# Apply the best basic move among the parameters `among`, or return NULL if none
# makes the box smaller
improve <- function(box, problem, among = seq_along(problem$axes)) {
  misses <- rowSums(box$outside)
  moves <- lapply(among, function(j) {
    others_inside <- misses == box$outside[, j]
    shortest_interval(problem$axes[[j]], problem$weight * others_inside, problem)
  })
  gain <- vapply(seq_along(among), function(i) {
    if (is.null(moves[[i]])) -Inf else log(box$width[among[i]] / moves[[i]]$width)
  }, numeric(1))
  best <- pick_best(gain)
  if (gain[best] > trim_tolerance) {
    set_interval(box, problem, among[best], moves[[best]]$first, moves[[best]]$last)
  }
}

shrink <- function(box, problem) {
  while (!is.null(smaller <- improve(box, problem))) {
    box <- smaller
  }
  box
}

# Start: repeatedly cut off the end, of any length, with the largest reduction in
# log volume per weight lost
cut_ends <- function(box, problem) {
  repeat {
    weight <- problem$weight * (rowSums(box$outside) == 0)
    spare <- sum(weight) - problem$need
    cuts <- do.call(rbind, lapply(seq_along(problem$axes), function(j) {
      axis <- problem$axes[[j]]
      low <- outside_of(axis$low, weight, spare)
      high <- outside_of(axis$high, weight, spare)
      # the first one is the present end
      cut_low <- low$used[-1]
      cut_high <- high$used[-1]
      first <- c(cut_low, rep(low$used[1], length(cut_high)))
      last <- length(axis$lower) + 1L - c(rep(high$used[1], length(cut_low)), cut_high)
      if (length(first) == 0) {
        return(NULL)
      }
      lost <- c(low$lost[cut_low], high$lost[cut_high])
      gain <- log(box$width[j] / interval_width(axis, first, last, problem$min_width))
      best <- pick_best(gain / lost, -off_centre(axis, first, last))
      c(j, first[best], last[best], gain[best] / lost[best])
    }))
    if (is.null(cuts)) {
      return(box)
    }
    best <- cuts[pick_best(cuts[, 4]), ]
    if (best[4] <= trim_tolerance) {
      return(box)
    }
    box <- set_interval(box, problem, best[1], best[2], best[3])
  }
}

# Leave a local optimum: open each parameter in turn, shrink another one first.
# Going through the parameters again gains little.
reopen_each <- function(box, problem) {
  p <- length(problem$axes)
  if (p == 1) {
    return(box)
  }
  for (j in seq_len(p)) {
    n <- length(problem$axes[[j]]$lower)
    tried <- lapply(list(c(1, n), c(1, box$last[j]), c(box$first[j], n)), function(ends) {
      opened <- set_interval(box, problem, j, ends[1], ends[2])
      moved <- improve(opened, problem, seq_len(p)[-j])
      if (is.null(moved)) box else shrink(moved, problem)
    })
    candidates <- c(list(box), tried)
    box <- candidates[[pick_best(-vapply(candidates, log_volume, numeric(1)))]]
  }
  box
}
