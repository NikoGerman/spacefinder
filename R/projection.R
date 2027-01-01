# The outline of a region seen along two of its parameters

#' Shadow of a region on two parameters
#'
#' With u = c + B z and B = A^-1, the shadow on the parameters i and j is the
#' image of the canonical shape under the two rows of B: an ellipse for the
#' ball, a polygon with at most 2 p corners for the cube.
#'
#' @param region A region with at least two parameters.
#' @param i,j Numbers of the two parameters.
#' @param n (`integer(1)`) Points on the ellipse.
#' @return A matrix with the corners of the outline, counterclockwise, in `u`.
#'   Not clipped.
#' @noRd
project_region <- function(region, i, j, n = 360) {
  B <- region$inverse[c(i, j), , drop = FALSE]
  outline <- if (region$shape == "ellipsoid") {
    axes <- eigen(tcrossprod(B), symmetric = TRUE)
    half <- axes$vectors %*% (sqrt(pmax(axes$values, 0)) * t(axes$vectors))
    angle <- 2 * pi * (seq_len(n) - 1) / n
    t(half %*% rbind(cos(angle), sin(angle)))
  } else {
    zonogon(B)
  }
  outline <- translate(outline, region$centre[c(i, j)])
  dimnames(outline) <- list(NULL, region$ids[c(i, j)])
  outline
}

# Outline of all sum_k t_k g_k with |t_k| <= 1, where g_k are the columns of the
# 2 x m matrix `g`. Sorted by angle, the generators are the edges of the outline.
zonogon <- function(g) {
  g <- g[, g[1, ] != 0 | g[2, ] != 0, drop = FALSE]
  down <- g[2, ] < 0 | (g[2, ] == 0 & g[1, ] < 0)
  g[, down] <- -g[, down]
  g <- g[, order(atan2(g[2, ], g[1, ])), drop = FALSE]
  edges <- 2 * cbind(g, -g)
  corners <- apply(edges, 1, cumsum)
  corners <- matrix(corners, ncol = 2)
  translate(corners, -rowSums(g))
}

#' Cut a convex polygon to the unit square (Sutherland-Hodgman)
#'
#' @param polygon A matrix with two columns, the corners in order.
#' @return The corners of the part inside \[0, 1\]^2, possibly none.
#' @noRd
clip_polygon <- function(polygon) {
  for (axis in 1:2) {
    for (side in list(c(1, 0), c(-1, -1))) {
      # inside: sign * value >= sign * limit, i.e. value >= 0 or value <= 1
      polygon <- clip_half(polygon, axis, side[1], if (side[1] == 1) 0 else 1)
    }
  }
  polygon
}

clip_half <- function(polygon, axis, sign, limit) {
  n <- nrow(polygon)
  if (n == 0) {
    return(polygon)
  }
  depth <- sign * (polygon[, axis] - limit)
  out <- vector("list", n)
  for (k in seq_len(n)) {
    after <- k %% n + 1
    keep <- if (depth[k] >= 0) polygon[k, , drop = FALSE]
    if ((depth[k] >= 0) != (depth[after] >= 0)) {
      t <- depth[k] / (depth[k] - depth[after])
      cut <- polygon[k, , drop = FALSE] + t * (polygon[after, , drop = FALSE] - polygon[k, , drop = FALSE])
      cut[, axis] <- limit
      keep <- rbind(keep, cut)
    }
    out[[k]] <- keep
  }
  out <- do.call(rbind, out)
  if (is.null(out)) polygon[0, , drop = FALSE] else out
}
