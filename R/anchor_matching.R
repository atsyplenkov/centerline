# Boundary-anchor matching ------------------------------------------------

# Match each anchor to exactly one unnested polygon-part boundary.
# Returns a list of one-based anchor indices per polygon part.
match_boundary_anchors <- function(polygons, anchors) {
  n_parts <- length(polygons)
  membership <- vector("list", n_parts)
  for (i in seq_len(n_parts)) {
    membership[[i]] <- integer()
  }

  if (is.null(anchors) || length(anchors) == 0L) {
    return(membership)
  }

  part_hits <- vector("list", length(anchors))
  for (a in seq_along(anchors)) {
    hits <- integer()
    for (i in seq_len(n_parts)) {
      boundary <- geos::geos_boundary(polygons[i])
      intersection <- geos::geos_intersection(boundary, anchors[a])
      if (isTRUE(geos::geos_equals(intersection, anchors[a]))) {
        hits <- c(hits, i)
      }
    }
    part_hits[[a]] <- hits
  }

  bad <- which(lengths(part_hits) != 1L)
  if (length(bad) > 0L) {
    stop(
      "Each anchor must lie on exactly one polygon-part boundary; ",
      "failed anchor indices: ",
      paste(bad, collapse = ", ")
    )
  }

  for (a in seq_along(anchors)) {
    part <- part_hits[[a]]
    membership[[part]] <- c(membership[[part]], a)
  }

  membership
}
