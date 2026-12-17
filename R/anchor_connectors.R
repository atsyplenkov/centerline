# The precision grid is for scoring only. Endpoints must always be real
# junctions of the unrounded skeleton.
anchor_junctions <- function(skeleton, graph, polygon) {
  raw_ids <- which(skeleton_graph_degree(graph) >= 3L)
  if (!length(raw_ids)) {
    stop(
      "No valid interior junction connector; ",
      "ordinary skeleton has no degree-at-least-three junction"
    )
  }
  raw <- data.frame(x = graph$nodes$x[raw_ids], y = graph$nodes$y[raw_ids])
  grid_size <- boundary_grid_size(polygon)
  # Rounding can collapse all edges on a narrow polygon.
  analysis <- tryCatch(
    skeleton_graph_build(skeleton, grid_size = grid_size),
    error = function(e) graph
  )
  ids <- which(skeleton_graph_degree(analysis) >= 3L)
  nodes <- analysis$nodes
  if (identical(analysis, graph)) {
    targets <- seq_along(raw_ids)
  } else {
    targets <- vapply(
      ids,
      function(id) {
        dx <- raw[["x"]] - nodes$x[[id]]
        dy <- raw[["y"]] - nodes$y[[id]]
        distance <- sqrt(dx^2 + dy^2)
        nearby <- which(distance <= grid_size)
        if (!length(nearby)) {
          return(NA_integer_)
        }
        first <- order(distance[nearby], dx[nearby], dy[nearby])[[1L]]
        nearby[[first]]
      },
      integer(1)
    )
  }

  # Retain tied inward directions. Their angles depend on the anchor, but
  # their clearance from the polygon boundary does not.
  ids <- ids[!is.na(targets)]
  targets <- targets[!is.na(targets)]
  clearance <- geos::geos_distance(nodes$geom, geos::geos_boundary(polygon))
  inward <- lapply(ids, function(id) {
    neighbours <- skeleton_graph_neighbors(analysis, id)
    distances <- clearance[neighbours]
    neighbours[distances >= max(distances) - grid_size]
  })
  junction <- rep(ids, lengths(inward))
  neighbour <- unlist(inward, use.names = FALSE)
  directions <- data.frame(
    target = rep(targets, lengths(inward)),
    x = nodes$x[junction],
    y = nodes$y[junction],
    dx = nodes$x[neighbour] - nodes$x[junction],
    dy = nodes$y[neighbour] - nodes$y[junction]
  )
  list(raw = raw, directions = directions)
}

# Score each inward direction in one pass. Taking the first occurrence of
# each target selects its best angle, including ties on the precision grid.
rank_anchor_junctions <- function(anchor_xy, junctions) {
  directions <- junctions$directions
  x <- directions[["x"]]
  y <- directions[["y"]]
  ax <- x - anchor_xy[[1L]]
  ay <- y - anchor_xy[[2L]]
  dx <- directions[["dx"]]
  dy <- directions[["dy"]]
  distance <- sqrt(ax^2 + ay^2)
  cosine <- (ax * dx + ay * dy) / (distance * sqrt(dx^2 + dy^2))
  # Score alignment by the smaller of the two supplementary angles.
  angle <- acos(pmin(1, abs(cosine))) * 180 / pi
  cost <- distance * (1 + angle / 90)
  ranked <- order(cost, distance, angle, x, y, na.last = NA)
  targets <- unique(directions[["target"]][ranked])

  # Rounding can merge distinct junctions or leave a zero-length direction.
  # Keep those raw targets available before resorting to clipped connectors.
  raw <- junctions$raw
  remaining <- setdiff(seq_len(nrow(raw)), targets)
  rx <- raw[["x"]][remaining]
  ry <- raw[["y"]][remaining]
  d2 <- (rx - anchor_xy[[1L]])^2 + (ry - anchor_xy[[2L]])^2
  c(targets, remaining[order(d2, rx, ry)])
}
