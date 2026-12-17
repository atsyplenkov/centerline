# The same relative precision governs anchor insertion and junction scoring.
boundary_grid_size <- function(geom) {
  bbox <- unclass(wk::wk_bbox(geom))
  grid_size <- sqrt((bbox$xmax - bbox$xmin)^2 + (bbox$ymax - bbox$ymin)^2) *
    1e-7
  if (!is.finite(grid_size) || grid_size == 0) {
    stop("Unable to derive a positive precision grid from the polygon bbox")
  }
  grid_size
}

# Each input is a single GEOS polygon. Rings are closed in wk_coords();
# geos_make_polygon() restores the closing vertex when rebuilding them.
open_ring_coordinates <- function(geom) {
  coords <- wk::wk_coords(geom)
  coords[duplicated(coords[["ring_id"]], fromLast = TRUE), , drop = FALSE]
}

# Distance and fractional position of the projection onto each finite segment.
point_to_segment <- function(px, py, x1, y1, x2, y2) {
  dx <- x2 - x1
  dy <- y2 - y1
  len2 <- dx^2 + dy^2
  t <- ((px - x1) * dx + (py - y1) * dy) / len2
  t[len2 == 0] <- 0
  t <- pmin(1, pmax(0, t))
  qx <- x1 + t * dx
  qy <- y1 + t * dy
  list(dist = sqrt((px - qx)^2 + (py - qy)^2), t = t, length = sqrt(len2))
}

insert_points_on_boundary <- function(
  geom,
  points,
  grid_size = boundary_grid_size(geom)
) {
  if (!length(points)) {
    return(geom)
  }
  vertices <- open_ring_coordinates(geom)
  x <- vertices[["x"]]
  y <- vertices[["y"]]
  ring <- vertices[["ring_id"]]
  next_vertex <- seq_along(x) + 1L
  next_vertex[!duplicated(ring, fromLast = TRUE)] <- which(!duplicated(ring))

  anchors <- wk::wk_coords(points)
  claimed <- logical(length(x))
  segment <- integer(nrow(anchors))
  position <- numeric(nrow(anchors))
  for (i in seq_len(nrow(anchors))) {
    px <- anchors[["x"]][[i]]
    py <- anchors[["y"]][[i]]
    # Reserve exact matches before snapping. A later anchor must never
    # displace an earlier one, even when they are less than one grid apart.
    exact <- which(x == px & y == py)
    if (length(exact)) {
      claimed[[exact[[1L]]]] <- TRUE
      next
    }
    distance <- sqrt((x - px)^2 + (y - py)^2)
    nearby <- which(!claimed & distance <= grid_size)
    if (length(nearby)) {
      vertex <- nearby[[which.min(distance[nearby])]]
      x[[vertex]] <- px
      y[[vertex]] <- py
      claimed[[vertex]] <- TRUE
      next
    }

    hit <- point_to_segment(px, py, x, y, x[next_vertex], y[next_vertex])
    eligible <- which(hit$length > 0 & hit$dist <= grid_size)
    if (!length(eligible)) {
      stop("Protected point is not on the polygon boundary within tolerance")
    }
    segment[[i]] <- eligible[[which.min(hit$dist[eligible])]]
    position[[i]] <- hit$t[[segment[[i]]]]
  }

  # Global vertex indices already encode ring order. Sort each insert after
  # its segment start, breaking ties by fractional position then input order.
  insert <- which(segment > 0L)
  after <- segment[insert]
  ord <- order(
    c(seq_along(x), after),
    c(rep(-Inf, length(x)), position[insert])
  )
  geos::geos_make_polygon(
    c(x, anchors[["x"]][insert])[ord],
    c(y, anchors[["y"]][insert])[ord],
    ring_id = c(ring, ring[after])[ord],
    crs = wk::wk_crs(geom)
  )
}

# Keep a triangle even under aggressive simplification: the first vertex,
# the farthest from it, then the farthest from their line.
ring_stability_vertices <- function(x, y) {
  dx <- x - x[[1L]]
  dy <- y - y[[1L]]
  second <- which.max(dx^2 + dy^2)
  cross <- abs(dx * dy[[second]] - dy * dx[[second]])
  unique(c(1L, second, which.max(cross)))
}

prune_short_free_segments <- function(x, y, protected, grid_size) {
  while (length(x) > 3L) {
    next_i <- c(seq_along(x)[-1L], 1L)
    distance <- sqrt((x[next_i] - x)^2 + (y[next_i] - y)^2)
    short <- distance < grid_size & distance > 0
    removable <- which(short & (!protected | !protected[next_i]))
    if (!length(removable)) {
      break
    }
    # Removing a vertex changes its adjacent segments. Reconsider them in
    # ring order, preferring to remove the second endpoint when both are free.
    i <- removable[[1L]]
    j <- next_i[[i]]
    remove <- if (protected[[j]]) i else j
    x <- x[-remove]
    y <- y[-remove]
    protected <- protected[-remove]
  }
  list(x = x, y = y)
}

simplify_protected_ring <- function(ring, anchors, tolerance, grid_size) {
  x <- ring[["x"]]
  y <- ring[["y"]]
  fixed <- logical(length(x))
  for (i in seq_len(nrow(anchors))) {
    fixed <- fixed | (x == anchors[["x"]][[i]] & y == anchors[["y"]][[i]])
  }
  fixed[ring_stability_vertices(x, y)] <- TRUE

  # Vertex 1 is always fixed. Repeat it once so the last chain can be
  # simplified exactly like the others, with both endpoints protected.
  ends <- c(which(fixed), length(x) + 1L)
  x <- c(x, x[[1L]])
  y <- c(y, y[[1L]])
  chains <- lapply(seq_len(length(ends) - 1L), function(i) {
    idx <- ends[[i]]:ends[[i + 1L]]
    if (length(idx) == 2L) {
      return(list(x = x[idx[[1L]]], y = y[idx[[1L]]]))
    }
    simple <- geos::geos_make_linestring(x[idx], y[idx]) |>
      geos::geos_simplify(tolerance = tolerance) |>
      wk::wk_coords()
    # The next chain owns the shared endpoint.
    keep <- seq_len(nrow(simple) - 1L)
    list(x = simple[["x"]][keep], y = simple[["y"]][keep])
  })
  sizes <- vapply(chains, function(chain) length(chain$x), integer(1))
  prune_short_free_segments(
    unlist(lapply(chains, `[[`, "x"), use.names = FALSE),
    unlist(lapply(chains, `[[`, "y"), use.names = FALSE),
    protected = !duplicated(rep(seq_along(sizes), sizes)),
    grid_size = grid_size
  )
}

geos_simplify_preserve_points <- function(geom, protect, keep) {
  tolerance <- simplify_tolerance(geom, keep)
  grid_size <- boundary_grid_size(geom)
  anchors <- wk::wk_coords(protect)
  vertices <- insert_points_on_boundary(geom, protect, grid_size) |>
    open_ring_coordinates()
  rings <- split(vertices, vertices[["ring_id"]])
  simplified <- lapply(
    rings,
    simplify_protected_ring,
    anchors,
    tolerance,
    grid_size
  )
  sizes <- vapply(simplified, function(ring) length(ring$x), integer(1))
  if (any(sizes < 3L)) {
    stop("Failed to build a valid polygon while preserving boundary anchors")
  }
  result <- geos::geos_make_polygon(
    unlist(lapply(simplified, `[[`, "x"), use.names = FALSE),
    unlist(lapply(simplified, `[[`, "y"), use.names = FALSE),
    ring_id = rep(seq_along(sizes), sizes),
    crs = wk::wk_crs(geom)
  )
  if (!isTRUE(geos::geos_is_valid(result))) {
    result <- geos::geos_make_valid(result) |>
      geos::geos_unnest(keep_multi = FALSE)
    if (
      length(result) != 1L ||
        geos::geos_type(result) != "polygon" ||
        !isTRUE(geos::geos_is_valid(result))
    ) {
      stop("Failed to build a valid polygon while preserving boundary anchors")
    }
    wk::wk_crs(result) <- wk::wk_crs(geom)
  }

  # A point on a segment is not enough: each anchor must be a Voronoi site.
  sites <- geos::geos_unique_points(result)
  if (!all(geos::geos_covers(sites, protect))) {
    stop(
      "Prepared polygon does not preserve every anchor as an exact ring vertex"
    )
  }
  result
}
