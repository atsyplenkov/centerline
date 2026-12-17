# Use the vertices of overlapping segments as well as point intersections.
first_skeleton_hit <- function(ray, anchor, skeleton) {
  hits <- geos::geos_intersection(ray, skeleton)
  if (geos::geos_is_empty(hits)) {
    return(NULL)
  }
  points <- geos::geos_unique_points(hits) |>
    geos::geos_unnest(keep_multi = FALSE)
  distance <- geos::geos_distance(points, anchor)
  # Even a sub-grid hit is distinct from an exact terminal.
  valid <- which(is.finite(distance) & distance > 0)
  if (!length(valid)) {
    return(NULL)
  }
  points[valid[which.min(distance[valid])]]
}

connector_line <- function(anchor_xy, target_xy, crs) {
  geos::geos_make_linestring(
    x = c(anchor_xy[[1L]], target_xy[[1L]]),
    y = c(anchor_xy[[2L]], target_xy[[2L]]),
    crs = crs
  )
}

find_anchor_connector <- function(
  index,
  anchor,
  junctions,
  polygon,
  boundary,
  skeleton
) {
  crs <- wk::wk_crs(polygon)
  anchor_xy <- wk::wk_coords(anchor)
  axy <- c(anchor_xy[["x"]], anchor_xy[["y"]])
  targets <- rank_anchor_junctions(axy, junctions)
  raw <- junctions$raw
  best <- NULL

  # Both passes use the same rays and acceptance criteria. A clipped ray
  # must never displace a valid full chord, however far away its junction.
  for (clip in c(FALSE, TRUE)) {
    for (id in targets) {
      xy <- c(raw[["x"]][[id]], raw[["y"]][[id]])
      connector <- connector_line(axy, xy, crs)
      if (clip) {
        hit <- first_skeleton_hit(connector, anchor, skeleton)
        if (is.null(hit)) {
          next
        }
        coords <- wk::wk_coords(hit)
        connector <- connector_line(axy, c(coords[["x"]], coords[["y"]]), crs)
      }
      target <- geos::geos_point_end(connector)
      checks <- c(
        covered = geos::geos_covered_by(connector, polygon),
        boundary = geos::geos_equals(
          geos::geos_intersection(connector, boundary),
          anchor
        ),
        skeleton = geos::geos_equals(
          geos::geos_intersection(connector, skeleton),
          target
        )
      )
      if (all(checks)) {
        return(connector)
      }
      if (is.null(best) || sum(checks) > sum(best)) {
        best <- checks
      }
    }
  }
  stop(
    "No valid interior junction connector for anchor ",
    index,
    "; covered_by=",
    best[["covered"]],
    ", boundary_equals_anchor=",
    best[["boundary"]],
    ", skeleton_equals_junction=",
    best[["skeleton"]]
  )
}

validate_connector_crossings <- function(connectors) {
  targets <- geos::geos_point_end(connectors)
  for (i in seq_len(length(connectors) - 1L)) {
    for (j in seq.int(i + 1L, length(connectors))) {
      inter <- geos::geos_intersection(connectors[i], connectors[j])
      if (geos::geos_is_empty(inter)) {
        next
      }
      if (
        !geos::geos_equals(targets[i], targets[j]) ||
          !geos::geos_equals(inter, targets[i])
      ) {
        stop("Anchor connectors intersect before their destination junctions")
      }
    }
  }
}
