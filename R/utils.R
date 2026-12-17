# Polygon simplifications ------------------------------------------------
# Fast simplification, similiar to {mapshaper} ms_simplify
geos_ms_simplify <- function(geom, keep) {
  perimeter_length <- geos::geos_length(geom)

  point_count <- geom |> geos::geos_num_coordinates()

  point_density <- perimeter_length / point_count

  geos::geos_simplify(geom, tolerance = point_density / (keep * 7))
}

# Fast densification, similar behavior to {mapshaper} ms_simplify
geos_ms_densify <- function(geom, keep) {
  perimeter_length <- geos::geos_length(geom)

  point_count <- geom |> geos::geos_num_coordinates()

  point_density <- perimeter_length / point_count

  geos::geos_densify(geom, tolerance = point_density / (keep))
}

geos_ksmooth <- function(input) {
  do.call(c, lapply(input, geos_ksmooth_master))
}

geos_ksmooth_master <- function(input) {
  check_package("smoothr")
  checkmate::assert_class(input, "geos_geometry")

  crs <- wk::wk_crs(input)

  num_coords <- geos::geos_num_coordinates(input)
  cent_length <- geos::geos_length(input)
  simpl_tolerance <- cent_length / num_coords

  m <- input |>
    geos::geos_simplify(tolerance = simpl_tolerance) |>
    geos_to_matrix()

  m <- smoothr::smooth_ksmooth(m, wrap = FALSE)

  geos::geos_make_linestring(m[, 1], m[, 2], crs = crs)
}

# Reverse lines if needed ------------------------------------------------
# Check if we need to reverse the lines
reverse_lines_if_needed <- function(lines_list_geos, end_point) {
  start_centerline <- geos::geos_point_start(lines_list_geos[[1]])
  end_centerline <- geos::geos_point_end(lines_list_geos[[1]])
  end_geos <- geos::as_geos_geometry(end_point)

  start_tail <- geos::geos_distance(end_geos, start_centerline)
  end_tail <- geos::geos_distance(end_geos, end_centerline)

  if (start_tail < end_tail) {
    lines_list_geos |>
      lapply(geos::geos_reverse) |>
      lapply(geos::geos_make_collection) |>
      lapply(geos::geos_line_merge)
  } else {
    lines_list_geos |>
      lapply(geos::geos_make_collection) |>
      lapply(geos::geos_line_merge)
  }
}

# Outer nodes of the skeleton --------------------------------------------
# Faster alternative to igraph::centr_betw()
find_outer_nodes <- function(skeleton_geos) {
  all_index <- geos::geos_strtree(skeleton_geos)

  start_points <- geos::geos_point_start(skeleton_geos)
  end_points <- geos::geos_point_end(skeleton_geos)

  start_intersects <- geos::geos_intersects_matrix(start_points, all_index)
  end_intersects <- geos::geos_intersects_matrix(end_points, all_index)

  lonely_start <- start_points[vapply(
    start_intersects,
    FUN = function(x) length(x) == 1,
    FUN.VALUE = logical(1),
    USE.NAMES = FALSE
  )]
  lonely_end <- end_points[vapply(
    end_intersects,
    FUN = function(x) length(x) == 1,
    FUN.VALUE = logical(1),
    USE.NAMES = FALSE
  )]

  c(lonely_end, lonely_start)
}

find_closest_nodes <- function(g, nodes_geos) {
  skeleton_graph_nearest_nodes(g, nodes_geos)
}
