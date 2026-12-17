# Polygon simplifications ------------------------------------------------
point_density <- function(geom) {
  geos::geos_length(geom) / geos::geos_num_coordinates(geom)
}

simplify_tolerance <- function(geom, keep) {
  point_density(geom) / (keep * 7)
}

geos_ms_simplify <- function(geom, keep) {
  geos::geos_simplify(geom, tolerance = simplify_tolerance(geom, keep))
}

geos_ms_densify <- function(geom, keep) {
  geos::geos_densify(geom, tolerance = point_density(geom) / keep)
}

geos_ksmooth <- function(input) {
  do.call(c, lapply(input, geos_ksmooth_master))
}

geos_ksmooth_master <- function(input) {
  check_package("smoothr")
  checkmate::assert_class(input, "geos_geometry")

  crs <- wk::wk_crs(input)

  m <- input |>
    geos::geos_simplify(tolerance = point_density(input)) |>
    geos_to_matrix()

  m <- smoothr::smooth_ksmooth(m, wrap = FALSE)

  geos::geos_make_linestring(m[, 1], m[, 2], crs = crs)
}
